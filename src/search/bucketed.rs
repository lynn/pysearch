use super::*;

// -----------------------------------------------------------------------------
// BUCKETED EXPR LOGIC (Used when Matcher::MAX_BUCKET_SIZE is Some(_))
// -----------------------------------------------------------------------------

fn save_bucket(
    cn: &mut Vec<Expr>,
    bucket: &mut Vec<Expr>,
    out0: Num,
    n: usize,
    cache: &Cache,
    hashset_cache: &HashSetCache,
) {
    if bucket.is_empty() {
        return;
    }
    for expr in bucket.iter() {
        let uses_required_vars = expr
            .var_count
            .iter()
            .zip(INPUTS.iter())
            .all(|(&c, i)| c >= i.min_uses);

        if uses_required_vars && Matcher::match_all(expr) {
            println!("{expr}");
        }
    }

    if !Matcher::MATCH_1BY1 && is_leaf_expr(bucket[0].op_idx, n) {
        bucket.clear();
        return;
    }

    if n <= MAX_LENGTH - 3 {
        bucket.retain(|expr| {
            if n <= MAX_CACHE_LENGTH && !HAS_UNLIMITED_VAR {
                let cant_use_more_vars = expr
                    .var_count
                    .iter()
                    .zip(INPUTS.iter())
                    .all(|(&c, inp)| c == inp.max_uses);
                if cant_use_more_vars && Matcher::output_has_conflict(&expr.output) {
                    return false;
                }
            }
            hashset_cache
                .get::<NonNullExpr>(&expr.into())
                .is_none_or(|e| e.as_ref().prec() < expr.prec())
        });
        if bucket.is_empty() {
            return;
        }
    }

    if n > MAX_CACHE_LENGTH {
        for dfs_len in n + 1 + MIN_BINARY_OP_LEN..=MAX_LENGTH {
            find_binary_expressions_bucketed::<true>(
                cn,
                cache,
                hashset_cache,
                dfs_len,
                n,
                bucket,
                out0,
            );
        }
        if n + 1 <= MAX_LENGTH && bucket[0].prec() >= UnaryOp::PREC {
            find_unary_expressions_bucketed(cn, cache, hashset_cache, n + 1, bucket, out0, true);
        }
        if !is_leaf_expr(OP_INDEX_PARENS, n + 2) {
            find_parens_expressions_bucketed(cn, cache, hashset_cache, n + 2, bucket, out0, true);
        }
        bucket.clear();
    } else {
        cn.append(bucket);
    }
}

#[inline(always)]
fn find_binary_operators_bucketed<const IDX: usize>(
    cn: &mut Vec<Expr>,
    bucket_left: &[Expr],
    bucket_right: &[Expr],
    n: usize,
    out0: Num,
    cache: &Cache,
    hashset_cache: &HashSetCache,
    new_bucket: &mut Vec<Expr>,
    check_match: bool,
) {
    let op = &BINARY_OPERATORS[IDX];
    let op_idx = OP_BINARY_INDEX_TABLE[IDX];
    for el in bucket_left {
        for er in bucket_right {
            if el.is_literal() && er.is_literal() {
                continue;
            }
            let Some(var_count) = add_var_counts(el.var_count, er.var_count, n) else {
                continue;
            };
            if op.can_apply(el, er) {
                if check_match {
                    if Matcher::match_binary_1by1(el, er, op_idx, op) {
                        println!("{el}{op_idx}{er}");
                    }
                } else if let Some(output) = op.vec_apply(el.output.clone(), &er.output) {
                    new_bucket.push(Expr::bin(el.into(), er.into(), op_idx, var_count, output));

                    if new_bucket.len() == Matcher::MAX_BUCKET_SIZE.unwrap() {
                        save_bucket(cn, &mut *new_bucket, out0, n, cache, hashset_cache);
                    }
                }
            }
        }
    }
    if !new_bucket.is_empty() {
        save_bucket(cn, &mut *new_bucket, out0, n, cache, hashset_cache);
    }
}

pub fn find_binary_expressions_bucketed<const BI_DIRECTIONAL: bool>(
    cn: &mut Vec<Expr>,
    cache: &Cache,
    hashset_cache: &HashSetCache,
    n: usize,
    k: usize,
    bucket: &[Expr],
    out0: Num,
) {
    let mut new_bucket = Vec::new();

    // When BI_DIRECTIONAL is true (SAME_OP case), all expressions in bucket share the same op_idx/prec
    let bucket_prec = if BI_DIRECTIONAL {
        Some(bucket[0].prec())
    } else {
        None
    };

    seq!(op_len in 0..=5 {
        if n <= k + op_len {
            return;
        }
        let cache_level = &cache[n - k - op_len];
        let mut start = 0usize;
        for &(out0_other, len) in &cache_level.out0_buckets {
            let len = len as usize;
            seq!(idx in 0..100 {
                if let (Some(&op_idx), Some(op)) = (OP_BINARY_INDEX_TABLE.get(idx), BINARY_OPERATORS.get(idx)) {
                    if op.name.len() == op_len {
                        let op_prec = op.prec;

                        // Check if bucket_prec can satisfy can_apply for this operator
                        let can_apply_left = if let Some(bp) = bucket_prec {
                            if op.commutative {
                                bp >= op_prec
                            } else if op.right_assoc {
                                bp > op_prec
                            } else {
                                bp >= op_prec
                            }
                        } else {
                            true
                        };

                        let can_apply_right = if BI_DIRECTIONAL {
                            if let Some(bp) = bucket_prec {
                                if op.commutative {
                                    bp >= op_prec
                                } else if op.right_assoc {
                                    bp >= op_prec
                                } else {
                                    bp > op_prec
                                }
                            } else {
                                true
                            }
                        } else {
                            false
                        };

                        // Forward direction: bucket as left operand (el)
                        if can_apply_left {
                            if let Some(new_out0) = op.apply_(out0, out0_other) {
                                let check_match = Matcher::MATCH_1BY1 && is_leaf_expr(op_idx, n);
                                if !check_match || Matcher::new().match_one(0, new_out0) {
                                    find_binary_operators_bucketed::<idx>(
                                        cn, bucket, &cache_level.exprs[start..start + len], n,
                                        new_out0, cache, hashset_cache,
                                        &mut new_bucket, check_match,
                                    );
                                }
                            }
                        }

                        // Backward direction: bucket as right operand (er) - only for BI_DIRECTIONAL
                        if can_apply_right {
                            if let Some(new_out0) = op.apply_(out0_other, out0) {
                                let check_match = Matcher::MATCH_1BY1 && is_leaf_expr(op_idx, n);
                                if !check_match || Matcher::new().match_one(0, new_out0) {
                                    find_binary_operators_bucketed::<idx>(
                                        cn, &cache_level.exprs[start..start + len], bucket, n,
                                        new_out0, cache, hashset_cache,
                                        &mut new_bucket, check_match,
                                    );
                                }
                            }
                        }
                    }
                }
            });
            start += len;
        }
    });
}

pub fn find_unary_expressions_bucketed(
    cn: &mut Vec<Expr>,
    cache: &Cache,
    hashset_cache: &HashSetCache,
    n: usize,
    bucket: &[Expr],
    out0: Num,
    same_op: bool,
) {
    let mut new_bucket = Vec::new();
    seq!(idx in 0..10 {
        if let (Some(&op_idx), Some(op)) = (OP_UNARY_INDEX_TABLE.get(idx), UNARY_OPERATORS.get(idx)) {
            let new_out0 = op.apply_(out0);
            let check_match = Matcher::MATCH_1BY1 && is_leaf_expr(op_idx, n);
            let bucket_can_apply = !same_op
                || std::ptr::fn_addr_eq(op.can_apply, can_apply_unary_always as fn(&Expr) -> bool)
                || op.can_apply(&bucket[0]);
            if bucket_can_apply && (!check_match || Matcher::new().match_one(0, new_out0)) {
                for er in bucket {
                    if !can_use_required_vars(er.var_count, n) { continue; }
                    if same_op || op.can_apply(er) {
                        if check_match {
                            if Matcher::match_unary_1by1(er, op_idx, op) {
                                println!("{op_idx}{er}");
                            }
                        } else {
                            new_bucket.push(Expr::unary(er, op_idx, op.vec_apply(er.output.clone())));
                        }
                    }
                }
                if !new_bucket.is_empty() {
                    save_bucket(cn, &mut new_bucket, new_out0, n, cache, hashset_cache);
                }
            }
        }
    });
}

pub fn find_parens_expressions_bucketed(
    cn: &mut Vec<Expr>,
    cache: &Cache,
    hashset_cache: &HashSetCache,
    n: usize,
    bucket: &[Expr],
    out0: Num,
    same_op: bool,
) {
    if n < 4 || is_leaf_expr(OP_INDEX_PARENS, n) {
        return;
    }

    let mut new_bucket = Vec::with_capacity(bucket.len());
    for er in bucket {
        if can_use_required_vars(er.var_count, n) && (same_op || er.op_idx < OP_INDEX_PARENS) {
            new_bucket.push(Expr::parens(er));
        }
    }
    if !new_bucket.is_empty() {
        save_bucket(cn, &mut new_bucket, out0, n, cache, hashset_cache);
    }
}
