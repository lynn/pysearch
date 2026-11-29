use super::*;

// -----------------------------------------------------------------------------
// SINGLE EXPR LOGIC (Used when Matcher::MAX_BUCKET_SIZE is None)
// -----------------------------------------------------------------------------

fn save(cn: &mut Vec<Expr>, expr: Expr, n: usize, cache: &Cache, hashset_cache: &HashSetCache) {
    let uses_required_vars = expr
        .var_count
        .iter()
        .zip(INPUTS.iter())
        .all(|(&c, i)| c >= i.min_uses);

    if uses_required_vars && Matcher::match_all(&expr) {
        println!("{expr}");
        return;
    }

    if !Matcher::MATCH_1BY1 && is_leaf_expr(expr.op_idx, n) {
        return;
    }

    let cant_use_more_vars = !HAS_UNLIMITED_VAR
        && expr
            .var_count
            .iter()
            .zip(INPUTS.iter())
            .all(|(&c, i)| c == i.max_uses);

    if cant_use_more_vars && Matcher::output_has_conflict(&expr.output) {
        return;
    }

    if n <= MAX_LENGTH - 2 {
        let expr_ptr: NonNullExpr = (&expr).into();
        if let Some(e) = hashset_cache.get(&expr_ptr) {
            if e.as_ref().prec() >= expr.prec() {
                return;
            }
        }
    }

    if n > MAX_CACHE_LENGTH {
        for dfs_len in n + 1 + MIN_BINARY_OP_LEN..=MAX_LENGTH {
            find_binary_expressions_single::<true>(cn, cache, hashset_cache, dfs_len, n, &expr);
        }
        if n + 1 <= MAX_LENGTH {
            find_unary_operators_single(cn, cache, hashset_cache, n + 1, &expr);
        }
        if !is_leaf_expr(OP_INDEX_PARENS, n + 2) && expr.op_idx < OP_INDEX_PARENS {
            save(
                cn,
                Expr::parens((&expr).into()),
                n + 2,
                cache,
                hashset_cache,
            );
        }
        return;
    }

    cn.push(expr);
}

#[inline(always)]
fn find_binary_operators_single(
    cn: &mut Vec<Expr>,
    cache: &Cache,
    hashset_cache: &HashSetCache,
    n: usize,
    el: &Expr,
    er: &Expr,
    op_len: usize,
) {
    if er.is_literal() && el.is_literal() {
        return;
    }
    let Some(var_count) = add_var_counts(el.var_count, er.var_count, n) else {
        return;
    };
    seq!(idx in 0..100 {
        if let (Some(&op_idx), Some(op)) = (OP_BINARY_INDEX_TABLE.get(idx), BINARY_OPERATORS.get(idx)) {
            if op.name.len() == op_len && op.can_apply(el, er) {
                if Matcher::MATCH_1BY1 && is_leaf_expr(op_idx, n) {
                    if Matcher::match_binary_1by1(el, er, op_idx, op) {
                        println!("{el}{op_idx}{er}");
                    }
                } else if let Some(output) = op.vec_apply(el.output.clone(), &er.output) {
                    save(
                        cn,
                        Expr::bin(el.into(), er.into(), op_idx, var_count, output),
                        n,
                        cache,
                        hashset_cache,
                    );
                }
            }
        }
    });
}

pub fn find_binary_expressions_single<const BI_DIRECTIONAL: bool>(
    cn: &mut Vec<Expr>,
    cache: &Cache,
    hashset_cache: &HashSetCache,
    n: usize,
    k: usize,
    e_fixed: &Expr,
) {
    seq!(op_len in 0..=5 {
        if n <= k + op_len {
            return;
        }
        for e_other in &cache[n - k - op_len].exprs {
            if BI_DIRECTIONAL {
                find_binary_operators_single(cn, cache, hashset_cache, n, e_fixed, e_other, op_len);
            }
            find_binary_operators_single(cn, cache, hashset_cache, n, e_other, e_fixed, op_len);
        }
    });
}

#[inline(always)]
fn find_unary_operators_single(
    cn: &mut Vec<Expr>,
    cache: &Cache,
    hashset_cache: &HashSetCache,
    n: usize,
    er: &Expr,
) {
    if !can_use_required_vars(er.var_count, n) {
        return;
    }
    seq!(idx in 0..10 {
        if let (Some(&op_idx), Some(op)) = (OP_UNARY_INDEX_TABLE.get(idx), UNARY_OPERATORS.get(idx)) {
            if op.can_apply(er) {
                if Matcher::MATCH_1BY1 && is_leaf_expr(op_idx, n) {
                    if Matcher::match_unary_1by1(er, op_idx, op) {
                        println!("{op_idx}{er}");
                    }
                } else {
                    save(
                        cn,
                        Expr::unary(er, op_idx, op.vec_apply(er.output.clone())),
                        n,
                        cache,
                        hashset_cache,
                    );
                }
            }
        }
    });
}

pub fn find_unary_expressions_single(
    cn: &mut Vec<Expr>,
    cache: &Cache,
    hashset_cache: &HashSetCache,
    n: usize,
) {
    if n < 2 {
        return;
    }
    for r in &cache[n - 1].exprs {
        find_unary_operators_single(cn, cache, hashset_cache, n, r);
    }
}

pub fn find_parens_expressions_single(
    cn: &mut Vec<Expr>,
    cache: &Cache,
    hashset_cache: &HashSetCache,
    n: usize,
) {
    if n < 4 || is_leaf_expr(OP_INDEX_PARENS, n) {
        return;
    }
    for er in &cache[n - 2].exprs {
        if !can_use_required_vars(er.var_count, n) {
            continue;
        }
        if er.op_idx < OP_INDEX_PARENS {
            save(cn, Expr::parens(er), n, cache, hashset_cache);
        }
    }
}
