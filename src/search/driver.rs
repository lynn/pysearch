use super::*;

// -----------------------------------------------------------------------------
// MAIN SEARCH LOGIC
// -----------------------------------------------------------------------------

fn find_variables_and_literals(cn: &mut Vec<Expr>, n: usize) {
    for (i, input) in INPUTS.iter().enumerate() {
        if n == input.name.len() {
            cn.push(Expr::variable(i, Vector::from_slice(input.vec)));
        }
    }
    for &lit in LITERALS {
        if positive_integer_length(lit) == n {
            cn.push(Expr::literal(lit));
        }
    }
    if MAX_LITERAL > 0 {
        if let Some(m) = (10 as Num).checked_pow(n as u32 - 1) {
            for lit in m..=m.saturating_mul(9).saturating_add(m - 1).min(MAX_LITERAL) {
                cn.push(Expr::literal(lit));
            }
        }
    }
}

fn add_to_cache(mut cn: Vec<Expr>, cache: &mut Cache, hashset_cache: &mut HashSetCache) {
    let mut idx = 0;
    let start_ptr = cn.as_ptr();
    while idx < cn.len() {
        let expr = &cn[idx];
        match hashset_cache.entry(expr.into()) {
            Entry::Occupied(e) => {
                let oe = e.get();
                if expr.prec() > oe.as_ref().prec() {
                    if oe.as_ptr() >= start_ptr && oe.as_ptr() < unsafe { start_ptr.add(idx) } {
                        unsafe {
                            *oe.as_mut_ptr() = cn.swap_remove(idx);
                        }
                    } else {
                        hashset_cache.replace(expr.into());
                        idx += 1;
                    }
                } else {
                    cn.swap_remove(idx);
                }
            }
            Entry::Vacant(e) => {
                e.insert();
                if hashset_cache.len() == hashset_cache.capacity() {
                    cn.shrink_to_fit();
                }
                idx += 1;
            }
        }
    }

    if Matcher::MAX_BUCKET_SIZE.is_some() {
        for expr in &cn {
            let expr_key: NonNullExpr = expr.into();
            let expr_ptr = expr_key.as_ptr();
            if let Entry::Occupied(e) = hashset_cache.entry(expr_key) {
                if e.get().as_ptr() == expr_ptr {
                    e.remove();
                }
            }
        }
        cn.sort_by_key(|e| e.output[0]);
        for expr in &cn {
            hashset_cache.insert(expr.into());
        }
    }

    cn.shrink_to_fit();
    hashset_cache.shrink_to_fit();

    let mut out0_buckets = Vec::new();
    if let Some(max_bucket_size) = Matcher::MAX_BUCKET_SIZE {
        if !cn.is_empty() {
            let mut start = 0;
            let mut last_val = cn[0].output[0];

            for i in 1..cn.len() {
                let val = cn[i].output[0];
                if val != last_val || i - start == max_bucket_size {
                    out0_buckets.push((last_val, (i - start) as u32));
                    start = i;
                    last_val = val;
                }
            }
            out0_buckets.push((last_val, (cn.len() - start) as u32));
        }
    }
    out0_buckets.shrink_to_fit();

    cache.push(CacheLevel {
        exprs: cn,
        out0_buckets,
    });
}

pub fn find_expressions_multithread(
    mut_cache: &mut Cache,
    mut_hashset_cache: &mut HashSetCache,
    n: usize,
) {
    let cache = &*mut_cache;
    let hashset_cache = &*mut_hashset_cache;

    let mut cn: Vec<Expr>;

    if Matcher::MAX_BUCKET_SIZE.is_some() {
        cn = (1..n.saturating_sub(MIN_BINARY_OP_LEN))
            .into_par_iter()
            .flat_map(|k| {
                iter_buckets(&cache[k])
                    .par_bridge()
                    .map(move |(bucket, out0)| {
                        let mut cn = Vec::new();
                        find_binary_expressions_bucketed::<false>(
                            &mut cn,
                            cache,
                            hashset_cache,
                            n,
                            k,
                            bucket,
                            out0,
                        );
                        cn
                    })
            })
            .chain(
                iter_buckets(
                    &cache[if n >= 4 && !is_leaf_expr(OP_INDEX_PARENS, n) {
                        n - 2
                    } else {
                        0
                    }],
                )
                .par_bridge()
                .map(move |(bucket, out0)| {
                    let mut cn = Vec::new();
                    find_parens_expressions_bucketed(
                        &mut cn,
                        cache,
                        hashset_cache,
                        n,
                        bucket,
                        out0,
                        false,
                    );
                    cn
                }),
            )
            .chain(
                iter_buckets(&cache[n - 1])
                    .par_bridge()
                    .map(move |(bucket, out0)| {
                        let mut cn = Vec::new();
                        find_unary_expressions_bucketed(
                            &mut cn,
                            cache,
                            hashset_cache,
                            n,
                            bucket,
                            out0,
                            false,
                        );
                        cn
                    }),
            )
            .flatten_iter()
            .collect();
    } else {
        cn = (1..n.saturating_sub(MIN_BINARY_OP_LEN))
            .into_par_iter()
            .flat_map(|k| {
                cache[k].exprs.par_iter().map(move |r| {
                    let mut cn = Vec::new();
                    find_binary_expressions_single::<false>(&mut cn, cache, hashset_cache, n, k, r);
                    cn
                })
            })
            .chain(
                std::iter::once_with(|| {
                    let mut cn = Vec::new();
                    find_parens_expressions_single(&mut cn, cache, hashset_cache, n);
                    cn
                })
                .par_bridge(),
            )
            .chain(
                std::iter::once_with(|| {
                    let mut cn = Vec::new();
                    find_unary_expressions_single(&mut cn, cache, hashset_cache, n);
                    cn
                })
                .par_bridge(),
            )
            .flatten_iter()
            .collect();
    }

    find_variables_and_literals(&mut cn, n);
    add_to_cache(cn, mut_cache, mut_hashset_cache);
}

pub fn find_expressions(cache: &mut Cache, hashset_cache: &mut HashSetCache, n: usize) {
    let mut cn = Vec::new();

    find_variables_and_literals(&mut cn, n);

    if Matcher::MAX_BUCKET_SIZE.is_some() {
        for k in 1..n.saturating_sub(MIN_BINARY_OP_LEN) {
            for (bucket, out0) in iter_buckets(&cache[k]) {
                find_binary_expressions_bucketed::<false>(
                    &mut cn,
                    cache,
                    hashset_cache,
                    n,
                    k,
                    bucket,
                    out0,
                );
            }
        }

        if n >= 4 && !is_leaf_expr(OP_INDEX_PARENS, n) {
            for (bucket, out0) in iter_buckets(&cache[n - 2]) {
                find_parens_expressions_bucketed(
                    &mut cn,
                    cache,
                    hashset_cache,
                    n,
                    bucket,
                    out0,
                    false,
                );
            }
        }

        if n >= 2 {
            for (bucket, out0) in iter_buckets(&cache[n - 1]) {
                find_unary_expressions_bucketed(
                    &mut cn,
                    cache,
                    hashset_cache,
                    n,
                    bucket,
                    out0,
                    false,
                );
            }
        }
    } else {
        find_parens_expressions_single(&mut cn, cache, hashset_cache, n);
        find_unary_expressions_single(&mut cn, cache, hashset_cache, n);
        for k in 1..n.saturating_sub(MIN_BINARY_OP_LEN) {
            for r in &cache[k].exprs {
                find_binary_expressions_single::<false>(&mut cn, cache, hashset_cache, n, k, r);
            }
        }
    }

    add_to_cache(cn, cache, hashset_cache);
}

pub fn find_expressions_inverse(cache: &Cache, hashset_cache: &HashSetCache) {
    let goal_vec = Vector::from_slice(GOAL);
    cache.par_iter().for_each(|level| {
        level.exprs.par_iter().for_each(|er| {
            seq!(idx in 0..100 {
                if let (Some(&op_idx), Some(op)) = (OP_BINARY_INDEX_TABLE.get(idx), BINARY_OPERATORS.get(idx)) {
                    if let Some(output) = op.vec_apply_inverse(er.output.clone(), &goal_vec) {
                        if let Some(el) = hashset_cache.get(&output) {
                            let el = el.as_ref();
                            if op.can_apply(el, er)
                                && el.var_count.iter().zip(er.var_count.iter()).zip(INPUTS.iter())
                                    .all(|((&l, &r), i)| l + r >= i.min_uses && l + r <= i.max_uses) {
                                println!("{el}{op_idx}{er}");
                            }
                        }
                    }
                }
            });
        });
    });
}
