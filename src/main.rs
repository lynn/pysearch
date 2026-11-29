mod expr;
mod matcher;
mod operator;
mod search;
mod vec;

#[path = "params.rs"]
mod params;

use expr::Expr;
use operator::MIN_BINARY_OP_LEN;
use params::*;
use search::{
    find_expressions, find_expressions_inverse, find_expressions_multithread, Cache, CacheLevel,
    HashSetCache,
};

use hashbrown::HashSet;
use std::time::Instant;

fn validate_input() {
    assert!(!INPUTS.is_empty(), "INPUTS must not be empty");
    assert!(!GOAL.is_empty(), "GOAL must not be empty");
    assert!(
        MAX_CACHE_LENGTH >= 1 && MAX_CACHE_LENGTH < MAX_LENGTH,
        "MAX_CACHE_LENGTH must satisfy 1 <= MAX_CACHE_LENGTH < MAX_LENGTH"
    );
    assert!(
        MIN_MULTITHREAD_LENGTH >= 1,
        "MIN_MULTITHREAD_LENGTH must be at least 1"
    );

    for i in INPUTS {
        assert_eq!(
            i.vec.len(),
            GOAL.len(),
            "INPUTS and GOAL must have equal length"
        );
        assert_ne!(i.max_uses, 0, "INPUTS maximum uses must be non-zero");
        assert!(
            i.min_uses <= i.max_uses,
            "INPUTS minimum uses must not exceed maximum uses"
        );
        assert!(
            !i.name.is_empty() && i.name.len() <= MAX_LENGTH,
            "INPUTS name length must be in 1..=MAX_LENGTH"
        );
    }

    assert!(
        INPUTS.iter().map(|i| i.min_uses as usize).sum::<usize>() * (1 + MIN_BINARY_OP_LEN)
            <= MAX_LENGTH + 1,
        "The minimum uses requirement will never be met"
    );

    let mut input_set = HashSet::new();
    for i in 0..INPUTS[0].vec.len() {
        let mut input = [0; INPUTS.len()];
        for j in 0..INPUTS.len() {
            input[j] = INPUTS[j].vec[i];
        }
        assert!(input_set.insert(input), "duplicated input {:?}", input);
    }
}

fn main() {
    validate_input();

    let mut cache: Cache = vec![CacheLevel {
        exprs: Vec::new(),
        out0_buckets: Vec::new(),
    }];
    let mut hashset_cache: HashSetCache = HashSetCache::new();
    let mut total_count = 0;

    println!("sizeof(Expr) = {}", std::mem::size_of::<Expr>());
    let start = Instant::now();

    for n in 1..=MAX_LENGTH {
        match n {
            0..=MAX_CACHE_LENGTH | MAX_LENGTH => println!("Finding length {n}..."),
            _ => println!("Finding length {n}-{MAX_LENGTH}..."),
        }

        let layer_start = Instant::now();

        if n >= MIN_MULTITHREAD_LENGTH {
            find_expressions_multithread(&mut cache, &mut hashset_cache, n);
        } else {
            find_expressions(&mut cache, &mut hashset_cache, n);
        }

        let count = cache[n].exprs.len();
        total_count += count;
        let time = layer_start.elapsed();
        println!("Cached {count} expressions in {time:?}");

        let total_time = start.elapsed();
        println!("Total: {total_count} expressions in {total_time:?}\n");

        if ENABLE_INVERSE_SEARCH && n == MAX_CACHE_LENGTH {
            println!(
                "Finding length {n}-{} with invertible operators...",
                2 * n + 1
            );
            let inverse_start = Instant::now();
            find_expressions_inverse(&cache, &hashset_cache);
            let time = inverse_start.elapsed();
            println!("Explored expressions with invertible operators in {time:?}\n");
        }
    }
    println!();
}
