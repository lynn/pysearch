use super::*;

pub struct CacheLevel {
    pub exprs: Vec<Expr>,
    /// Runs of consecutive expressions that share the same `output[0]`, stored
    /// as `(output[0], len)` pairs. Empty when bucketing is disabled.
    pub out0_buckets: Vec<(Num, u32)>,
}

pub type Cache = Vec<CacheLevel>;
pub type HashSetCache = HashSet<NonNullExpr>;

pub const HAS_UNLIMITED_VAR: bool = has_unlimited_var();

const fn has_unlimited_var() -> bool {
    let mut i = 0;
    while i < INPUTS.len() {
        if INPUTS[i].max_uses == u8::MAX {
            return true;
        }
        i += 1;
    }
    false
}

pub fn positive_integer_length(mut k: Num) -> usize {
    let mut l = 1;
    while k >= 10 {
        k /= 10;
        l += 1;
    }
    l
}

pub fn can_use_required_vars(var_count: VarCount, length: usize) -> bool {
    let missing_uses: u8 = var_count
        .iter()
        .zip(INPUTS.iter())
        .map(|(&c, i)| i.min_uses.saturating_sub(c))
        .sum();
    length + missing_uses as usize * (1 + MIN_BINARY_OP_LEN) <= MAX_LENGTH
}

pub fn is_leaf_expr(op_idx: OpIndex, length: usize) -> bool {
    length == MAX_LENGTH
        || length == MAX_LENGTH - 1 && (UNARY_OPERATORS.len() == 0 || op_idx.prec() < UnaryOp::PREC)
}

/// Iterate the `(bucket, output[0])` pairs of a cache level. Each bucket is a
/// slice of `exprs` whose first output value equals `output[0]`.
#[inline(always)]
pub fn iter_buckets<'a>(cache_level: &'a CacheLevel) -> impl Iterator<Item = (&'a [Expr], Num)> {
    let mut start = 0;
    cache_level.out0_buckets.iter().map(move |&(out0, len)| {
        let bucket = &cache_level.exprs[start..start + len as usize];
        start += len as usize;
        (bucket, out0)
    })
}

pub fn add_var_counts(mut vc1: VarCount, vc2: VarCount, length: usize) -> Option<VarCount> {
    for ((c1, c2), input) in vc1.iter_mut().zip(vc2).zip(INPUTS.iter()) {
        *c1 += c2;
        if *c1 > input.max_uses {
            return None;
        }
    }
    if !can_use_required_vars(vc1, length) {
        return None;
    }
    Some(vc1)
}
