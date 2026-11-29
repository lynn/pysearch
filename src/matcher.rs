use crate::params::{Num, GOAL};
use crate::{
    expr::Expr,
    operator::{BinaryOp, OpIndex, UnaryOp},
    vec::Vector,
};

/// The Match trait provides default implementation for a simple matcher.
/// A custom matcher in params.rs can override any constants or methods.
pub trait Match: Sized {
    /// Evaluate leaf candidates one output at a time, short-circuiting on the
    /// first output that fails `match_one`, instead of materializing the whole
    /// output `Vector` (and `Expr`) first.
    ///
    /// Keep it `true` (default) when `match_one` usually rejects early since the
    /// saved vector/expr construction dominates at the leaves.
    ///
    /// Set it to `false` when `match_one` rarely rejects early. then the
    /// per-output loop just adds overhead and the full `match_all` path is
    /// cheaper.
    const MATCH_1BY1: bool = true;

    /// Maximum number of expressions allowed in a bucket, or `None` to disable
    /// bucketing by first output value.
    ///
    /// When `Some(n)`, cached expressions are bucketed by their first output
    /// value (`output[0]`) and each bucket is pruned when `match_one(0, _)` is
    /// `false`. Keep it `Some(_)` (default) when matching on `output[0]` is
    /// selective then almost every combination is skipped and the bucketing
    /// overhead is negligible.
    ///
    /// Set it to `None` when `match_one(0, _)` is rarely `false`; then the
    /// bucketing loop adds overhead and matching one expression at a time is
    /// cheaper.
    const MAX_BUCKET_SIZE: Option<usize> = Some(1024);

    fn new() -> Self;

    fn match_one(&mut self, index: usize, output: Num) -> bool {
        output == GOAL[index]
    }

    // Will be called after match_one returns true for all outputs
    fn match_final(self, _el: Option<&Expr>, _er: &Expr, _op: OpIndex) -> bool {
        true
    }

    fn match_all(expr: &Expr) -> bool {
        let mut matcher = Self::new();
        expr.output
            .iter()
            .enumerate()
            .all(|(i, &o)| matcher.match_one(i, o))
            && matcher.match_final(
                expr.left.map(|e| unsafe { e.as_ref() }),
                unsafe { expr.right.unwrap().as_ref() },
                expr.op_idx,
            )
    }

    /// Match a binary candidate one output at a time (see [`Self::MATCH_1BY1`]).
    /// Returns `true` when the candidate matches.
    fn match_binary_1by1(el: &Expr, er: &Expr, op_idx: OpIndex, op: &BinaryOp) -> bool {
        let mut matcher = Self::new();
        el.output
            .iter()
            .zip(er.output.iter())
            .enumerate()
            .all(|(i, (&ol, &or))| match op.apply_(ol, or) {
                Some(o) => matcher.match_one(i, o),
                None => false,
            })
            && matcher.match_final(Some(el), er, op_idx)
    }

    /// Match a unary candidate one output at a time (see [`Self::MATCH_1BY1`]).
    /// Returns `true` when the candidate matches.
    fn match_unary_1by1(er: &Expr, op_idx: OpIndex, op: &UnaryOp) -> bool {
        let mut matcher = Self::new();
        er.output
            .iter()
            .enumerate()
            .all(|(i, &or)| matcher.match_one(i, op.apply_(or)))
            && matcher.match_final(None, er, op_idx)
    }

    fn output_has_conflict(output: &Vector) -> bool {
        let mut mp = hashbrown::HashMap::new();
        for i in 0..GOAL.len() {
            if let Some(old) = mp.insert(output[i], GOAL[i]) {
                if old != GOAL[i] {
                    return true;
                }
            }
        }
        false
    }
}
