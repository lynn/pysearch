mod bucketed;
mod driver;
mod single;
mod types;

pub use bucketed::*;
pub use driver::*;
pub use single::*;
pub use types::*;

use crate::expr::{Expr, NonNullExpr, VarCount};
use crate::matcher::Match as _;
use crate::operator::*;
use crate::params::*;
use crate::vec::Vector;

use hashbrown::{hash_set::Entry, HashSet};
use rayon::prelude::*;
use seq_macro::seq;
