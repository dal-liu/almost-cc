mod liveness;
mod reaching_def;
mod r#trait;

pub use liveness::{LivenessResult, compute_liveness};
pub use reaching_def::{ReachingDefResult, compute_reaching_def};
