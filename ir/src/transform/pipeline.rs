use ir::*;

use crate::analysis::dataflow::compute_liveness;
use crate::analysis::dataflow::compute_reaching_def;
use crate::analysis::def_use::DefUseChain;

pub fn run_opt_pipeline(prog: &mut Program) {
    for func in &mut prog.functions {
        let reaching_def = compute_reaching_def(func);
        let def_use = DefUseChain::new(func, &reaching_def);
        std::hint::black_box(def_use);

        let liveness = compute_liveness(func);
        std::hint::black_box(liveness);
    }
}
