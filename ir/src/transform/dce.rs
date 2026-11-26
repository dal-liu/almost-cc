use std::collections::HashSet;
use std::mem;

use ir::*;

use crate::analysis::dataflow::compute_liveness;

pub fn run_dce_pass(func: &mut Function) -> bool {
    let liveness = compute_liveness(func);
    let mut to_delete = HashSet::new();

    for (i, block) in func.basic_blocks.iter().enumerate() {
        for (j, inst) in block.instructions.iter().enumerate() {
            if matches!(
                inst,
                Instruction::Define { .. }
                    | Instruction::Call { .. }
                    | Instruction::CallResult { .. }
            ) {
                continue;
            }

            if let Some(def) = inst.defs()
                && !liveness.out[i][j].test(liveness.interner.get(def))
            {
                to_delete.insert(InstId(i, j));
            }
        }
    }

    for (i, block) in func.basic_blocks.iter_mut().enumerate() {
        let num_insts = block.instructions.len();

        for live in mem::replace(&mut block.instructions, Vec::with_capacity(num_insts))
            .into_iter()
            .enumerate()
            .filter_map(|(j, inst)| (!to_delete.contains(&InstId(i, j))).then_some(inst))
        {
            block.instructions.push(live);
        }
    }

    !to_delete.is_empty()
}
