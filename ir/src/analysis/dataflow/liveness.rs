use ir::*;
use utils::bitvector::BitVector;
use utils::interner::Interner;

use crate::analysis::dataflow::r#trait::{Dataflow, Direction};

#[derive(Debug)]
pub struct LivenessResult {
    pub interner: Interner<SymbolId>,
    pub out: Vec<Vec<BitVector>>,
}

#[derive(Debug)]
struct LivenessAnalysis {
    interner: Interner<SymbolId>,
    block_gen: Vec<BitVector>,
    block_kill: Vec<BitVector>,
}

impl LivenessAnalysis {
    pub fn new(func: &Function) -> Self {
        let interner: Interner<SymbolId> = func
            .basic_blocks
            .iter()
            .flat_map(|block| block.instructions_and_terminator())
            .flat_map(|inst| {
                inst.uses()
                    .filter_map(|use_| match use_ {
                        Value::Variable(var) => Some(var),
                        _ => None,
                    })
                    .chain(inst.defs())
            })
            .chain(func.params.iter().map(|param| &param.var))
            .copied()
            .collect();

        let num_vars = interner.len();
        let num_blocks = func.basic_blocks.len();
        let mut block_gen = vec![BitVector::new(num_vars); num_blocks];
        let mut block_kill = vec![BitVector::new(num_vars); num_blocks];

        for (i, block) in func.basic_blocks.iter().enumerate() {
            for inst in block.instructions_and_terminator() {
                block_gen[i].set_from(inst.uses().filter_map(|use_| match use_ {
                    Value::Variable(var) => {
                        let j = interner.get(var);
                        (!block_kill[i].test(j)).then_some(j)
                    }
                    _ => None,
                }));
                block_kill[i].set_from(inst.defs().iter().map(|def| interner.get(def)));
            }
        }

        LivenessAnalysis {
            interner,
            block_gen,
            block_kill,
        }
    }
}

impl Dataflow for LivenessAnalysis {
    const DIRECTION: Direction = Direction::Backward;

    fn boundary(&self) -> BitVector {
        BitVector::new(self.interner.len())
    }

    fn meet(&self, current: &mut BitVector, other: &BitVector) {
        current.union(other);
    }

    fn transfer(&self, input: &BitVector, block_id: BlockId) -> BitVector {
        let mut output = input.clone();
        output.difference(&self.block_kill[block_id.0]);
        output.union(&self.block_gen[block_id.0]);
        output
    }
}

pub fn compute_liveness(func: &Function) -> LivenessResult {
    let liveness = LivenessAnalysis::new(func);
    let (block_out, _) = liveness.solve(func);

    let empty_dataflow_set = || -> Vec<Vec<BitVector>> {
        func.basic_blocks
            .iter()
            .map(|block| {
                vec![BitVector::new(liveness.interner.len()); block.instructions.len() + 1]
            })
            .collect()
    };

    let mut inst_in = empty_dataflow_set();
    let mut inst_out = empty_dataflow_set();

    for (i, block) in func.basic_blocks.iter().enumerate() {
        for (j, inst) in block
            .instructions_and_terminator()
            .collect::<Vec<&Instruction>>()
            .into_iter()
            .enumerate()
            .rev()
        {
            inst_out[i][j] = if j == block.instructions.len() {
                block_out[i].clone()
            } else {
                inst_in[i][j + 1].clone()
            };

            inst_in[i][j] = inst_out[i][j].clone();
            inst_in[i][j].reset_from(inst.defs().iter().map(|def| liveness.interner.get(def)));
            inst_in[i][j].set_from(inst.uses().filter_map(|use_| match use_ {
                Value::Variable(var) => Some(liveness.interner.get(var)),
                _ => None,
            }));
        }
    }

    LivenessResult {
        interner: liveness.interner,
        out: inst_out,
    }
}
