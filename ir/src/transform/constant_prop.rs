use std::collections::HashMap;
use std::iter;

use ir::*;

use crate::analysis::dataflow::compute_reaching_def;
use crate::analysis::def_use::DefUseChain;

#[derive(Debug)]
enum LatticeCell {
    Undefined,
    Constant(i64),
    Overdefined,
}

pub fn run_constant_prop_pass(func: &mut Function) -> bool {
    let reaching_def = compute_reaching_def(func);
    let def_use = DefUseChain::new(func, &reaching_def);
    let mut modified = false;
    let mut to_replace = HashMap::new();

    for (i, block) in func.basic_blocks.iter().enumerate() {
        for (j, inst) in block.instructions.iter().enumerate() {
            for &user in &def_use.users[&InstId(i, j)] {
                let cells = to_replace.entry(user).or_insert_with_key(|&user| {
                    func.instruction(user)
                        .into_iter()
                        .flat_map(|inst| inst.uses())
                        .filter_map(|use_| match use_ {
                            Value::Variable(var) => Some((*var, LatticeCell::Undefined)),
                            _ => None,
                        })
                        .collect::<HashMap<SymbolId, LatticeCell>>()
                });

                match inst {
                    Instruction::Assign {
                        dst,
                        src: Value::Number(num),
                    } => {
                        if let Some(cell) = cells.get_mut(&dst) {
                            match cell {
                                LatticeCell::Undefined => *cell = LatticeCell::Constant(*num),
                                LatticeCell::Constant(constant) if *constant != *num => {
                                    *cell = LatticeCell::Overdefined
                                }
                                _ => (),
                            }
                        }
                    }
                    _ => {
                        if let Some(dst) = inst.defs() {
                            if let Some(cell) = cells.get_mut(dst) {
                                *cell = LatticeCell::Overdefined;
                            }
                        }
                    }
                }
            }
        }
    }

    for (i, block) in func.basic_blocks.iter_mut().enumerate() {
        for (j, inst) in block
            .instructions
            .iter_mut()
            .chain(iter::once(&mut block.terminator))
            .enumerate()
        {
            if let Some(cells) = to_replace.get(&InstId(i, j)) {
                for use_ in inst.uses_mut() {
                    if let Value::Variable(var) = use_ {
                        if let Some(&LatticeCell::Constant(num)) = cells.get(var) {
                            *use_ = Value::Number(num);
                            modified = true;
                        }
                    };
                }
            };
        }
    }

    modified
}
