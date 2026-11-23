use std::collections::{HashMap, HashSet};

use ir::*;

use crate::analysis::dataflow::ReachingDefResult;

#[derive(Debug)]
pub struct DefUseChain {
    pub users: HashMap<InstId, HashSet<InstId>>,
}

impl DefUseChain {
    pub fn new(func: &Function, reaching_def: &ReachingDefResult) -> Self {
        let mut users: HashMap<InstId, HashSet<InstId>> = HashMap::new();

        for (i, block) in func.basic_blocks.iter().enumerate() {
            for (j, inst) in block.instructions_and_terminator().enumerate() {
                users.insert(InstId(i, j), HashSet::new());

                for &use_ in inst.uses().filter_map(|val| match val {
                    Value::Variable(var) => Some(var),
                    _ => None,
                }) {
                    for &def_id in reaching_def.in_[i][j]
                        .iter()
                        .map(|idx| reaching_def.interner.resolve(idx))
                    {
                        if def_id.0 == func.basic_blocks.len() {
                            if func.params[def_id.1].var == use_ {
                                users.entry(def_id).or_default().insert(InstId(i, j));
                            }
                        } else {
                            if func
                                .instruction(def_id)
                                .expect("inst id should be valid")
                                .defs()
                                .is_some_and(|&def| def == use_)
                            {
                                users.entry(def_id).or_default().insert(InstId(i, j));
                            }
                        }
                    }
                }
            }
        }

        Self { users }
    }
}
