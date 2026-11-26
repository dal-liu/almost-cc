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
                users.entry(InstId(i, j)).or_default();

                for &def_id in reaching_def.in_[i][j]
                    .iter()
                    .map(|idx| reaching_def.interner.resolve(idx))
                {
                    let def = if def_id.0 == func.basic_blocks.len() {
                        func.params[def_id.1].var
                    } else {
                        let Some(def_inst) = func.instruction(def_id) else {
                            continue;
                        };
                        let Some(&def) = def_inst.defs() else {
                            continue;
                        };
                        def
                    };

                    if inst
                        .uses()
                        .any(|use_| matches!(use_, Value::Variable(var) if *var == def))
                    {
                        users.entry(def_id).or_default().insert(InstId(i, j));
                    }
                }
            }
        }

        Self { users }
    }
}
