use std::collections::HashMap;
use std::fmt;
use std::hash::Hash;
use std::iter;

use utils::interner::{DisplayResolved, Interner};

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum Type {
    Int64,
    Array(usize),
    Tuple,
    Code,
    Void,
}

impl fmt::Display for Type {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Self::Int64 => write!(f, "int64"),
            Self::Array(ndims) => write!(f, "int64{}", "[]".repeat(*ndims)),
            Self::Tuple => write!(f, "tuple"),
            Self::Code => write!(f, "code"),
            Self::Void => write!(f, "void"),
        }
    }
}

#[derive(Debug, Clone, PartialEq, Eq, Hash)]
pub enum Callee {
    Value(Value),
    Print,
    Input,
    TupleError,
    TensorError,
    Allocate,
}

impl DisplayResolved for Callee {
    fn fmt_with(&self, f: &mut fmt::Formatter, interner: &Interner<String>) -> fmt::Result {
        match self {
            Self::Value(val) => write!(f, "{}", val.resolved(interner)),
            Self::Print => write!(f, "print"),
            Self::Input => write!(f, "input"),
            Self::TupleError => write!(f, "tuple-error"),
            Self::TensorError => write!(f, "tensor-error"),
            Self::Allocate => write!(f, "allocate"),
        }
    }
}

#[derive(Debug, Clone, PartialEq, Eq, Hash)]
pub enum Value {
    Variable(SymbolId),
    Function(SymbolId),
    Number(i64),
}

impl DisplayResolved for Value {
    fn fmt_with(&self, f: &mut fmt::Formatter, interner: &Interner<String>) -> fmt::Result {
        match self {
            Self::Variable(var) => write!(f, "%{}", var.resolved(interner)),
            Self::Function(callee) => write!(f, "@{}", callee.resolved(interner)),
            Self::Number(num) => write!(f, "{}", num),
        }
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, PartialOrd, Ord)]
pub struct SymbolId(pub usize);

impl DisplayResolved for SymbolId {
    fn fmt_with(&self, f: &mut fmt::Formatter, interner: &Interner<String>) -> fmt::Result {
        write!(f, "{}", interner.resolve(self.0))
    }
}

#[derive(Debug, Clone, PartialEq, Eq, Hash)]
pub enum BinaryOp {
    Add,
    Sub,
    Mul,
    BitAnd,
    Shl,
    Shr,
    Lt,
    Le,
    Eq,
    Ge,
    Gt,
}

impl fmt::Display for BinaryOp {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        use BinaryOp::*;

        let op = match self {
            Add => "+",
            Sub => "-",
            Mul => "*",
            BitAnd => "&",
            Shl => "<<",
            Shr => ">>",
            Lt => "<",
            Le => "<=",
            Eq => "=",
            Ge => ">=",
            Gt => ">",
        };
        write!(f, "{}", op)
    }
}

#[derive(Debug, Clone, PartialEq, Eq, Hash)]
pub enum Instruction {
    Define {
        ty: Type,
        var: SymbolId,
    },
    Assign {
        dst: SymbolId,
        src: Value,
    },
    Binary {
        dst: SymbolId,
        lhs: Value,
        op: BinaryOp,
        rhs: Value,
    },
    Extract {
        dst: SymbolId,
        src: Value,
        idxs: Vec<Value>,
    },
    Insert {
        dst: Value,
        idxs: Vec<Value>,
        src: Value,
    },
    ArrayLength {
        dst: SymbolId,
        src: Value,
        dim: Value,
    },
    TupleLength {
        dst: SymbolId,
        src: Value,
    },
    Call {
        callee: Callee,
        args: Vec<Value>,
    },
    CallResult {
        dst: SymbolId,
        callee: Callee,
        args: Vec<Value>,
    },
    NewArray {
        dst: SymbolId,
        dims: Vec<Value>,
    },
    NewTuple {
        dst: SymbolId,
        len: Value,
    },
    Branch(SymbolId),
    BranchCondition {
        cond: Value,
        true_label: SymbolId,
        false_label: SymbolId,
    },
    Return,
    ReturnValue(Value),
    PhiNode {
        dst: SymbolId,
        vals: Vec<PhiValue>,
    },
    Load {
        dst: SymbolId,
        src: Value,
    },
    Store {
        dst: Value,
        src: Value,
    },
}

impl Instruction {
    pub fn defs(&self) -> Option<&SymbolId> {
        use Instruction::*;

        match self {
            Define { var, .. } => Some(var),

            Assign { dst, .. }
            | Binary { dst, .. }
            | Extract { dst, .. }
            | ArrayLength { dst, .. }
            | TupleLength { dst, .. }
            | CallResult { dst, .. }
            | NewArray { dst, .. }
            | NewTuple { dst, .. }
            | PhiNode { dst, .. }
            | Load { dst, .. } => Some(dst),

            Insert { .. }
            | Call { .. }
            | Branch(_)
            | BranchCondition { .. }
            | Return
            | ReturnValue(_)
            | Store { .. } => None,
        }
    }

    pub fn uses(&self) -> Box<dyn Iterator<Item = &Value> + '_> {
        use Instruction::*;

        match self {
            Define { .. } | Branch(_) | Return => Box::new(iter::empty()),

            Assign { src, .. } | TupleLength { src, .. } | Load { src, .. } => {
                Box::new(iter::once(src))
            }

            Binary { lhs, rhs, .. } => Box::new([lhs, rhs].into_iter()),

            Extract { src, idxs, .. } => Box::new(iter::once(src).chain(idxs)),

            Insert { dst, idxs, src } => {
                Box::new(iter::once(dst).chain(idxs.iter()).chain(iter::once(src)))
            }

            ArrayLength { src, dim, .. } => Box::new([src, dim].into_iter()),

            Call { callee, args } | CallResult { callee, args, .. } => {
                Box::new(args.iter().chain(match callee {
                    Callee::Value(val) => Some(val),
                    _ => None,
                }))
            }

            NewArray { dims, .. } => Box::new(dims.iter()),

            NewTuple { len, .. } => Box::new(iter::once(len)),

            BranchCondition { cond, .. } => Box::new(iter::once(cond)),

            ReturnValue(val) => Box::new(iter::once(val)),

            PhiNode { vals, .. } => Box::new(vals.iter().map(|val| &val.val)),

            Store { dst, src } => Box::new([dst, src].into_iter()),
        }
    }

    pub fn defs_mut(&mut self) -> Option<&mut SymbolId> {
        use Instruction::*;

        match self {
            Define { var, .. } => Some(var),

            Assign { dst, .. }
            | Binary { dst, .. }
            | Extract { dst, .. }
            | ArrayLength { dst, .. }
            | TupleLength { dst, .. }
            | CallResult { dst, .. }
            | NewArray { dst, .. }
            | NewTuple { dst, .. }
            | PhiNode { dst, .. }
            | Load { dst, .. } => Some(dst),

            Insert { .. }
            | Call { .. }
            | Branch(_)
            | BranchCondition { .. }
            | Return
            | ReturnValue(_)
            | Store { .. } => None,
        }
    }

    pub fn uses_mut(&mut self) -> Box<dyn Iterator<Item = &mut Value> + '_> {
        use Instruction::*;

        match self {
            Define { .. } | Branch(_) | Return => Box::new(iter::empty()),

            Assign { src, .. } | TupleLength { src, .. } | Load { src, .. } => {
                Box::new(iter::once(src))
            }

            Binary { lhs, rhs, .. } => Box::new([lhs, rhs].into_iter()),

            Extract { src, idxs, .. } => Box::new(iter::once(src).chain(idxs)),

            Insert { dst, idxs, src } => Box::new(
                iter::once(dst)
                    .chain(idxs.iter_mut())
                    .chain(iter::once(src)),
            ),

            ArrayLength { src, dim, .. } => Box::new([src, dim].into_iter()),

            Call { callee, args } | CallResult { callee, args, .. } => {
                Box::new(args.iter_mut().chain(match callee {
                    Callee::Value(val) => Some(val),
                    _ => None,
                }))
            }

            NewArray { dims, .. } => Box::new(dims.iter_mut()),

            NewTuple { len, .. } => Box::new(iter::once(len)),

            BranchCondition { cond, .. } => Box::new(iter::once(cond)),

            ReturnValue(val) => Box::new(iter::once(val)),

            PhiNode { vals, .. } => Box::new(vals.iter_mut().map(|val| &mut val.val)),

            Store { dst, src } => Box::new([dst, src].into_iter()),
        }
    }
}

impl DisplayResolved for Instruction {
    fn fmt_with(&self, f: &mut fmt::Formatter, interner: &Interner<String>) -> fmt::Result {
        use Instruction::*;

        match self {
            Define { ty, var } => write!(f, "{} %{}", ty, var.resolved(interner)),
            Assign { dst, src } => {
                write!(
                    f,
                    "%{} <- {}",
                    dst.resolved(interner),
                    src.resolved(interner)
                )
            }
            Binary { dst, lhs, op, rhs } => write!(
                f,
                "%{} <- {} {} {}",
                dst.resolved(interner),
                lhs.resolved(interner),
                op,
                rhs.resolved(interner)
            ),
            Extract { dst, src, idxs } => write!(
                f,
                "%{} <- {}{}",
                dst.resolved(interner),
                src.resolved(interner),
                idxs.iter()
                    .map(|idx| format!("[{}]", idx.resolved(interner)))
                    .collect::<Vec<String>>()
                    .join("")
            ),
            Insert { dst, idxs, src } => write!(
                f,
                "{}{} <- {}",
                dst.resolved(interner),
                idxs.iter()
                    .map(|idx| format!("[{}]", idx.resolved(interner)))
                    .collect::<Vec<String>>()
                    .join(""),
                src.resolved(interner),
            ),
            ArrayLength { dst, src, dim } => {
                write!(
                    f,
                    "%{} <- length {} {}",
                    dst.resolved(interner),
                    src.resolved(interner),
                    dim.resolved(interner)
                )
            }
            TupleLength { dst, src } => write!(
                f,
                "%{} <- length {}",
                dst.resolved(interner),
                src.resolved(interner)
            ),
            Call { callee, args } => write!(
                f,
                "call {}({})",
                callee.resolved(interner),
                args.iter()
                    .map(|arg| arg.resolved(interner).to_string())
                    .collect::<Vec<String>>()
                    .join(", ")
            ),
            CallResult { dst, callee, args } => write!(
                f,
                "%{} <- call {}({})",
                dst.resolved(interner),
                callee.resolved(interner),
                args.iter()
                    .map(|arg| arg.resolved(interner).to_string())
                    .collect::<Vec<String>>()
                    .join(", ")
            ),
            NewArray { dst, dims } => write!(
                f,
                "%{} <- new Array({})",
                dst.resolved(interner),
                dims.iter()
                    .map(|dim| dim.resolved(interner).to_string())
                    .collect::<Vec<String>>()
                    .join(", ")
            ),
            NewTuple { dst, len } => write!(
                f,
                "%{} <- new Tuple({})",
                dst.resolved(interner),
                len.resolved(interner)
            ),
            Branch(label) => write!(f, "br :{}", label.resolved(interner)),
            BranchCondition {
                cond,
                true_label,
                false_label,
            } => write!(
                f,
                "br {} :{} :{}",
                cond.resolved(interner),
                true_label.resolved(interner),
                false_label.resolved(interner)
            ),
            Return => write!(f, "return"),
            ReturnValue(val) => write!(f, "return {}", val.resolved(interner)),
            PhiNode { dst, vals } => write!(
                f,
                "%{} <- phi {}",
                dst.resolved(interner),
                vals.iter()
                    .map(|phi_val| phi_val.resolved(interner).to_string())
                    .collect::<Vec<String>>()
                    .join(", ")
            ),
            Load { dst, src } => write!(
                f,
                "%{} <- load {}",
                dst.resolved(interner),
                src.resolved(interner)
            ),
            Store { dst, src } => write!(
                f,
                "store {} <- {}",
                dst.resolved(interner),
                src.resolved(interner)
            ),
        }
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub struct InstId(pub usize, pub usize);

#[derive(Debug, Clone, PartialEq, Eq, Hash)]
pub struct PhiValue {
    pub val: Value,
    pub label: SymbolId,
}

impl DisplayResolved for PhiValue {
    fn fmt_with(&self, f: &mut fmt::Formatter, interner: &Interner<String>) -> fmt::Result {
        write!(
            f,
            "[{}, :{}]",
            self.val.resolved(interner),
            self.label.resolved(interner)
        )
    }
}

#[derive(Debug, Clone)]
pub struct BasicBlock {
    pub label: SymbolId,
    pub instructions: Vec<Instruction>,
    pub terminator: Instruction,
}

impl BasicBlock {
    pub fn instructions_and_terminator(&self) -> impl Iterator<Item = &Instruction> {
        self.instructions.iter().chain(iter::once(&self.terminator))
    }
}

impl DisplayResolved for BasicBlock {
    fn fmt_with(&self, f: &mut fmt::Formatter, interner: &Interner<String>) -> fmt::Result {
        writeln!(f, "\t:{}", self.label.resolved(interner))?;
        for inst in &self.instructions {
            writeln!(f, "\t{}", inst.resolved(interner))?;
        }
        writeln!(f, "\t{}", self.terminator.resolved(interner))
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub struct BlockId(pub usize);

#[derive(Debug, Clone)]
pub struct Function {
    pub ty: Type,
    pub name: SymbolId,
    pub params: Vec<Parameter>,
    pub basic_blocks: Vec<BasicBlock>,
    pub cfg: ControlFlowGraph,
    pub symtab: SymbolTable,
}

impl Function {
    pub fn new(
        ty: Type,
        name: SymbolId,
        params: Vec<Parameter>,
        basic_blocks: Vec<BasicBlock>,
    ) -> Self {
        let cfg = ControlFlowGraph::new(&basic_blocks);
        let symtab = SymbolTable::new(&params, &basic_blocks);
        Self {
            ty,
            name,
            params,
            basic_blocks,
            cfg,
            symtab,
        }
    }

    pub fn instruction(&self, inst_id: InstId) -> Option<&Instruction> {
        self.basic_blocks.get(inst_id.0).and_then(|block| {
            let i = inst_id.1;
            let num_insts = block.instructions.len();

            if i < num_insts {
                Some(&block.instructions[i])
            } else if i == num_insts {
                Some(&block.terminator)
            } else {
                None
            }
        })
    }

    pub fn instruction_mut(&mut self, inst_id: InstId) -> Option<&mut Instruction> {
        self.basic_blocks.get_mut(inst_id.0).and_then(|block| {
            let i = inst_id.1;
            let num_insts = block.instructions.len();

            if i < num_insts {
                Some(&mut block.instructions[i])
            } else if i == num_insts {
                Some(&mut block.terminator)
            } else {
                None
            }
        })
    }
}

impl DisplayResolved for Function {
    fn fmt_with(&self, f: &mut fmt::Formatter, interner: &Interner<String>) -> fmt::Result {
        writeln!(
            f,
            "define {} @{}({}) {{",
            &self.ty,
            self.name.resolved(interner),
            self.params
                .iter()
                .map(|param| param.resolved(interner).to_string())
                .collect::<Vec<String>>()
                .join(", ")
        )?;

        for block in &self.basic_blocks {
            write!(f, "{}", block.resolved(interner))?;
        }

        writeln!(f, "}}")
    }
}

#[derive(Debug, Clone)]
pub struct Parameter {
    pub ty: Type,
    pub var: SymbolId,
}

impl DisplayResolved for Parameter {
    fn fmt_with(&self, f: &mut fmt::Formatter, interner: &Interner<String>) -> fmt::Result {
        write!(f, "{} %{}", &self.ty, self.var.resolved(interner))
    }
}

#[derive(Debug, Clone)]
pub struct ControlFlowGraph {
    pub predecessors: Vec<Vec<BlockId>>,
    pub successors: Vec<Vec<BlockId>>,
}

impl ControlFlowGraph {
    pub fn new(basic_blocks: &[BasicBlock]) -> Self {
        let id_map: HashMap<SymbolId, BlockId> = basic_blocks
            .iter()
            .enumerate()
            .map(|(i, block)| (block.label, BlockId(i)))
            .collect();

        let num_blocks = basic_blocks.len();
        let mut predecessors = vec![vec![]; num_blocks];
        let mut successors = vec![vec![]; num_blocks];

        for (i, block) in basic_blocks.iter().enumerate() {
            match &block.terminator {
                Instruction::Branch(label) => {
                    let succ = id_map[label];
                    successors[i].push(succ);
                    predecessors[succ.0].push(BlockId(i));
                }
                Instruction::BranchCondition {
                    true_label,
                    false_label,
                    ..
                } => {
                    let true_succ = id_map[true_label];
                    let false_succ = id_map[false_label];
                    successors[i].push(true_succ);
                    predecessors[true_succ.0].push(BlockId(i));
                    if true_succ != false_succ {
                        successors[i].push(false_succ);
                        predecessors[false_succ.0].push(BlockId(i));
                    }
                }
                _ => (),
            };
        }

        Self {
            predecessors,
            successors,
        }
    }
}

#[derive(Debug, Clone)]
pub struct SymbolTable {
    pub type_map: HashMap<SymbolId, Type>,
}

impl SymbolTable {
    pub fn new(params: &[Parameter], basic_blocks: &[BasicBlock]) -> Self {
        let type_map = params
            .iter()
            .map(|param| (param.var, param.ty))
            .chain(
                basic_blocks
                    .iter()
                    .flat_map(|block| &block.instructions)
                    .filter_map(|inst| match inst {
                        Instruction::Define { ty, var } => Some((*var, *ty)),
                        _ => None,
                    }),
            )
            .collect();
        Self { type_map }
    }
}

#[derive(Debug)]
pub struct Program {
    pub functions: Vec<Function>,
    pub interner: Interner<String>,
}

impl fmt::Display for Program {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        for func in &self.functions {
            writeln!(f, "{}", func.resolved(&self.interner))?;
        }
        Ok(())
    }
}
