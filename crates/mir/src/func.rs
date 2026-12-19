use la_arena::Arena;

use crate::block::Block;
use crate::instr::{Inst, Terminator};
use crate::types::{IntTy, Type};
use crate::value::{BlockId, Value};

/// An MIR function — a control-flow graph made of basic blocks.
#[derive(Debug, Clone)]
pub struct Function {
    pub name: String,
    pub package: Option<usize>,
    pub generic_instance: bool,
    pub params: Vec<Param>,
    pub ret_type: Type,
    pub blocks: Arena<Block>,
    pub entry: BlockId,
    pub is_c_export: bool,
    pub uses_c_string_abi: bool,

    /// Global counter for the next unreserved Value number.
    pub next_value: u32,
    /// Statement boundaries and live storage used by incremental REPL execution.
    pub repl_checkpoints: Vec<ReplCheckpoint>,
}

#[derive(Debug, Clone)]
pub struct ReplCheckpoint {
    pub block: BlockId,
    pub values: Vec<(ReplSlot, Value)>,
}

/// Register numbers change after a new compilation. Local pattern IDs and
/// the order of the main scope's drop slots are stable for an unchanged prefix.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum ReplSlot {
    Binding(hir::body::PatternBindingId),
    DropPlace(usize),
    DropFlag(usize),
}

#[derive(Debug, Clone)]
pub struct Param {
    pub name: String,
    pub ty: Type,
    pub value: Value,
}

impl Function {
    #[must_use]
    pub fn new(name: String, ret_type: Type) -> Self {
        let mut blocks = Arena::new();
        let entry_block = Block::new(0);
        let entry = blocks.alloc(entry_block);

        Self {
            name,
            package: None,
            generic_instance: false,
            params: Vec::new(),
            ret_type,
            blocks,
            entry,
            is_c_export: false,
            uses_c_string_abi: false,
            next_value: 0,
            repl_checkpoints: Vec::new(),
        }
    }

    /// Checks the process entry ABI shared by native and interpreted runs.
    pub fn validate_entry(&self) -> Result<(), &'static str> {
        if !self.params.is_empty() {
            return Err("the main function cannot take parameters");
        }
        if !matches!(
            self.ret_type,
            Type::Unit | Type::Never | Type::Int(IntTy::I32)
        ) {
            return Err("the main function must return i32, () or !");
        }
        Ok(())
    }

    /// Add a parameter and return its Value.
    pub fn add_param(&mut self, name: String, ty: Type) -> Value {
        let v = self.alloc_value();
        self.params.push(Param { name, ty, value: v });
        v
    }

    /// Reserve the next Value number.
    pub const fn alloc_value(&mut self) -> Value {
        let v = Value(self.next_value);
        self.next_value += 1;
        v
    }

    /// Create a new empty basic block.
    pub fn new_block(&mut self) -> BlockId {
        let start = self.next_value;
        let block = Block::new(start);
        self.blocks.alloc(block)
    }

    /// Create a new basic block with a label.
    pub fn new_block_labeled(&mut self, label: impl Into<String>) -> BlockId {
        let start = self.next_value;
        let block = Block::new(start).with_label(label);
        self.blocks.alloc(block)
    }

    /// Append an instruction to a block and return its Value.
    pub fn push_inst(&mut self, block: BlockId, inst: Inst) -> Value {
        let b = &mut self.blocks[block];
        if b.insts.is_empty() && b.start_value < self.next_value {
            b.start_value = self.next_value;
        }
        let v = Value(b.next_value());
        b.insts.push(inst);
        if v.0 >= self.next_value {
            self.next_value = v.0 + 1;
        }
        v
    }

    /// Set the terminator of a block.
    pub fn set_terminator(&mut self, block: BlockId, term: Terminator) {
        self.blocks[block].terminator = term;
    }
}
