// Credit is due to the authors of Cranelift and regalloc2: the code here is mine, but I took very
// heavy inspiration from their API.

use std::cmp::{min, max};
use std::collections::{HashMap, HashSet};
use std::ops::RangeInclusive;

use string_interner::DefaultSymbol as Sym;

use crate::index_counter::IndexCounter;
use crate::index_vec::IndexVec;
use crate::linked_list::{LinkedList, LinkedListHead, LinkedListStorage};

define_index_type!(pub struct FuncId = u32;);
define_index_type!(pub struct BlockId = u32;);
define_index_type!(pub struct InstrId = u32;);
define_index_type!(pub struct StackSlotId = u32;);
define_index_type!(pub struct OperandId = u32;);

define_index_type!(pub struct AccessPositionId = u32;);

pub struct Function<InstrKind: LirInstr> {
    pub name: Option<Sym>,
    pub blocks: LinkedList<BlockId, Block>,
    pub instrs: IndexVec<InstrId, InstrKind>,
    pub instr_nodes: LinkedListStorage<InstrId, InstrNode>,
    pub entry_block: Option<BlockId>,
    pub stack_slots: IndexVec<StackSlotId, StackSlot>,
    pub vreg_counter: usize,
    pub is_leaf_function: bool,
}

pub struct StackSlot {
    pub size: usize,
    pub align: usize,
}

pub struct InstrNode {
    pub block: Option<BlockId>,
}

impl<InstrKind: LirInstr> Default for Function<InstrKind> {
    fn default() -> Self {
        Self::new()
    }
}

impl<InstrKind: LirInstr> Function<InstrKind> {
    pub fn new() -> Self {
        Self {
            name: None,
            blocks: LinkedList::new(),
            instrs: IndexVec::new(),
            instr_nodes: LinkedListStorage::new(),
            entry_block: None,
            stack_slots: IndexVec::new(),
            vreg_counter: 0,
            is_leaf_function: false,
        }
    }

    pub fn create_block(&mut self) -> BlockId {
        self.blocks.push_back(Block::default())
    }

    pub fn entry_block(&self) -> Option<BlockId> {
        self.entry_block
    }

    pub fn set_entry_block(&mut self, block: BlockId) {
        self.entry_block = Some(block);
    }

    pub fn push_instr(&mut self, block: BlockId, instr: InstrKind) -> InstrId {
        let id = self.instr_nodes.push_back(
            &mut self.blocks[block].instrs,
            InstrNode {
                block: Some(block),
            }
        );
        self.instrs.push_at(id, instr);

        id
    }

    pub fn insert_instr_before(&mut self, block: BlockId, next: InstrId, instr: InstrKind) -> InstrId {
        let id = self.instr_nodes.insert_before(
            &mut self.blocks[block].instrs,
            next,
            InstrNode {
                block: Some(block),
            }
        );
        self.instrs.push_at(id, instr);

        id
    }

    pub fn insert_instr_after(&mut self, block: BlockId, prev: InstrId, instr: InstrKind) -> InstrId {
        let id = self.instr_nodes.insert_after(
            &mut self.blocks[block].instrs,
            prev,
            InstrNode {
                block: Some(block),
            }
        );
        self.instrs.push_at(id, instr);

        id
    }

    pub fn push_stack_slot(&mut self, size: usize, align: usize) -> StackSlotId {
        self.stack_slots.push(
            StackSlot {
                size,
                align,
            }
        )
    }

    pub fn make_def_operand(&mut self, class: RegisterClass) -> DefOperand {
        let num = self.vreg_counter;
        self.vreg_counter += 1;
        let vreg = VirtualRegister { num, class };
        let reg = Register::Virtual(vreg);
        DefOperand { reg }
    }

    pub fn prev_block(&self, block_id: BlockId) -> Option<BlockId> {
        self.blocks[block_id].prev()
    }

    #[allow(unused)]
    pub fn next_block(&self, block_id: BlockId) -> Option<BlockId> {
        self.blocks[block_id].next()
    }

    pub fn prev_instr(&self, instr_id: InstrId) -> Option<InstrId> {
        self.instr_nodes[instr_id].prev()
    }

    #[allow(unused)]
    pub fn next_instr(&self, instr_id: InstrId) -> Option<InstrId> {
        self.instr_nodes[instr_id].next()
    }

    pub fn remove_block(&mut self, block_id: BlockId) {
        assert_ne!(Some(block_id), self.entry_block, "cannot remove entry block");
        self.blocks.remove(block_id);
        debug_assert!(!self.blocks.is_empty(), "cannot remove only block in function");
    }

    pub fn remove_instr(&mut self, instr_id: InstrId) {
        let instr = &mut self.instr_nodes[instr_id];
        let block_id = instr.block.expect("instruction not part of a block");
        instr.block = None;
        let block = &mut self.blocks[block_id];
        self.instr_nodes.remove(&mut block.instrs, instr_id);
    }

    pub fn liveness(&mut self) -> LivenessIntervals {
        assert_eq!(self.blocks.first(), self.blocks.last());
        assert_eq!(self.blocks.first(), self.entry_block());
        let Some(entry_block) = self.entry_block else {
            return Default::default();
        };

        let mut ranges = LivenessIntervals::default();

        let mut counter = IndexCounter::<AccessPositionId>::new();
        let block = entry_block;
        let mut next_instr = self.blocks[block].instrs.first();
        while let Some(instr_id) = next_instr {
            let early = counter.next_idx();
            let late = counter.next_idx();
            let positions = AccessPositions { early, late };
            ranges.access_positions.insert(instr_id, positions);

            next_instr = self.next_instr(instr_id);
        }

        #[derive(Default)]
        struct AccessCollector {
            uses: Vec<VirtualRegister>,
            defs: Vec<VirtualRegister>,
            counter: IndexCounter<OperandId>,
        }

        impl AccessCollector {
            fn clear(&mut self) {
                self.uses.clear();
                self.defs.clear();
            }
        }

        impl OperandRegistrar for AccessCollector {
            fn add_operand(&mut self, operand: &mut Register, kind: OperandKind, _constraint: OperandConstraint, _pos: OperandPos) -> OperandId {
                let operand_id = self.counter.next_idx();
                match *operand {
                    Register::Virtual(reg) => match kind {
                        OperandKind::Def => self.defs.push(reg),
                        OperandKind::Use => self.uses.push(reg),
                    },
                    Register::Physical(_) => panic!("should not have physical registers at this stage"),
                }
                operand_id
            }
        }

        let block = entry_block;
        let mut collector = AccessCollector::default();
        let mut live = HashSet::new();
        let mut next_instr = self.blocks[block].instrs.last();
        let first_instr_in_block = self.blocks[block].instrs.first().unwrap();
        let first_pos_in_block = ranges.access_positions[&first_instr_in_block];
        while let Some(instr_id) = next_instr {
            collector.clear();
            self.instrs[instr_id].register_operands(&mut collector);

            let pos = ranges.access_positions[&instr_id];

            for &write in &collector.defs {
                ranges.set_start(write, pos.late);
                live.remove(&write);
            }

            for &read in &collector.uses {
                ranges.add_range(read, first_pos_in_block.early..=pos.early);
                live.insert(read);
            }

            next_instr = self.prev_instr(instr_id);
        }

        assert!(live.is_empty(), "internal compiler error: virtual register used before it was defined");

        ranges
    }
}

#[derive(Debug, Default)]
pub struct LivenessIntervals {
    pub int: Vec<Vec<RangeInclusive<AccessPositionId>>>,
    pub float: Vec<Vec<RangeInclusive<AccessPositionId>>>,
    pub access_positions: HashMap<InstrId, AccessPositions>,
}

impl LivenessIntervals {
    fn get_ranges(&mut self, reg: VirtualRegister) -> &mut Vec<RangeInclusive<AccessPositionId>> {
        let ranges = match reg.class {
            RegisterClass::Int => &mut self.int,
            RegisterClass::Float => &mut self.float,
        };

        if ranges.len() <= reg.num {
            ranges.resize_with(reg.num + 1, Default::default);
        }

        &mut ranges[reg.num]
    }
    fn add_range(&mut self, reg: VirtualRegister, range: RangeInclusive<AccessPositionId>) {
        let ranges = self.get_ranges(reg);
        if let Some(last) = ranges.last_mut() {
            if *range.start() <= *last.end() + 1 && *last.start() <= *range.end() + 1 {
                *last = min(*range.start(), *last.start())..=max(*range.end(), *last.end());
            } else {
                debug_assert!(range.start() < last.start());
                ranges.push(range);
            }
        } else {
            ranges.push(range);
        }
    }

    fn set_start(&mut self, reg: VirtualRegister, start: AccessPositionId) {
        let ranges = self.get_ranges(reg);
        if let Some(last) = ranges.last_mut() {
            assert!(last.contains(&start));
            *last = start..=(*last.end());
        } else {
            ranges.push(start..=start);
        }
    }
}

#[derive(Copy, Clone, PartialEq, Eq, Hash, Debug)]
pub enum RegisterClass {
    Int,
    Float,
}

#[derive(Copy, Clone, Hash, PartialEq, Eq, Debug)]
pub struct VirtualRegister {
    pub num: usize,
    pub class: RegisterClass,
}

#[derive(Copy, Clone, PartialEq, Eq, Hash, Debug)]
pub struct PhysicalRegister {
    pub num: usize,
    pub class: RegisterClass,
}

#[derive(Copy, Clone, PartialEq, Eq, Debug)]
pub enum Register {
    Virtual(VirtualRegister),
    Physical(PhysicalRegister),
}

impl Register {
    pub fn as_virtual(&self) -> Option<VirtualRegister> {
        match *self {
            Register::Virtual(reg) => Some(reg),
            Register::Physical(_) => None,
        }
    }

    pub fn as_physical(&self) -> Option<PhysicalRegister> {
        match *self {
            Register::Physical(reg) => Some(reg),
            Register::Virtual(_) => None,
        }
    }
}

impl From<VirtualRegister> for Register {
    fn from(value: VirtualRegister) -> Self {
        Register::Virtual(value)
    }
}

impl From<PhysicalRegister> for Register {
    fn from(value: PhysicalRegister) -> Self {
        Register::Physical(value)
    }
}

#[derive(Copy, Clone, PartialEq, Eq, Debug)]
pub struct UseOperand {
    pub reg: Register
}

impl UseOperand {
    pub fn new(reg: impl Into<Register>) -> Self {
        Self {
            reg: reg.into(),
        }
    }

    pub fn reg(&self) -> Register { self.reg }
}

#[derive(Clone, PartialEq, Eq, Debug)]
pub struct DefOperand {
    reg: Register,
}

impl DefOperand {
    pub fn from_physical(reg: PhysicalRegister) -> Self {
        Self {
            reg: Register::Physical(reg),
        }
    }

    pub fn make_use(&self) -> UseOperand {
        UseOperand { reg: self.reg }
    }

    pub fn reg(&self) -> Register { self.reg }
}

#[derive(Default)]
pub struct Block {
    pub instrs: LinkedListHead<InstrId>,
}

#[derive(Debug, Clone, Copy)]
pub enum OperandKind {
    Use,
    Def,
}

#[derive(Debug, Clone, Copy)]
pub enum OperandConstraint {
    Reg,
    FixedReg(PhysicalRegister),
    Reuse(OperandId),
    StackAllowed,
}

#[derive(Debug, Clone, Copy)]
pub enum OperandPos {
    Early,
    Late,
}

pub trait OperandRegistrar {
    fn add_operand(&mut self, operand: &mut Register, kind: OperandKind, constraint: OperandConstraint, pos: OperandPos) -> OperandId;
    fn add_clobbers(&mut self, _clobbers: &HashSet<PhysicalRegister>) {}

    fn add_use(&mut self, operand: &mut UseOperand) -> OperandId {
        self.add_operand(&mut operand.reg, OperandKind::Use, OperandConstraint::Reg, OperandPos::Early)
    }
    fn add_def(&mut self, operand: &mut DefOperand) {
        self.add_operand(&mut operand.reg, OperandKind::Def, OperandConstraint::Reg, OperandPos::Late);
    }
    fn add_early_def(&mut self, operand: &mut DefOperand) {
        self.add_operand(&mut operand.reg, OperandKind::Def, OperandConstraint::Reg, OperandPos::Early);
    }

    fn add_fixed_use(&mut self, operand: &mut UseOperand, reg: PhysicalRegister) -> OperandId {
        self.add_operand(&mut operand.reg, OperandKind::Use, OperandConstraint::FixedReg(reg), OperandPos::Early)
    }
    fn add_fixed_def(&mut self, operand: &mut DefOperand, reg: PhysicalRegister) {
        self.add_operand(&mut operand.reg, OperandKind::Def, OperandConstraint::FixedReg(reg), OperandPos::Late);
    }

    fn add_def_with_reuse(&mut self, operand: &mut DefOperand, reused_operand: OperandId) {
        self.add_operand(&mut operand.reg, OperandKind::Def, OperandConstraint::Reuse(reused_operand), OperandPos::Late);
    }

    fn add_def_with_stack_allowed(&mut self, operand: &mut DefOperand) {
        self.add_operand(&mut operand.reg, OperandKind::Def, OperandConstraint::StackAllowed, OperandPos::Late);
    }
}

pub trait LirInstr {
    fn register_operands(&mut self, registrar: &mut impl OperandRegistrar);

    fn visit_operands(&mut self, visitor: impl FnMut(&mut Register, OperandKind, OperandConstraint, OperandPos)) {
        struct OperandVisitor<V: FnMut(&mut Register, OperandKind, OperandConstraint, OperandPos)> {
            visitor: V,
            counter: IndexCounter<OperandId>,
        }

        impl<V: FnMut(&mut Register, OperandKind, OperandConstraint, OperandPos)> OperandRegistrar for OperandVisitor<V> {
            fn add_operand(&mut self, operand: &mut Register, kind: OperandKind, constraint: OperandConstraint, pos: OperandPos) -> OperandId {
                let id = self.counter.next_idx();
                (self.visitor)(operand, kind, constraint, pos);
                id
            }
        }

        self.register_operands(&mut OperandVisitor { visitor, counter: Default::default() });
    }

    fn replace_single_def(&mut self, new_def: DefOperand) -> DefOperand {
        let mut def = None;
        self.visit_operands(|register, kind, _, _| {
            if matches!(kind, OperandKind::Def) {
                assert!(def.is_none(), "found multiple defs, cannot replace all of them");
                def = Some(DefOperand { reg: *register });
                *register = new_def.reg();
            }
        });

        def.expect("no def operand found")
    }
}

#[derive(Copy, Clone, Debug)]
pub struct AccessPositions {
    pub early: AccessPositionId,
    pub late: AccessPositionId,
}
