use std::assert_matches;
use std::collections::{HashMap, HashSet};

use dusk_proc_macros::display_adapter;

use crate::driver::Driver;
use crate::index_counter::IndexCounter;
use crate::index_vec::IndexVec;
use crate::lir::cursor::{Cursor, CursorMut};
use crate::lir::func::{BlockId, DefOperand, Function, InstrId, LirInstr, OperandConstraint, OperandId, OperandKind, OperandPos, OperandRegistrar, PhysicalRegister, Register, RegisterClass, StackSlotId, UseOperand, VirtualRegister};
use crate::{mir, ty};
use crate::mir::cursor::Cursor as _;
use crate::ty::{FunctionType, Type};

pub enum Arm64Reg {}

#[allow(unused)]
impl Arm64Reg {
    pub const R0:  PhysicalRegister = PhysicalRegister { num: 0, class: RegisterClass::Int };
    pub const R1:  PhysicalRegister = PhysicalRegister { num: 1, class: RegisterClass::Int };
    pub const R2:  PhysicalRegister = PhysicalRegister { num: 2, class: RegisterClass::Int };
    pub const R3:  PhysicalRegister = PhysicalRegister { num: 3, class: RegisterClass::Int };
    pub const R4:  PhysicalRegister = PhysicalRegister { num: 4, class: RegisterClass::Int };
    pub const R5:  PhysicalRegister = PhysicalRegister { num: 5, class: RegisterClass::Int };
    pub const R6:  PhysicalRegister = PhysicalRegister { num: 6, class: RegisterClass::Int };
    pub const R7:  PhysicalRegister = PhysicalRegister { num: 7, class: RegisterClass::Int };
    pub const R8:  PhysicalRegister = PhysicalRegister { num: 8, class: RegisterClass::Int };
    pub const R9:  PhysicalRegister = PhysicalRegister { num: 9, class: RegisterClass::Int };
    pub const R10: PhysicalRegister = PhysicalRegister { num: 10, class: RegisterClass::Int };
    pub const R11: PhysicalRegister = PhysicalRegister { num: 11, class: RegisterClass::Int };
    pub const R12: PhysicalRegister = PhysicalRegister { num: 12, class: RegisterClass::Int };
    pub const R13: PhysicalRegister = PhysicalRegister { num: 13, class: RegisterClass::Int };
    pub const R14: PhysicalRegister = PhysicalRegister { num: 14, class: RegisterClass::Int };
    pub const R15: PhysicalRegister = PhysicalRegister { num: 15, class: RegisterClass::Int };
    pub const R16: PhysicalRegister = PhysicalRegister { num: 16, class: RegisterClass::Int };
    pub const R17: PhysicalRegister = PhysicalRegister { num: 17, class: RegisterClass::Int };
    pub const R18: PhysicalRegister = PhysicalRegister { num: 18, class: RegisterClass::Int };
    pub const R19: PhysicalRegister = PhysicalRegister { num: 19, class: RegisterClass::Int };
    pub const R20: PhysicalRegister = PhysicalRegister { num: 20, class: RegisterClass::Int };
    pub const R21: PhysicalRegister = PhysicalRegister { num: 21, class: RegisterClass::Int };
    pub const R22: PhysicalRegister = PhysicalRegister { num: 22, class: RegisterClass::Int };
    pub const R23: PhysicalRegister = PhysicalRegister { num: 23, class: RegisterClass::Int };
    pub const R24: PhysicalRegister = PhysicalRegister { num: 24, class: RegisterClass::Int };
    pub const R25: PhysicalRegister = PhysicalRegister { num: 25, class: RegisterClass::Int };
    pub const R26: PhysicalRegister = PhysicalRegister { num: 26, class: RegisterClass::Int };
    pub const R27: PhysicalRegister = PhysicalRegister { num: 27, class: RegisterClass::Int };
    pub const R28: PhysicalRegister = PhysicalRegister { num: 28, class: RegisterClass::Int };
    pub const R29: PhysicalRegister = PhysicalRegister { num: 29, class: RegisterClass::Int };
    pub const R30: PhysicalRegister = PhysicalRegister { num: 30, class: RegisterClass::Int };

    pub const SP:   PhysicalRegister = PhysicalRegister { num: 31, class: RegisterClass::Int };
    pub const ZERO: PhysicalRegister = PhysicalRegister { num: 32, class: RegisterClass::Int };
}

pub struct ArgOperand {
    pub src: PhysicalRegister,
    pub dest: DefOperand,
}

pub struct RetOperand {
    pub src: UseOperand,
    pub dest: PhysicalRegister,
}

pub enum Arm64Instr {
    PseudoArgs(Vec<ArgOperand>),
    PseudoRet(Vec<RetOperand>),

    PseudoMovImmediate64 {
        dest: DefOperand,
        immediate: u64
    },
    PseudoMovImmediate32 {
        dest: DefOperand,
        immediate: u32,
    },

    // ldr {dest}, [sp, {stack_slot + offset}]
    PseudoLoadStackSlot {
        width: IntWidth,
        dest: DefOperand,
        stack_slot: StackSlotId,
        offset: u16,
    },
    // str {src}, [sp, {stack_slot + offset}]
    PseudoStoreStackSlot {
        width: IntWidth,
        src: UseOperand,
        stack_slot: StackSlotId,
        offset: u16,
    },

    MovK {
        width: IntWidth,
        src: UseOperand,
        dest: DefOperand,
        immediate: u16,
        shift: u8,
    },
    MovZ {
        width: IntWidth,
        dest: DefOperand,
        immediate: u16,
        shift: u8,
    },
    MovN {
        width: IntWidth,
        dest: DefOperand,
        immediate: u16,
        shift: u8,
    },

    Mov {
        width: IntWidth,
        src: UseOperand,
        dest: DefOperand,
    },
}

impl LirInstr for Arm64Instr {
    fn register_operands(&mut self, registrar: &mut impl OperandRegistrar) {
        match self {
            Arm64Instr::PseudoArgs(assignments) => for assignment in assignments {
                registrar.add_fixed_def(&mut assignment.dest, assignment.src);
            },
            Arm64Instr::PseudoRet(assignments) => for assignment in assignments {
                registrar.add_fixed_use(&mut assignment.src, assignment.dest);
            },
            Arm64Instr::PseudoMovImmediate32 { dest, .. } | Arm64Instr::PseudoMovImmediate64 { dest, .. }
                | Arm64Instr::PseudoLoadStackSlot { dest, .. }
                | Arm64Instr::MovN { dest, .. } | Arm64Instr::MovZ { dest, .. } => registrar.add_def(dest),
            Arm64Instr::PseudoStoreStackSlot { src, .. } => {
                registrar.add_use(src);
            },
            Arm64Instr::MovK { src, dest, .. } => {
                let read = registrar.add_use(src);
                registrar.add_def_with_reuse(dest, read);
            },
            Arm64Instr::Mov { src, dest, .. } => {
                registrar.add_use(src);
                registrar.add_def(dest);
            },
        }
    }
}

#[derive(Copy, Clone, Debug)]
pub enum IntWidth {
    W32,
    W64,
}

#[derive(Copy, Clone)]
pub enum RegisterWidth {
    W32,
    W64,
}

impl From<IntWidth> for RegisterWidth {
    fn from(value: IntWidth) -> Self {
        match value {
            IntWidth::W32 => RegisterWidth::W32,
            IntWidth::W64 => RegisterWidth::W64,
        }
    }
}

#[derive(Copy, Clone)]
pub enum Const {
    Int32(u32),
    Int64(u64),
}

#[derive(Copy, Clone)]
enum Value {
    Nothing,
    VirtualRegister(VirtualRegister),
    Const(Const),
    StackAddress {
        slot: StackSlotId,
        offset: usize,
        size: usize,
    },
    StackValue {
        slot: StackSlotId,
        offset: usize,
        size: usize,
    },
}

enum ParamLowering {
    Register(PhysicalRegister),
    Stack {
        // positive offset from SP when the function begins. (e.g., offset=0 here means 16 past FP, if frame pointers are used)
        offset: usize,
    },
}

enum RetValueLowering {
    Register(PhysicalRegister),
    ByReference(PhysicalRegister),
}

struct FunctionSignatureLowering {
    params: Vec<ParamLowering>,
    ret_value: Vec<RetValueLowering>,
}

struct FunctionCallLowering {
    signature: FunctionSignatureLowering,
    c_variadic_args: Vec<ParamLowering>,
}

trait PlatformAbi {
    fn lower_call(&self, d: &Driver, signature: &FunctionType, c_variadic_arg_tys: &[Type]) -> FunctionCallLowering;

    fn lower_signature(&self, d: &Driver, signature: &FunctionType) -> FunctionSignatureLowering {
        self.lower_call(d, signature, &[]).signature
    }
}

struct MacOsAbi;

impl PlatformAbi for MacOsAbi {
    fn lower_call(&self, d: &Driver, signature: &FunctionType, c_variadic_arg_tys: &[Type]) -> FunctionCallLowering {
        let mut params = Vec::new();
        let mut ret_value = Vec::new();
        let mut c_variadic_args = Vec::new();
        let mut next_gpr = 0usize;
        let mut stack_offset = 0usize;
        for (i, param_ty) in signature.param_tys.iter().chain(c_variadic_arg_tys).enumerate() {
            let param = match param_ty {
                Type::Int { .. } | Type::Pointer(_) => {
                    if i < signature.param_tys.len() {
                        // TODO: pass additional non-variadic arguments on the stack
                        assert!(next_gpr < 8);
                        let reg = PhysicalRegister { num: next_gpr, class: RegisterClass::Int };
                        next_gpr += 1;
                        ParamLowering::Register(reg)
                    } else {
                        let lowering = ParamLowering::Stack { offset: stack_offset };
                        stack_offset += 8;
                        lowering
                    }
                },
                _ => todo!(),
            };

            if i < signature.param_tys.len() {
                params.push(param);
            } else {
                c_variadic_args.push(param);
            }
        }

        match *signature.return_ty {
            Type::Int { .. } | Type::Pointer(_) => {
                ret_value.push(RetValueLowering::Register(Arm64Reg::R8))
            },
            Type::Void => {},
            _ => todo!(),
        }

        FunctionCallLowering {
            signature: FunctionSignatureLowering {
                params,
                ret_value,
            },
            c_variadic_args,
        }
    }
}

pub struct Builder<'mir> {
    mir_func: &'mir mir::Function,
    func: Function<Arm64Instr>,
    block_map: HashMap<mir::BlockId, BlockId>,
    value_map: HashMap<mir::ValueId, Value>,
}

impl<'mir> Builder<'mir> {
    pub fn new(mir_func: &'mir mir::Function) -> Self {
        let mut func = Function::new();
        func.name = mir_func.name;
        Self {
            mir_func,
            func,
            block_map: Default::default(),
            value_map: Default::default(),
        }
    }
}

impl Driver {
    fn map_value(&self, b: &mut Builder<'_>, value: mir::ValueId) -> Value {
        if let Some(&value) = b.value_map.get(&value) {
            return value;
        }

        let new_value = match b.mir_func.values[value].kind {
            mir::ValueKind::Never | mir::ValueKind::Void => Value::Nothing,
            mir::ValueKind::InstrResult(instr) => {
                match b.mir_func.instrs[instr].kind {
                    mir::InstrKind::Alloca(ref ty) => {
                        let size = self.size_of(ty);
                        let align = self.align_of(ty);
                        let slot = b.func.push_stack_slot(size, align);
                        Value::StackAddress { slot, offset: 0, size }
                    },
                    mir::InstrKind::Const(ref konst) => {
                        let konst = match konst {
                            mir::Const::Int { lit, ty } => {
                                match *ty {
                                    Type::Int { is_signed, width } => {
                                        match width {
                                            ty::IntWidth::Pointer | ty::IntWidth::W64 => {
                                                let lit64: u64 = if is_signed {
                                                    let lit_signed_64: i64 = lit.try_into().unwrap();
                                                    lit_signed_64.cast_unsigned()
                                                } else {
                                                    lit.try_into().unwrap()
                                                };
                                                Const::Int64(lit64)
                                            },
                                            ty::IntWidth::W32 => {
                                                let lit32: u32 = if is_signed {
                                                    let lit_signed_32: i32 = lit.try_into().unwrap();
                                                    lit_signed_32.cast_unsigned()
                                                } else {
                                                    lit.try_into().unwrap()
                                                };
                                                Const::Int32(lit32)
                                            },
                                            ty::IntWidth::W16 => {
                                                let lit32: u32 = if is_signed {
                                                    let lit_signed_16: i16 = lit.try_into().unwrap();
                                                    let lit_signed_32: i32 = lit_signed_16.into();
                                                    lit_signed_32.cast_unsigned()
                                                } else {
                                                    lit.try_into().unwrap()
                                                };
                                                Const::Int32(lit32)
                                            },
                                            ty::IntWidth::W8 => {
                                                let lit32: u32 = if is_signed {
                                                    let lit_signed_8: i8 = lit.try_into().unwrap();
                                                    let lit_signed_32: i32 = lit_signed_8.into();
                                                    lit_signed_32.cast_unsigned()
                                                } else {
                                                    lit.try_into().unwrap()
                                                };
                                                Const::Int32(lit32)
                                            },
                                        }
                                    },
                                    _ => todo!(),
                                }
                            },
                            _ => todo!(),
                        };
                        Value::Const(konst)
                    },
                    _ => todo!(),
                }
            },
            _ => todo!(),
        };

        b.value_map.insert(value, new_value);
        new_value
    }

    fn load_scalar_value(&self, b: &mut Builder<'_>, block_id: BlockId, value: Value) -> Option<UseOperand> {
        match value {
            Value::Const(konst) => {
                let dest = b.func.make_def_operand(RegisterClass::Int);
                let result = dest.make_use();
                let instr = match konst {
                    Const::Int32(immediate) => Arm64Instr::PseudoMovImmediate32 {
                        dest,
                        immediate,
                    },
                    Const::Int64(immediate) => Arm64Instr::PseudoMovImmediate64 {
                        dest,
                        immediate,
                    },
                };
                b.func.push_instr(block_id, instr);
                Some(result)
            },
            Value::VirtualRegister(reg) => Some(UseOperand::new(reg)),
            Value::Nothing => None,
            _ => todo!(),
        }
    }

    fn load_abi_values(&self, b: &mut Builder<'_>, block_id: BlockId, value: Value) -> Vec<UseOperand> {
        self.load_scalar_value(b, block_id, value).into_iter().collect()
    }

    fn build_arm64_lir(&self, b: &mut Builder<'_>) {
        // Populate block_map
        let mut cursor = b.mir_func.make_cursor();
        while let Some(mir_block_id) = cursor.next_block() {
            let is_entry_block = mir_block_id == b.mir_func.entry_block;
            let block_id = b.func.create_block();
            b.block_map.insert(mir_block_id, block_id);
            if is_entry_block {
                b.func.set_entry_block(block_id);
            }
        }

        // Start iteration over
        cursor.position = mir::cursor::CursorPosition::None;
        while let Some(mir_block_id) = cursor.next_block() {
            let block_id = b.block_map[&mir_block_id];
            if mir_block_id == b.mir_func.entry_block {
                let block = &b.mir_func.blocks[mir_block_id];
                let args = Vec::new();
                for &_param in &block.params {
                    todo!("functions with parameters");
                }
                b.func.push_instr(block_id, Arm64Instr::PseudoArgs(args));
            }

            while let Some(mir_instr_id) = cursor.next_instr() {
                let instr = &b.mir_func.instrs[mir_instr_id];
                match instr.kind {
                    mir::InstrKind::Const(_) | mir::InstrKind::Alloca(_) => {
                        self.map_value(b, instr.value);
                    },
                    ref instr => todo!("{:?}", instr)
                }
            }

            if let Some(terminator) = cursor.terminator() {
                match *terminator {
                    mir::TerminatorKind::Ret(ret_value) => {
                        let ret_value = self.map_value(b, ret_value);
                        let operands = self.load_abi_values(b, block_id, ret_value);
                        assert!(operands.len() <= 1, "more than 1 ABI value not implemented");
                        let mut ret_operands = Vec::new();
                        for &operand in &operands {
                            let copy = b.func.make_def_operand(RegisterClass::Int);
                            let copy_result = copy.make_use();
                            b.func.push_instr(block_id, Arm64Instr::Mov { width: IntWidth::W64, src: operand, dest: copy });
                            ret_operands.push(RetOperand { src: copy_result, dest: Arm64Reg::R0 });
                        };

                        b.func.push_instr(block_id, Arm64Instr::PseudoRet(ret_operands));
                    },
                    ref terminator => todo!("{:?}", terminator)
                }
            }
        }

        // Replace pseudo-instructions with real instructions
        let mut cursor = b.func.make_cursor_mut();
        while let Some(_block) = cursor.next_block() {
            while let Some(instr) = cursor.next_instr() {
                match cursor.func.instrs[instr] {
                    Arm64Instr::PseudoMovImmediate32 { ref dest, immediate } => {
                        let dest = dest.clone();
                        pseudo_mov(&mut cursor, IntWidth::W32, dest, immediate.into());
                    },
                    Arm64Instr::PseudoMovImmediate64 { ref dest, immediate } => {
                        let dest = dest.clone();
                        pseudo_mov(&mut cursor, IntWidth::W64, dest, immediate);
                    },
                    _ => {},
                }
            }
        }

        // Register allocation (very naive edition)
        // let liveness = b.func.liveness();
        struct Operand {
            reg: VirtualRegister,
            kind: OperandKind,
            constraint: OperandConstraint,
            pos: OperandPos,
        }

        #[derive(Default)]
        struct OperandCollector {
            operands: IndexVec<OperandId, Operand>,
        }

        impl OperandRegistrar for OperandCollector {
            fn add_operand(&mut self, operand: &mut Register, kind: OperandKind, constraint: OperandConstraint, pos: OperandPos) -> OperandId {
                // Validate operand
                if let OperandConstraint::Reuse(operand_id) = constraint {
                    assert!(operand_id.index() < self.operands.len(), "invalid reuse operand ID");
                    assert_matches!((self.operands[operand_id].pos, pos), (OperandPos::Early, OperandPos::Late), "operand can't be reused from same or later position");
                }

                self.operands.push(
                    Operand {
                        reg: operand.as_virtual().expect("operands must be virtual registers before register allocation"),
                        kind,
                        constraint,
                        pos,
                    }
                )
            }
        }

        #[derive(Default)]
        struct OperandAssigner {
            operands: IndexCounter<OperandId>,
            assignments: IndexVec<OperandId, PhysicalRegister>,
            early_assignments: HashSet<PhysicalRegister>,
            late_assignments: HashSet<PhysicalRegister>,
        }

        impl OperandRegistrar for OperandAssigner {
            fn add_operand(&mut self, operand: &mut Register, _kind: OperandKind, constraint: OperandConstraint, pos: OperandPos) -> OperandId {
                let next_idx = self.operands.next_idx();
                let assignment = self.assignments[next_idx];

                let assignment_set = match pos {
                    OperandPos::Early => &mut self.early_assignments,
                    OperandPos::Late => &mut self.late_assignments,
                };
                if !assignment_set.insert(assignment) {
                    panic!("same physical register cannot be assigned to more than one operand at the same position");
                }

                // Validate assignment for this operand
                match constraint {
                    OperandConstraint::FixedReg(fixed) => assert_eq!(assignment, fixed),
                    OperandConstraint::Reuse(reused_operand) => assert_eq!(assignment, self.assignments[reused_operand]),
                    OperandConstraint::Reg | OperandConstraint::StackAllowed => {},
                }

                *operand = Register::Physical(assignment);

                next_idx
            }
        }

        let mut cursor = b.func.make_cursor_mut();
        let mut stack_map = HashMap::<VirtualRegister, StackSlotId>::new();
        while let Some(_block) = cursor.next_block() {
            while let Some(instr) = cursor.next_instr() {
                let mut collector = OperandCollector::default();
                cursor.func.instrs[instr].register_operands(&mut collector);

                let mut free_registers: Vec<_> = (9..=15).rev()
                    .map(|num| PhysicalRegister { num, class: RegisterClass::Int })
                    .collect();

                let mut assignments = IndexVec::<OperandId, PhysicalRegister>::new();
                for (operand_id, operand) in collector.operands.iter_enumerated() {
                    let assignment = match operand.constraint {
                        OperandConstraint::FixedReg(physical_register) => {
                            physical_register
                        },
                        OperandConstraint::Reg | OperandConstraint::StackAllowed => {
                            free_registers.pop().unwrap()
                        },
                        OperandConstraint::Reuse(operand_id) => {
                            assignments[operand_id]
                        },
                    };
                    assignments.push_at(operand_id, assignment);

                    let stack_slot = *stack_map.entry(operand.reg).or_insert_with(|| {
                        cursor.func.push_stack_slot(8, 8)
                    });
                    match operand.kind {
                        OperandKind::Def => {
                            cursor.insert_instr_after_cur(Arm64Instr::PseudoStoreStackSlot { width: IntWidth::W64, src: UseOperand::new(assignment), stack_slot, offset: 0 });
                        },
                        OperandKind::Use => {
                            cursor.insert_instr_before_cur(Arm64Instr::PseudoLoadStackSlot { width: IntWidth::W64, dest: DefOperand::from_physical(assignment), stack_slot, offset: 0 });
                        },
                    }
                }

                let mut assigner = OperandAssigner {
                    assignments,
                    ..Default::default()
                };
                cursor.func.instrs[instr].register_operands(&mut assigner);
            }
        }
    }

    pub fn build_lir(&self, mir_func: &mir::Function) -> Function<Arm64Instr> {
        let mut b = Builder::new(mir_func);
        self.build_arm64_lir(&mut b);
        b.func
    }

    #[display_adapter]
    pub fn display_arm64_lir_register(&self, func: &Function<Arm64Instr>, reg: Register, width: impl Into<RegisterWidth> + Copy + 'display_adapter_lifetime, f: &mut Formatter) {
        match reg {
            Register::Physical(reg) => write!(f, "{}", self.display_arm64_lir_phys_register(func, reg, width)),
            Register::Virtual(reg) => write!(f, "{}", self.display_arm64_lir_virt_register(func, reg, width)),
        }
    }

    #[display_adapter]
    pub fn display_arm64_lir_virt_register(&self, _func: &Function<Arm64Instr>, reg: VirtualRegister, _width: impl Into<RegisterWidth> + Copy + 'display_adapter_lifetime, f: &mut Formatter) {
        write!(f, "%v{}", reg.num)
    }

    #[display_adapter]
    pub fn display_arm64_lir_phys_register(&self, _func: &Function<Arm64Instr>, reg: PhysicalRegister, width: impl Into<RegisterWidth> + Copy + 'display_adapter_lifetime, f: &mut Formatter) {
        match reg.class {
            RegisterClass::Int => match width.into() {
                RegisterWidth::W32 => write!(f, "w{}", reg.num),
                RegisterWidth::W64 => write!(f, "x{}", reg.num),
            },
            RegisterClass::Float => match width.into() {
                RegisterWidth::W32 => write!(f, "s{}", reg.num),
                RegisterWidth::W64 => write!(f, "d{}", reg.num),
            },
        }
    }

    #[display_adapter]
    pub fn display_arm64_lir_arg_operand(&self, func: &Function<Arm64Instr>, assignment: &ArgOperand, width: impl Into<RegisterWidth> + Copy + 'display_adapter_lifetime, f: &mut Formatter) {
        write!(
            f,
            "{} [in {}]",
            self.display_arm64_lir_register(func, assignment.dest.reg(), width),
            self.display_arm64_lir_phys_register(func, assignment.src, width),
        )
    }

    #[display_adapter]
    pub fn display_arm64_lir_ret_operand(&self, func: &Function<Arm64Instr>, assignment: &RetOperand, width: impl Into<RegisterWidth> + Copy + 'display_adapter_lifetime, f: &mut Formatter) {
        write!(
            f,
            "{} [in {}]",
            self.display_arm64_lir_register(func, assignment.src.reg(), width),
            self.display_arm64_lir_phys_register(func, assignment.dest, width),
        )
    }

    #[display_adapter]
    pub fn display_arm64_lir_mov_instr_with_src(&self, func: &Function<Arm64Instr>, src: UseOperand, dest: &DefOperand, width: impl Into<RegisterWidth> + Copy + 'display_adapter_lifetime, immediate: u64, shift: u8, variant: char, f: &mut Formatter) {
        write!(f, "mov{} {}, {}, #{}", variant, self.display_arm64_lir_register(func, dest.reg(), width), self.display_arm64_lir_register(func, src.reg(), width), immediate)?;
        if shift > 0 {
            write!(f, ", lsl #{}", shift)?;
        }
        Ok(())
    }

    #[display_adapter]
    pub fn display_arm64_lir_mov_instr(&self, func: &Function<Arm64Instr>, dest: &DefOperand, width: impl Into<RegisterWidth> + Copy + 'display_adapter_lifetime, immediate: u64, shift: u8, variant: char, f: &mut Formatter) {
        write!(f, "mov{} {}, #{}", variant, self.display_arm64_lir_register(func, dest.reg(), width), immediate)?;
        if shift > 0 {
            write!(f, ", lsl #{}", shift)?;
        }
        Ok(())
    }

    #[display_adapter]
    pub fn display_arm64_lir_instr(&self, func: &Function<Arm64Instr>, instr_id: InstrId, f: &mut Formatter) {
        match func.instrs[instr_id] {
            Arm64Instr::PseudoArgs(ref args) => {
                write!(f, "@args")?;
                if !args.is_empty() {
                    write!(f, " {{")?;
                    let mut first = true;
                    for arg in args {
                        if !first {
                            write!(f, ", ")?;
                        } else {
                            first = false;
                        }

                        write!(f, "{}", self.display_arm64_lir_arg_operand(func, arg, RegisterWidth::W64))?;
                    }
                    write!(f, " }}")?;
                }
            },
            Arm64Instr::PseudoRet(ref values) => {
                write!(f, "@ret")?;
                if values.len() == 1 {
                    write!(f, " {}", self.display_arm64_lir_ret_operand(func, &values[0], RegisterWidth::W64))?;
                } else if !values.is_empty() {
                    write!(f, " {{ ")?;
                    let mut first = true;
                    for value in values {
                        if !first {
                            write!(f, ", ")?;
                        } else {
                            first = false;
                        }

                        write!(f, "{}", self.display_arm64_lir_ret_operand(func, value, RegisterWidth::W64))?;
                    }
                    write!(f, " }}")?;
                }
            },
            Arm64Instr::PseudoMovImmediate32 { ref dest, immediate } => write!(f, "@mov32 {}, #{}", self.display_arm64_lir_register(func, dest.reg(), IntWidth::W32), immediate)?,
            Arm64Instr::PseudoMovImmediate64 { ref dest, immediate } => write!(f, "@mov64 {}, #{}", self.display_arm64_lir_register(func, dest.reg(), IntWidth::W64), immediate)?,
            Arm64Instr::PseudoLoadStackSlot { width, ref dest, stack_slot, offset } => {
                write!(f, "@ldr {}, [sp, %ss{}", self.display_arm64_lir_register(func, dest.reg(), width), stack_slot.index())?;
                if offset != 0 {
                    write!(f, " + #{}", offset)?;
                }
                write!(f, "]")?;
            },
            Arm64Instr::PseudoStoreStackSlot { width, src, stack_slot, offset } => {
                write!(f, "@str {}, [sp, %ss{}", self.display_arm64_lir_register(func, src.reg(), width), stack_slot.index())?;
                if offset != 0 {
                    write!(f, " + #{}", offset)?;
                }
                write!(f, "]")?;
            },

            Arm64Instr::MovK { src, ref dest, immediate, shift, width } => write!(f, "{}", self.display_arm64_lir_mov_instr_with_src(func, src, &dest, width, immediate.into(), shift, 'k'))?,
            Arm64Instr::MovZ { ref dest, immediate, shift, width } => write!(f, "{}", self.display_arm64_lir_mov_instr(func, dest, width, immediate.into(), shift, 'z'))?,
            Arm64Instr::MovN { ref dest, immediate, shift, width } => write!(f, "{}", self.display_arm64_lir_mov_instr(func, dest, width, immediate.into(), shift, 'n'))?,

            Arm64Instr::Mov { width, src, ref dest } => {
                write!(f, "mov {}, {}", self.display_arm64_lir_register(func, dest.reg(), width), self.display_arm64_lir_register(func, src.reg(), width))?;
            },
        };
        Ok(())
    }

    #[display_adapter]
    fn display_lir_block(&self, func: &Function<Arm64Instr>, id: BlockId, f: &mut Formatter) {
        let _block = &func.blocks[id];
        writeln!(f, "%block{}:", id.index())?;

        let mut cursor = func.make_cursor();
        cursor.goto_top(id);
        while let Some(instr_id) = cursor.next_instr() {
            writeln!(f, "    {}", self.display_arm64_lir_instr(func, instr_id))?;
        }
        Ok(())
    }

    #[display_adapter]
    pub fn display_lir_function(&self, func: &Function<Arm64Instr>, f: &mut Formatter) {
        writeln!(f, "fn {} {{", self.fn_name(func.name))?;
        if let Some(entry_block) = func.entry_block() {
            write!(f, "{}", self.display_lir_block(func, entry_block))?;
        } else {
            writeln!(f, "<no entry block>")?;
        }

        for block_id in func.make_cursor().block_ids_iter() {
            if Some(block_id) != func.entry_block {
                write!(f, "{}", self.display_lir_block(func, block_id))?;
            }
        }

        write!(f, "}}")
    }
}

fn pseudo_mov<'a>(cursor: &mut CursorMut<'a, Arm64Instr>, width: IntWidth, dest: DefOperand, immediate: u64) {
    let (num_chunks, mask) = match width {
        IntWidth::W32 => (2, u32::MAX.into()),
        IntWidth::W64 => (4, u64::MAX),
    };
    debug_assert!(immediate <= mask);
    if immediate == 0 {
        cursor.insert_instr_before_cur(
            Arm64Instr::MovZ {
                width,
                dest,
                immediate: 0,
                shift: 0
            }
        );
    } else if immediate == mask {
        cursor.insert_instr_before_cur(
            Arm64Instr::MovN {
                width,
                dest,
                immediate: 0,
                shift: 0
            }
        );
    } else {
        let mut num_zeros = 0;
        let mut num_neg_ones = 0;
        for i in 0..num_chunks {
            let chunk = (immediate >> (i * 16)) & 0xFFFF;
            if chunk == 0 {
                num_zeros += 1;
            } else if chunk == 0xffff {
                num_neg_ones += 1;
            }
        }

        let pattern = if num_zeros >= num_neg_ones {
            0
        } else {
            0xFFFF
        };
        enum State {
            Initial(DefOperand),
            Other(InstrId),
        }
        let mut state = State::Initial(dest);
        for i in 0..num_chunks {
            let chunk = (immediate >> (i * 16)) & 0xFFFF;
            if chunk != pattern {
                let instr = match state {
                    State::Initial(dest) => {
                        if pattern == 0 {
                            cursor.insert_instr_before_cur(
                                Arm64Instr::MovZ {
                                    width,
                                    dest,
                                    immediate: chunk.try_into().unwrap(),
                                    shift: i * 16,
                                }
                            )
                        } else {
                            let immediate: u16 = chunk.try_into().unwrap();
                            cursor.insert_instr_before_cur(
                                Arm64Instr::MovN {
                                    width,
                                    dest,
                                    immediate: !immediate,
                                    shift: i * 16,
                                }
                            )
                        }
                    },
                    State::Other(prev_instr) => {
                        let prev_result = cursor.func.make_def_operand(RegisterClass::Int);
                        let src = prev_result.make_use();
                        let dest = cursor.func.instrs[prev_instr].replace_single_def(prev_result);
                        cursor.insert_instr_before_cur(
                            Arm64Instr::MovK {
                                width,
                                src,
                                dest,
                                immediate: chunk.try_into().unwrap(),
                                shift: i * 16,
                            }
                        )
                    },
                };
                state = State::Other(instr);
            }
        }
    }

    cursor.remove_instr();
}
