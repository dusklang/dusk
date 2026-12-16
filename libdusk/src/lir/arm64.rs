use std::{assert_matches, mem};
use std::collections::{HashMap, HashSet};

use arbitrary_int::traits::Integer;
use arbitrary_int::{i7, i26, u12};
use dusk_proc_macros::display_adapter;

use crate::driver::Driver;
use crate::index_counter::IndexCounter;
use crate::index_vec::IndexVec;
use crate::linker::exe::{Exe, ExeFuncId, FixupTargetId};
use crate::lir::cursor::{Cursor, CursorMut};
use crate::lir::func::{BlockId, DefOperand, Function, InstrId, LirInstr, OperandConstraint, OperandId, OperandKind, OperandPos, OperandRegistrar, PhysicalRegister, Register, RegisterClass, FrameSlotId, UseOperand, VirtualRegister};
use crate::target::OperatingSystem;
use crate::util::narrow;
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

    pub const FP:   PhysicalRegister = PhysicalRegister { num: 29, class: RegisterClass::Int };
    pub const LR:   PhysicalRegister = PhysicalRegister { num: 30, class: RegisterClass::Int };

    pub const SP:   PhysicalRegister = PhysicalRegister { num: 31, class: RegisterClass::Int };
    pub const ZERO: PhysicalRegister = PhysicalRegister { num: 32, class: RegisterClass::Int };
}

#[derive(Clone)]
pub struct ParamOperand {
    pub src: PhysicalRegister,
    pub dest: DefOperand,
}

#[derive(Clone)]
pub struct RetOperand {
    pub src: UseOperand,
    pub dest: PhysicalRegister,
}

#[derive(Clone)]
pub struct CallArgumentOperand {
    pub src: UseOperand,
    pub dest: PhysicalRegister,
}

#[derive(Clone)]
pub struct CallReturnValueOperand {
    pub src: PhysicalRegister,
    pub dest: DefOperand,
}

#[derive(Clone, Copy)]
pub enum StackLocation {
    // Slots from this function's stack frame, i.e. sandwiched in between SP and FP, if a frame
    // pointer is used for this function, or else sandwiched between SP and the caller's frame.
    FrameSlot {
        slot: FrameSlotId,
        offset: u16,
    },
    // Slots above this function's stack frame, used by the caller for passing parameters or
    // receiving return values on the stack.
    ParamSlot {
        offset: u16,
    },
}

#[derive(Clone, Copy)]
pub enum PairAddressingMode {
    PostIndex,     // [Rn], #imm
    PreIndex,      // [Rn, #imm]!
    SignedOffset,  // [Rn, #imm]
}

pub enum Arm64Instr {
    PseudoParams(Vec<ParamOperand>),
    PseudoRet(Vec<RetOperand>),

    PseudoDuskCall {
        callee: ExeFuncId,
        arg_operands: Vec<CallArgumentOperand>,
        ret_value_operands: Vec<CallReturnValueOperand>,
    },

    PseudoSysCall {
        immediate: u16,
        arg_operands: Vec<CallArgumentOperand>,
        ret_value_operands: Vec<CallReturnValueOperand>,
    },

    PseudoMovImmediate64 {
        dest: DefOperand,
        immediate: u64
    },
    PseudoMovImmediate32 {
        dest: DefOperand,
        immediate: u32,
    },

    // ldr {dest}, [sp, {frame_slot + offset}]
    PseudoLoadStack {
        size: DataSize,
        is_signed: bool,
        dest: DefOperand,
        location: StackLocation,
    },
    // str {src}, [sp, {frame_slot + offset}]
    PseudoStoreStack {
        size: DataSize,
        src: UseOperand,
        location: StackLocation,
    },

    PseudoFormFixupAddress {
        dest: DefOperand,
        target: FixupTargetId,
    },

    Nop,

    Blr { location: UseOperand },

    Ret { ret_location: UseOperand },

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

    SubImmediate {
        width: IntWidth,
        dest: DefOperand,
        src: UseOperand,
        immediate: u12,
        l_shift_immediate_by_12: bool,
    },
    AddImmediate {
        width: IntWidth,
        dest: DefOperand,
        src: UseOperand,
        immediate: u12,
        l_shift_immediate_by_12: bool,
    },

    Ldr {
        dest: DefOperand,
        location: UseOperand,
        offset: MemoryOffset12,
    },

    Ldrs {
        dest_width: IntWidth,
        dest: DefOperand,
        location: UseOperand,
        offset: MemoryOffset12,
    },

    Str {
        src: UseOperand,
        location: UseOperand,
        offset: MemoryOffset12,
    },

    Stp {
        src1: UseOperand,
        src2: UseOperand,
        location: UseOperand,
        offset: PairAccessOffsetImmediate,
        addressing_mode: PairAddressingMode,
    },
    Ldp {
        dest1: DefOperand,
        dest2: DefOperand,
        location: UseOperand,
        offset: PairAccessOffsetImmediate,
        addressing_mode: PairAddressingMode,
    },
}

impl LirInstr for Arm64Instr {
    fn register_operands(&mut self, registrar: &mut impl OperandRegistrar) {
        match self {
            Arm64Instr::PseudoParams(operands) => for operand in operands {
                registrar.add_fixed_def(&mut operand.dest, operand.src);
            },
            Arm64Instr::PseudoRet(operands) => for operand in operands {
                registrar.add_fixed_use(&mut operand.src, operand.dest);
            },
            Arm64Instr::PseudoDuskCall { arg_operands, ret_value_operands, .. }
                | Arm64Instr::PseudoSysCall { arg_operands, ret_value_operands, .. } =>
            {
                for operand in arg_operands {
                    registrar.add_fixed_use(&mut operand.src, operand.dest);
                }

                for operand in ret_value_operands {
                    registrar.add_fixed_def(&mut operand.dest, operand.src);
                }
            },

            Arm64Instr::PseudoMovImmediate32 { dest, .. } | Arm64Instr::PseudoMovImmediate64 { dest, .. }
                | Arm64Instr::PseudoLoadStack { dest, .. }
                | Arm64Instr::MovN { dest, .. } | Arm64Instr::MovZ { dest, .. } => registrar.add_def(dest),
            Arm64Instr::PseudoStoreStack { src, .. } => {
                registrar.add_use(src);
            },
            Arm64Instr::PseudoFormFixupAddress { dest, .. } => {
                registrar.add_def(dest);
            },

            Arm64Instr::Blr { location } => {
                registrar.add_use(location);
            },
            Arm64Instr::MovK { src, dest, .. } => {
                let read = registrar.add_use(src);
                registrar.add_def_with_reuse(dest, read);
            },
            Arm64Instr::Mov { src, dest, .. } | Arm64Instr::SubImmediate { src, dest, .. } | Arm64Instr::AddImmediate { src, dest, .. } => {
                registrar.add_use(src);
                registrar.add_def(dest);
            },
            Arm64Instr::Ldr { dest, location, .. } | Arm64Instr::Ldrs { dest, location, .. } => {
                registrar.add_def(dest);
                registrar.add_use(location);
            },
            Arm64Instr::Str { src, location, .. } => {
                registrar.add_use(src);
                registrar.add_use(location);
            },
            Arm64Instr::Stp { src1, src2, location, .. } => {
                registrar.add_use(src1);
                registrar.add_use(src2);
                registrar.add_use(location);
            },
            Arm64Instr::Ldp { dest1, dest2, location, .. } => {
                registrar.add_def(dest1);
                registrar.add_def(dest2);
                registrar.add_use(location);
            },
            Arm64Instr::Ret { ret_location } => { registrar.add_use(ret_location); },
            Arm64Instr::Nop => {},
        }
    }
}

#[derive(Copy, Clone, Debug)]
pub enum IntWidth {
    W32,
    W64,
}

impl IntWidth {
    pub const fn is_64_bit(self) -> bool { matches!(self, IntWidth::W64) }
    pub const fn is_32_bit(self) -> bool { matches!(self, IntWidth::W32) }
}

#[derive(Copy, Clone)]
pub struct PairAccessOffsetImmediate {
    width: IntWidth,
    immediate: i7,
}

impl PairAccessOffsetImmediate {
    pub fn try_new(width: IntWidth, immediate: i16) -> Option<PairAccessOffsetImmediate> {
        let fac = 4 << (width.is_64_bit() as i16);
        if immediate % fac != 0 {
            return None;
        }
        let immediate: i7 = narrow(immediate / fac)?;
        Some(
            PairAccessOffsetImmediate {
                width,
                immediate,
            }
        )
    }

    pub fn width(self) -> IntWidth { self.width }
    pub fn encoding(self) -> i7 { self.immediate }
    pub fn offset(self) -> i16 {
        let fac = 4 << (self.width.is_64_bit() as i16);
        self.immediate.as_i16() * fac
    }
}

#[derive(Copy, Clone)]
pub struct BranchOffset26(i26);

impl BranchOffset26 {
    pub fn try_new(offset: i32) -> Option<BranchOffset26> {
        if offset % 4 != 0 {
            return None;
        }
        let offset = narrow(offset / 4)?;
        Some(BranchOffset26(offset))
    }

    pub fn encoding(self) -> i26 {
        self.0
    }

    pub fn offset(self) -> i32 {
        self.0.as_i32() * 4
    }
}

#[derive(Copy, Clone)]
pub struct MemoryOffset12 {
    size: DataSize,
    encoding: u12,
}

impl MemoryOffset12 {
    pub fn try_new(size: DataSize, offset: u32) -> Option<MemoryOffset12> {
        let fac = 1u32 << (size as u32);
        if !offset.is_multiple_of(fac) {
            return None;
        }
        Some(
            MemoryOffset12 {
                size,
                encoding: narrow(offset / fac)?,
            }
        )
    }

    pub fn new(size: DataSize, offset: u32) -> MemoryOffset12 {
        Self::try_new(size, offset).unwrap()
    }

    pub fn size(self) -> DataSize { self.size }
    pub fn encoding(self) -> u12 { self.encoding }
    pub fn offset(self) -> u32 {
        self.encoding.as_u32() << (self.size as u32)
    }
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

// Caution: don't reorder the variants here; the numeric value is used by the arm64 encoder as instruction bits.
#[repr(u32)]
#[derive(Copy, Clone)]
pub enum DataSize {
    Bits8,
    Bits16,
    Bits32,
    Bits64,
}

impl From<ty::IntWidth> for DataSize {
    fn from(value: ty::IntWidth) -> Self {
        match value {
            ty::IntWidth::W64 | ty::IntWidth::Pointer => DataSize::Bits64,
            ty::IntWidth::W32 => DataSize::Bits32,
            ty::IntWidth::W16 => DataSize::Bits16,
            ty::IntWidth::W8  => DataSize::Bits8,
        }
    }
}

impl DataSize {
    fn int_width(self) -> IntWidth {
        match self {
            DataSize::Bits64 => IntWidth::W64,
            DataSize::Bits32 | DataSize::Bits16 | DataSize::Bits8 => IntWidth::W32,
        }
    }

    fn bit_width(self) -> usize {
        self.num_bytes() * 8
    }

    fn num_bytes(self) -> usize {
        match self {
            DataSize::Bits8 => 1,
            DataSize::Bits16 => 2,
            DataSize::Bits32 => 4,
            DataSize::Bits64 => 8,
        }
    }
}

#[derive(Copy, Clone)]
enum Value {
    Nothing,
    VirtualRegister(VirtualRegister),
    Const(Const),
    StackAddress {
        slot: FrameSlotId,
        offset: usize,
        size: usize,
    },
    StackValue {
        slot: FrameSlotId,
        offset: usize,
        size: usize,
    },
}

#[derive(Clone, Copy, Debug)]
enum ParamLowering {
    Register(PhysicalRegister),
    Stack {
        // positive offset from SP when the function begins. (e.g., offset=0 here means 16 past FP, if frame pointers are used)
        offset: usize,
    },
}

// Just like ParamLowering, but refers to virtual registers instead of physical registers.
// Used by the LIR builder to know where to find parameter values which have been assigned virtual registers.
#[derive(Clone, Copy)]
enum ParamMapping {
    Register(VirtualRegister),
    Stack {
        // positive offset from SP when the function begins. (e.g., offset=0 here means 16 past FP, if frame pointers are used)
        offset: usize,
    },
}

#[derive(Debug)]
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

#[derive(Copy, Clone, PartialEq, Eq)]
enum PlatformAbi {
    MacOS,
    Linux,
    Windows,
}

#[derive(Default)]
struct FunctionCallLowerer {
    ret_value: Vec<RetValueLowering>,
    params: Vec<ParamLowering>,
    c_variadic_args: Vec<ParamLowering>,
    next_gpr: usize,
    stack_offset: usize,
}

impl FunctionCallLowerer {
    fn lower_int_arg(&mut self, abi: PlatformAbi, is_variadic_arg: bool, size: DataSize) -> ParamLowering {
        // AAPCS64 puts variadic arguments in registers, just like normal parameters.
        // Apple puts them on the stack, aligned to 8 bytes.
        if abi == PlatformAbi::MacOS && is_variadic_arg {
            self.stack_offset = self.stack_offset.next_multiple_of(8);
            let lowering = ParamLowering::Stack { offset: self.stack_offset };
            self.stack_offset += 8;
            lowering
        } else if self.next_gpr < 8 {
            let reg = PhysicalRegister { num: self.next_gpr, class: RegisterClass::Int };
            self.next_gpr += 1;
            ParamLowering::Register(reg)
        } else {
            let num_bytes = size.num_bytes();
            // AAPCS64 requires all arguments passed on the stack to be aligned to
            // 8 bytes. Apple does the same for variadic arguments, but aligns
            // non-variadic arguments to their natural alignment instead.
            let alignment = if abi == PlatformAbi::MacOS {
                num_bytes
            } else {
                8
            };
            self.stack_offset = self.stack_offset.next_multiple_of(alignment);
            let lowering = ParamLowering::Stack { offset: self.stack_offset };
            self.stack_offset += num_bytes;
            lowering
        }
    }

    fn lower_arg(&mut self, abi: PlatformAbi, is_variadic_arg: bool, param_ty: &Type) {
        let param = match *param_ty {
            Type::Int { width, .. } => {
                self.lower_int_arg(abi, is_variadic_arg, width.into())
            },
            Type::Pointer(_) => self.lower_int_arg(abi, is_variadic_arg, DataSize::Bits64),
            _ => todo!(),
        };

        if !is_variadic_arg {
            self.params.push(param);
        } else {
            self.c_variadic_args.push(param);
        }
    }
}

// Copy from param passed in stack, to virtual register
struct ParamStackCopy {
    size: DataSize,
    is_signed: bool,
    src_offset: usize,
    dest: DefOperand,
}

#[derive(Default)]
struct StackLayout {
    frame_size: usize,
    slot_offsets: IndexVec<FrameSlotId, usize>
}

impl PlatformAbi {
    fn lower_call(self, signature: &FunctionType, c_variadic_arg_tys: &[Type]) -> FunctionCallLowering {
        let mut lowerer = FunctionCallLowerer::default();
        for (i, param_ty) in signature.param_tys.iter().chain(c_variadic_arg_tys).enumerate() {
            let is_variadic = i >= signature.param_tys.len();
            lowerer.lower_arg(self, is_variadic, param_ty);
        }

        match *signature.return_ty {
            Type::Int { .. } | Type::Pointer(_) => {
                lowerer.ret_value.push(RetValueLowering::Register(Arm64Reg::R0))
            },
            Type::Void => {},
            _ => todo!(),
        }

        FunctionCallLowering {
            signature: FunctionSignatureLowering {
                params: lowerer.params,
                ret_value: lowerer.ret_value,
            },
            c_variadic_args: lowerer.c_variadic_args,
        }
    }

    fn lower_signature(self, signature: &FunctionType) -> FunctionSignatureLowering {
        self.lower_call(signature, &[]).signature
    }

    fn layout_stack(self, func: &Function<Arm64Instr>) -> StackLayout {
        // Layout each stack slot in terms of how far away it is from the top of our frame. i.e.
        // if the first slot's size and alignment is 4 bytes, and frame pointers are used for this
        // function, then it will go in fp - 4 (or equivalently, sp + frame_size - 4)
        let mut slot_offsets = IndexVec::<FrameSlotId, usize>::new();
        let mut frame_size = 0usize;

        for (slot_id, slot) in func.frame_slots.iter_enumerated() {
            frame_size = frame_size.next_multiple_of(slot.align) + slot.size;
            slot_offsets.push_at(slot_id, frame_size);
        }
        frame_size = frame_size.next_multiple_of(16);

        StackLayout { frame_size, slot_offsets }
    }

    fn generate_prologue(self, cursor: &mut CursorMut<Arm64Instr>, layout: &StackLayout) {
        let imm = narrow(layout.frame_size + 16).unwrap();
        cursor.insert_instr_before_cur(Arm64Instr::SubImmediate { width: IntWidth::W64, dest: DefOperand::from_physical(Arm64Reg::SP), src: UseOperand::new(Arm64Reg::SP), immediate: imm, l_shift_immediate_by_12: false });
        cursor.insert_instr_before_cur(Arm64Instr::Stp {
            src1: UseOperand::new(Arm64Reg::FP),
            src2: UseOperand::new(Arm64Reg::LR),
            location: UseOperand::new(Arm64Reg::SP),
            offset: PairAccessOffsetImmediate::try_new(IntWidth::W64, layout.frame_size.try_into().unwrap()).unwrap(),
            addressing_mode: PairAddressingMode::SignedOffset,
        });
        cursor.insert_instr_before_cur(Arm64Instr::AddImmediate { width: IntWidth::W64, dest: DefOperand::from_physical(Arm64Reg::FP), src: UseOperand::new(Arm64Reg::SP), immediate: narrow(layout.frame_size).unwrap(), l_shift_immediate_by_12: false });

        cursor.remove_instr();
    }

    fn generate_epilogue(self, cursor: &mut CursorMut<Arm64Instr>, layout: &StackLayout, is_main: bool, exe: &mut dyn Exe) {
        // If this is the main function, we should return 0 despite the high-level return type being `void`.
        if is_main {
            match self {
                PlatformAbi::MacOS => {
                    // return code
                    cursor.insert_instr_before_cur(Arm64Instr::MovZ { width: IntWidth::W32, dest: DefOperand::from_physical(Arm64Reg::R0), immediate: 0, shift: 0 });
                },
                PlatformAbi::Linux => {
                    // return code
                    cursor.insert_instr_before_cur(Arm64Instr::MovZ { width: IntWidth::W64, dest: DefOperand::from_physical(Arm64Reg::R0), immediate: 0, shift: 0 });
                    // syscall number
                    cursor.insert_instr_before_cur(Arm64Instr::MovZ { width: IntWidth::W64, dest: DefOperand::from_physical(Arm64Reg::R8), immediate: 94, shift: 0 });
                    cursor.insert_instr_before_cur(Arm64Instr::PseudoSysCall { immediate: 0, arg_operands: Vec::new(), ret_value_operands: Vec::new() });
                    cursor.insert_instr_before_cur(Arm64Instr::Nop);
                },
                PlatformAbi::Windows => {
                    // return code
                    cursor.insert_instr_before_cur(Arm64Instr::MovZ { width: IntWidth::W32, dest: DefOperand::from_physical(Arm64Reg::R0), immediate: 0, shift: 0 });
                    let kernel32 = exe.import_dynamic_library("KERNEL32.dll");
                    let exit_process = exe.import_symbol(kernel32, "ExitProcess".to_string());
                    let exit_process_use = exe.use_imported_symbol(exit_process);
                    cursor.insert_instr_before_cur(Arm64Instr::PseudoFormFixupAddress { dest: DefOperand::from_physical(Arm64Reg::R16), target: exit_process_use });
                    cursor.insert_instr_before_cur(Arm64Instr::Blr { location: UseOperand::new(Arm64Reg::R16) });
                },
            }
        }

        cursor.insert_instr_before_cur(
            Arm64Instr::Ldp {
                dest1: DefOperand::from_physical(Arm64Reg::FP),
                dest2: DefOperand::from_physical(Arm64Reg::LR),
                location: UseOperand::new(Arm64Reg::SP),
                offset: PairAccessOffsetImmediate::try_new(IntWidth::W64, layout.frame_size.try_into().unwrap()).unwrap(),
                addressing_mode: PairAddressingMode::SignedOffset,
            }
        );
        let immediate = u12::try_new((layout.frame_size + 16).try_into().unwrap()).unwrap();
        cursor.insert_instr_before_cur(
            Arm64Instr::AddImmediate {
                width: IntWidth::W64,
                dest: DefOperand::from_physical(Arm64Reg::SP),
                src: UseOperand::new(Arm64Reg::SP),
                immediate,
                l_shift_immediate_by_12: false,
            }
        );
        cursor.insert_instr_before_cur(Arm64Instr::Ret { ret_location: UseOperand::new(Arm64Reg::LR) });
        cursor.remove_instr();
    }

    fn generate_stack_load(self, cursor: &mut CursorMut<Arm64Instr>, layout: &StackLayout, size: DataSize, is_signed: bool, dest: DefOperand, location: StackLocation) {
        let sp_offset = match location {
            StackLocation::FrameSlot { slot, offset } => layout.frame_size - layout.slot_offsets[slot] + usize::from(offset),
            StackLocation::ParamSlot { offset } => layout.frame_size + 16 + usize::from(offset),
        };
        let offset = MemoryOffset12::new(size, sp_offset.try_into().unwrap());

        if is_signed {
            cursor.insert_instr_before_cur(Arm64Instr::Ldr { dest: dest.clone(), location: UseOperand::new(Arm64Reg::SP), offset });
        } else {
            cursor.insert_instr_before_cur(Arm64Instr::Ldrs { dest_width: IntWidth::W64, dest: dest.clone(), location: UseOperand::new(Arm64Reg::SP), offset });
        }

        cursor.remove_instr();
    }

    fn generate_stack_store(self, cursor: &mut CursorMut<Arm64Instr>, layout: &StackLayout, size: DataSize, src: UseOperand, location: StackLocation) {
        let sp_offset = match location {
            StackLocation::FrameSlot { slot, offset } => layout.frame_size - layout.slot_offsets[slot] + usize::from(offset),
            StackLocation::ParamSlot { offset } => layout.frame_size + 16 + usize::from(offset),
        };
        let offset = MemoryOffset12::new(size, sp_offset.try_into().unwrap());
        cursor.insert_instr_before_cur(Arm64Instr::Str { src, location: UseOperand::new(Arm64Reg::SP), offset });
        cursor.remove_instr();
    }
}

pub struct Builder<'mir> {
    mir_func: &'mir mir::Function,
    func: Function<Arm64Instr>,
    block_map: HashMap<mir::BlockId, BlockId>,
    value_map: HashMap<mir::ValueId, Value>,
    sig_lowering: FunctionSignatureLowering,
    param_mappings: Vec<ParamMapping>,
    abi: PlatformAbi,
}

impl<'mir> Builder<'mir> {
    pub fn new(mir_func: &'mir mir::Function, os: OperatingSystem) -> Self {
        let mut func = Function::new();
        func.name = mir_func.name;

        let abi = match os {
            OperatingSystem::Android | OperatingSystem::Linux => PlatformAbi::Linux,
            OperatingSystem::MacOS => PlatformAbi::MacOS,
            OperatingSystem::Windows => PlatformAbi::Windows,
        };
        let sig_lowering = abi.lower_signature(&mir_func.ty);

        Self {
            mir_func,
            func,
            block_map: Default::default(),
            value_map: Default::default(),
            sig_lowering,
            param_mappings: Default::default(),
            abi,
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
                        let slot = b.func.push_frame_slot(size, align);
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
                    ref instr => todo!("{:?}", instr),
                }
            },
            mir::ValueKind::Parameter { block, index } => {
                assert_eq!(block, b.mir_func.entry_block, "basic block parameters are not yet implemented");
                match b.param_mappings[index] {
                    ParamMapping::Register(reg) => Value::VirtualRegister(reg),
                    ParamMapping::Stack { .. } => todo!(),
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

    fn build_arm64_lir(&self, b: &mut Builder<'_>, is_main: bool, exe: &mut dyn Exe) {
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

        assert!(b.param_mappings.is_empty());
        let mut param_operands = Vec::new();
        let mut param_stack_copies = Vec::new();
        for (ty, &lowering) in b.mir_func.ty.param_tys.iter().zip(&b.sig_lowering.params) {
            match lowering {
                ParamLowering::Register(src) => {
                    let dest = b.func.make_def_operand(src.class);
                    b.param_mappings.push(ParamMapping::Register(dest.reg().as_virtual().unwrap()));
                    param_operands.push(ParamOperand { src, dest });
                },
                ParamLowering::Stack { offset } => {
                    fn map_int_stack_param(func: &mut Function<Arm64Instr>, size: DataSize, is_signed: bool, src_offset: usize) -> (ParamMapping, ParamStackCopy) {
                        let dest = func.make_def_operand(RegisterClass::Int);
                        let mapping = ParamMapping::Register(dest.reg().as_virtual().unwrap());
                        let copy = ParamStackCopy {
                            size,
                            is_signed,
                            src_offset,
                            dest,
                        };
                        (mapping, copy)
                    }
                    let mapping = match *ty {
                        Type::Int { width, is_signed } => {
                            let (mapping, copy) = map_int_stack_param(&mut b.func, width.into(), is_signed, offset);
                            param_stack_copies.push(copy);
                            mapping
                        },
                        Type::Pointer(_) => {
                            let (mapping, copy) = map_int_stack_param(&mut b.func, DataSize::Bits64, false, offset);
                            param_stack_copies.push(copy);
                            mapping
                        },
                        _ => ParamMapping::Stack { offset }
                    };
                    b.param_mappings.push(mapping);
                },
            }
        }
        let mut param_operands = Some(param_operands);
        let mut param_stack_copies = Some(param_stack_copies);

        // Lower MIR instructions to LIR ones
        cursor.position = mir::cursor::CursorPosition::None;
        while let Some(mir_block_id) = cursor.next_block() {
            let block_id = b.block_map[&mir_block_id];
            if mir_block_id == b.mir_func.entry_block {
                let param_operands = mem::take(&mut param_operands)
                    .expect("internal compiler error: no parameter list found. Is there more than one MIR entry block?");
                b.func.push_instr(block_id, Arm64Instr::PseudoParams(param_operands));

                let param_stack_copies = mem::take(&mut param_stack_copies)
                    .expect("internal compiler error: no param stack copies list found.");
                for copy in param_stack_copies {
                    b.func.push_instr(
                        block_id,
                        Arm64Instr::PseudoLoadStack {
                            size: copy.size,
                            is_signed: copy.is_signed,
                            dest: copy.dest,
                            location: StackLocation::ParamSlot {
                                offset: copy.src_offset.try_into().unwrap()
                            }
                        }
                    );
                }
            }

            while let Some(mir_instr_id) = cursor.next_instr() {
                let instr = &b.mir_func.instrs[mir_instr_id];
                match instr.kind {
                    mir::InstrKind::Const(_) | mir::InstrKind::Alloca(_) => {
                        self.map_value(b, instr.value);
                    },
                    mir::InstrKind::Call(ref call) => {
                        match *call {
                            mir::CallKind::Call { ref arguments, ref generic_arguments, func } => {
                                assert!(generic_arguments.is_empty());
                                let arguments: Vec<_> = arguments.iter().map(|&arg| self.map_value(b, arg)).collect();

                                let function_sigs = self.mir.function_sigs.pin();
                                let signature = function_sigs.get(&func).unwrap();
                                let lowering = b.abi.lower_call(&signature.ty, &[]);
                                assert_eq!(arguments.len(), signature.ty.param_tys.len());
                                assert_eq!(arguments.len(), lowering.signature.params.len());
                                let exe_func = exe.register_func(func);
                                let mut arg_operands = Vec::new();
                                for (&arg_value, param_lowering) in arguments.iter().zip(&lowering.signature.params) {
                                    match *param_lowering {
                                        ParamLowering::Register(dest) => {
                                            let src = self.load_scalar_value(b, block_id, arg_value).unwrap();
                                            arg_operands.push(CallArgumentOperand { src, dest });
                                        },
                                        ref l => todo!("{:?}", l),
                                    }
                                }

                                let mut ret_value_operands = Vec::new();
                                let ret_value = match lowering.signature.ret_value.len() {
                                    0 => Value::Nothing,
                                    1 => match lowering.signature.ret_value[0] {
                                        RetValueLowering::Register(src) => {
                                            let dest = b.func.make_def_operand(src.class);
                                            let reg = dest.reg().as_virtual().unwrap();
                                            ret_value_operands.push(CallReturnValueOperand { src, dest });
                                            Value::VirtualRegister(reg)
                                        },
                                        ref l => todo!("{:?}", l),
                                    },
                                    n => todo!("{} return value operands", n),
                                };


                                b.value_map.insert(instr.value, ret_value);

                                b.func.push_instr(block_id, Arm64Instr::PseudoDuskCall { callee: exe_func, arg_operands, ret_value_operands });
                            },
                            ref call => todo!("{:?}", call),
                        }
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

        #[derive(Default, Debug)]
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
        let mut stack_map = HashMap::<VirtualRegister, FrameSlotId>::new();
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

                    let slot = *stack_map.entry(operand.reg).or_insert_with(|| {
                        cursor.func.push_frame_slot(8, 8)
                    });
                    let location = StackLocation::FrameSlot { slot, offset: 0 };
                    match operand.kind {
                        OperandKind::Def => {
                            cursor.insert_instr_after_cur(
                                Arm64Instr::PseudoStoreStack {
                                    size: DataSize::Bits64,
                                    src: UseOperand::new(assignment),
                                    location,
                                }
                            );
                        },
                        OperandKind::Use => {
                            cursor.insert_instr_before_cur(
                                Arm64Instr::PseudoLoadStack {
                                    size: DataSize::Bits64,
                                    is_signed: false,
                                    dest: DefOperand::from_physical(assignment),
                                    location,
                                }
                            );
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

        let stack_layout = b.abi.layout_stack(&b.func);
        let mut cursor = b.func.make_cursor_mut();
        while let Some(_block) = cursor.next_block() {
            while let Some(instr) = cursor.next_instr() {
                match cursor.func.instrs[instr] {
                    Arm64Instr::PseudoParams(_) => {
                        b.abi.generate_prologue(&mut cursor, &stack_layout);
                    },
                    Arm64Instr::PseudoRet(_) => {
                        b.abi.generate_epilogue(&mut cursor, &stack_layout, is_main, exe);
                    },
                    Arm64Instr::PseudoLoadStack { size, is_signed, ref dest, location } => {
                        let dest = dest.clone();
                        b.abi.generate_stack_load(&mut cursor, &stack_layout, size, is_signed, dest, location);
                    },
                    Arm64Instr::PseudoStoreStack { size, src, location } => {
                        b.abi.generate_stack_store(&mut cursor, &stack_layout, size, src, location);
                    },
                    _ => {},
                }
            }
        }

        if self.output_lir {
            println!("{}\n", self.display_lir_function(&b.func));
        }
    }

    pub fn build_lir(&self, mir_func: &mir::Function, is_main: bool, exe: &mut dyn Exe) -> Function<Arm64Instr> {
        let mut b = Builder::new(mir_func, self.os);
        self.build_arm64_lir(&mut b, is_main, exe);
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
        let width = width.into();
        if reg == Arm64Reg::SP {
            match width.into() {
                RegisterWidth::W32 => write!(f, "wsp")?,
                RegisterWidth::W64 => write!(f, "sp")?,
            }
        } else if reg == Arm64Reg::ZERO {
            match width.into() {
                RegisterWidth::W32 => write!(f, "wzr")?,
                RegisterWidth::W64 => write!(f, "xzr")?,
            }
        } else if reg == Arm64Reg::FP && matches!(width, RegisterWidth::W64) {
            write!(f, "fp")?;
        } else if reg == Arm64Reg::LR && matches!(width, RegisterWidth::W64) {
            write!(f, "lr")?;
        } else {
            match reg.class {
                RegisterClass::Int => match width {
                    RegisterWidth::W32 => write!(f, "w{}", reg.num)?,
                    RegisterWidth::W64 => write!(f, "x{}", reg.num)?,
                },
                RegisterClass::Float => match width {
                    RegisterWidth::W32 => write!(f, "s{}", reg.num)?,
                    RegisterWidth::W64 => write!(f, "d{}", reg.num)?,
                },
            }
        }
        Ok(())
    }

    #[display_adapter]
    fn display_arm64_lir_reg_pair(&self, func: &Function<Arm64Instr>, reg: Register, phys_reg: PhysicalRegister, width: impl Into<RegisterWidth> + Copy + 'display_adapter_lifetime, f: &mut Formatter) {
        if reg == Register::Physical(phys_reg) {
            write!(
                f,
                "{}",
                self.display_arm64_lir_register(func, reg, width),
            )
        } else {
            write!(
                f,
                "{} [in {}]",
                self.display_arm64_lir_register(func, reg, width),
                self.display_arm64_lir_phys_register(func, phys_reg, width),
            )
        }
    }

    #[display_adapter]
    pub fn display_arm64_lir_arg_operand(&self, func: &Function<Arm64Instr>, assignment: &ParamOperand, width: impl Into<RegisterWidth> + Copy + 'display_adapter_lifetime, f: &mut Formatter) {
        write!(f, "{}", self.display_arm64_lir_reg_pair(func, assignment.dest.reg(), assignment.src, width))
    }

    #[display_adapter]
    pub fn display_arm64_lir_ret_operand(&self, func: &Function<Arm64Instr>, assignment: &RetOperand, width: impl Into<RegisterWidth> + Copy + 'display_adapter_lifetime, f: &mut Formatter) {
        write!(f, "{}", self.display_arm64_lir_reg_pair(func, assignment.src.reg(), assignment.dest, width))
    }

    #[display_adapter]
    pub fn display_arm64_lir_call_arg_operand(&self, func: &Function<Arm64Instr>, assignment: &CallArgumentOperand, width: impl Into<RegisterWidth> + Copy + 'display_adapter_lifetime, f: &mut Formatter) {
        write!(f, "{}", self.display_arm64_lir_reg_pair(func, assignment.src.reg(), assignment.dest, width))
    }

    #[display_adapter]
    pub fn display_arm64_lir_call_ret_value_operand(&self, func: &Function<Arm64Instr>, assignment: &CallReturnValueOperand, width: impl Into<RegisterWidth> + Copy + 'display_adapter_lifetime, f: &mut Formatter) {
        write!(f, "{}", self.display_arm64_lir_reg_pair(func, assignment.dest.reg(), assignment.src, width))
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
    pub fn display_arm64_lir_stack_location(&self, location: StackLocation, f: &mut Formatter) {
        match location {
            StackLocation::FrameSlot { slot, offset } => {
                write!(f, "%ss{}", slot.index())?;
                if offset != 0 {
                    write!(f, " + #{}", offset)?;
                }
            },
            StackLocation::ParamSlot { offset } => {
                write!(f, "caller-params + {}", offset)?;
            },
        }
        Ok(())
    }

    #[display_adapter]
    pub fn display_arm64_lir_call_arg_and_ret_value_operands(&self, func: &Function<Arm64Instr>, arg_operands: &[CallArgumentOperand], ret_value_operands: &[CallReturnValueOperand], f: &mut Formatter) {
        if !arg_operands.is_empty() {
            write!(f, "args: ")?;
            if arg_operands.len() == 1 {
                write!(f, "{}", self.display_arm64_lir_call_arg_operand(func, &arg_operands[0], RegisterWidth::W64))?;
            } else {
                write!(f, " {{ ")?;
                let mut first = true;
                for arg_operand in arg_operands {
                    if !first {
                        write!(f, ", ")?;
                    } else {
                        first = false;
                    }

                    write!(f, "{}", self.display_arm64_lir_call_arg_operand(func, arg_operand, RegisterWidth::W64))?;
                }
                write!(f, " }}")?;
            }
            if !ret_value_operands.is_empty() {
                write!(f, ", ")?;
            }
        }

        if !ret_value_operands.is_empty() {
            write!(f, "result: {{ ")?;
            let mut first = true;
            for operand in ret_value_operands {
                if !first {
                    write!(f, ", ")?;
                } else {
                    first = false;
                }

                write!(f, "{}", self.display_arm64_lir_call_ret_value_operand(func, operand, RegisterWidth::W64))?;
            }
            write!(f, " }}")?;
        }

        Ok(())
    }

    #[display_adapter]
    pub fn display_arm64_lir_instr(&self, func: &Function<Arm64Instr>, instr_id: InstrId, f: &mut Formatter) {
        match func.instrs[instr_id] {
            Arm64Instr::PseudoParams(ref params) => {
                write!(f, "@params")?;
                if !params.is_empty() {
                    write!(f, " {{ ")?;
                    let mut first = true;
                    for param in params {
                        if !first {
                            write!(f, ", ")?;
                        } else {
                            first = false;
                        }

                        write!(f, "{}", self.display_arm64_lir_arg_operand(func, param, RegisterWidth::W64))?;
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
            Arm64Instr::PseudoDuskCall { callee, ref arg_operands, ref ret_value_operands } => {
                write!(f, "@call %dusk_func{}({})", callee.index(), self.display_arm64_lir_call_arg_and_ret_value_operands(func, arg_operands, ret_value_operands))?;
            },
            Arm64Instr::PseudoSysCall { immediate, ref arg_operands, ref ret_value_operands } => {
                write!(f, "@svc #{} ({})", immediate, self.display_arm64_lir_call_arg_and_ret_value_operands(func, arg_operands, ret_value_operands))?;
            },
            Arm64Instr::PseudoMovImmediate32 { ref dest, immediate } => write!(f, "@mov32 {}, #{}", self.display_arm64_lir_register(func, dest.reg(), IntWidth::W32), immediate)?,
            Arm64Instr::PseudoMovImmediate64 { ref dest, immediate } => write!(f, "@mov64 {}, #{}", self.display_arm64_lir_register(func, dest.reg(), IntWidth::W64), immediate)?,
            Arm64Instr::PseudoLoadStack { size, is_signed, ref dest, location } => {
                let s = if is_signed {
                    "s"
                } else {
                    ""
                };
                write!(f, "@ldr{}{} {}, [sp, {}]", s, size.bit_width(), self.display_arm64_lir_register(func, dest.reg(), IntWidth::W64), self.display_arm64_lir_stack_location(location))?;
            },
            Arm64Instr::PseudoStoreStack { size, src, location } => {
                write!(f, "@str{} {}, [sp, {}]", size.bit_width(), self.display_arm64_lir_register(func, src.reg(), size.int_width()), self.display_arm64_lir_stack_location(location))?;
            },
            Arm64Instr::PseudoFormFixupAddress { ref dest, target } => {
                // TODO: display useful information about fixup targets (i.e. name of an external symbol, contents of a C string, etc.), instead of just the target ID.
                write!(f, "@form_fixup_address {}, %fixup_target{}", self.display_arm64_lir_register(func, dest.reg(), IntWidth::W64), target.index())?;
            },

            Arm64Instr::Blr { location } => write!(f, "blr {}", self.display_arm64_lir_register(func, location.reg(), IntWidth::W64))?,
            Arm64Instr::Ret { ret_location } => write!(f, "ret {}", self.display_arm64_lir_register(func, ret_location.reg(), IntWidth::W64))?,

            Arm64Instr::MovK { src, ref dest, immediate, shift, width } => write!(f, "{}", self.display_arm64_lir_mov_instr_with_src(func, src, dest, width, immediate.into(), shift, 'k'))?,
            Arm64Instr::MovZ { ref dest, immediate, shift, width } => write!(f, "{}", self.display_arm64_lir_mov_instr(func, dest, width, immediate.into(), shift, 'z'))?,
            Arm64Instr::MovN { ref dest, immediate, shift, width } => write!(f, "{}", self.display_arm64_lir_mov_instr(func, dest, width, immediate.into(), shift, 'n'))?,

            Arm64Instr::Mov { width, src, ref dest } => {
                write!(f, "mov {}, {}", self.display_arm64_lir_register(func, dest.reg(), width), self.display_arm64_lir_register(func, src.reg(), width))?;
            },
            Arm64Instr::SubImmediate { width, src, ref dest, immediate, l_shift_immediate_by_12 } => {
                write!(f, "sub {}, {}, #{}", self.display_arm64_lir_register(func, dest.reg(), width), self.display_arm64_lir_register(func, src.reg(), width), immediate)?;
                if l_shift_immediate_by_12 {
                    write!(f, ", lsl #12")?;
                }
            },
            Arm64Instr::AddImmediate { width, src, ref dest, immediate, l_shift_immediate_by_12 } => {
                write!(f, "add {}, {}, #{}", self.display_arm64_lir_register(func, dest.reg(), width), self.display_arm64_lir_register(func, src.reg(), width), immediate)?;
                if l_shift_immediate_by_12 {
                    write!(f, ", lsl #12")?;
                }
            },
            Arm64Instr::Ldr { ref dest, location, offset } => {
                let name_suffix = match offset.size() {
                    DataSize::Bits8 => "b",
                    DataSize::Bits16 => "h",
                    DataSize::Bits32 | DataSize::Bits64 => "",
                };
                write!(f, "ldr{} {}, [{}, #{}]", name_suffix, self.display_arm64_lir_register(func, dest.reg(), offset.size().int_width()), self.display_arm64_lir_register(func, location.reg(), IntWidth::W64), offset.offset())?;
            },
            Arm64Instr::Ldrs { dest_width, ref dest, location, offset } => {
                let name_suffix = match offset.size() {
                    DataSize::Bits8 => "sb",
                    DataSize::Bits16 => "sh",
                    DataSize::Bits32 => "sw",
                    DataSize::Bits64 => "",
                };
                write!(f, "ldr{} {}, [{}, #{}]", name_suffix, self.display_arm64_lir_register(func, dest.reg(), dest_width), self.display_arm64_lir_register(func, location.reg(), IntWidth::W64), offset.offset())?;
            },
            Arm64Instr::Str { src, location, offset } => {
                let name_suffix = match offset.size() {
                    DataSize::Bits8 => "b",
                    DataSize::Bits16 => "h",
                    DataSize::Bits32 | DataSize::Bits64 => "",
                };
                write!(f, "str{} {}, [{}, #{}]", name_suffix, self.display_arm64_lir_register(func, src.reg(), offset.size().int_width()), self.display_arm64_lir_register(func, location.reg(), IntWidth::W64), offset.offset())?;
            },
            Arm64Instr::Stp { src1, src2, location, offset, addressing_mode } => {
                write!(f, "stp {}, {}, ", self.display_arm64_lir_register(func, src1.reg(), offset.width), self.display_arm64_lir_register(func, src2.reg(), offset.width))?;
                match addressing_mode {
                    PairAddressingMode::PostIndex => write!(f, "[{}], #{}", self.display_arm64_lir_register(func, location.reg(), IntWidth::W64), offset.offset())?,
                    PairAddressingMode::PreIndex => write!(f, "[{}, #{}]!", self.display_arm64_lir_register(func, location.reg(), IntWidth::W64), offset.offset())?,
                    PairAddressingMode::SignedOffset => write!(f, "[{}, #{}]", self.display_arm64_lir_register(func, location.reg(), IntWidth::W64), offset.offset())?,
                }
            },
            Arm64Instr::Ldp { ref dest1, ref dest2, location, offset, addressing_mode } => {
                write!(f, "ldp {}, {}, ", self.display_arm64_lir_register(func, dest1.reg(), offset.width), self.display_arm64_lir_register(func, dest2.reg(), offset.width))?;
                match addressing_mode {
                    PairAddressingMode::PostIndex => write!(f, "[{}], #{}", self.display_arm64_lir_register(func, location.reg(), IntWidth::W64), offset.offset())?,
                    PairAddressingMode::PreIndex => write!(f, "[{}, #{}]!", self.display_arm64_lir_register(func, location.reg(), IntWidth::W64), offset.offset())?,
                    PairAddressingMode::SignedOffset => write!(f, "[{}, #{}]", self.display_arm64_lir_register(func, location.reg(), IntWidth::W64), offset.offset())?,
                }
            },
            Arm64Instr::Nop => write!(f, "nop")?,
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
