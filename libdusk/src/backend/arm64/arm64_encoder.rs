use arbitrary_int::traits::Integer;
use arbitrary_int::u12;
#[cfg(target_arch="aarch64")]
use libc::{pthread_jit_write_protect_np, c_void, size_t};

use crate::backend::{CodeBlob, Indirection};
use crate::linker::exe::{Fixup, FixupLocationId};
use crate::lir::arm64::{Arm64Reg, DataSize};
use crate::lir::func::{PhysicalRegister, RegisterClass};
use crate::util::narrow;

#[cfg(target_arch="aarch64")]
#[link(name="c")]
unsafe extern "C" {
    fn sys_icache_invalidate(start: *mut c_void, len: size_t);
}

pub struct Arm64Fixup {
    pub fixup: Fixup,
    pub dest: Reg,
}

impl std::ops::Deref for Arm64Fixup {
    type Target = Fixup;

    fn deref(&self) -> &Self::Target {
        &self.fixup
    }
}

#[derive(Default)]
pub struct Arm64Encoder {
    data: Vec<u8>,
    pub fixups: Vec<Arm64Fixup>,
}

#[repr(u32)]
#[allow(unused)]
#[derive(Copy, Clone)]
pub enum Reg {
    R0, R1, R2, R3, R4, R5, R6, R7, R8, R9, R10, R11, R12, R13, R14, R15,
    R16, R17, R18, R19, R20, R21, R22, R23, R24, R25, R26, R27, R28, R29, R30,
}

#[derive(Debug)]
pub enum RegisterConversionError {
    WrongClass,
    OutOfRange,
}

const GPR_TABLE: [Reg; 31] = [
    Reg::R0, Reg::R1, Reg::R2, Reg::R3, Reg::R4, Reg::R5, Reg::R6, Reg::R7, Reg::R8, Reg::R9, Reg::R10, Reg::R11, Reg::R12, Reg::R13, Reg::R14, Reg::R15,
    Reg::R16, Reg::R17, Reg::R18, Reg::R19, Reg::R20, Reg::R21, Reg::R22, Reg::R23, Reg::R24, Reg::R25, Reg::R26, Reg::R27, Reg::R28, Reg::R29, Reg::R30,
];

impl TryFrom<PhysicalRegister> for Reg {
    type Error = RegisterConversionError;

    fn try_from(value: PhysicalRegister) -> Result<Self, Self::Error> {
        if !matches!(value.class, RegisterClass::Int) {
            return Err(RegisterConversionError::WrongClass);
        }

        if value.num >= GPR_TABLE.len() {
            return Err(RegisterConversionError::OutOfRange);
        }

        Ok(GPR_TABLE[value.num])
    }
}

impl TryFrom<PhysicalRegister> for RegOrSp {
    type Error = RegisterConversionError;

    fn try_from(value: PhysicalRegister) -> Result<Self, Self::Error> {
        if value == Arm64Reg::SP {
            Ok(Reg::SP)
        } else {
            let gpr: Reg = value.try_into()?;
            Ok(gpr.into())
        }
    }
}

impl TryFrom<PhysicalRegister> for RegOrZero {
    type Error = RegisterConversionError;

    fn try_from(value: PhysicalRegister) -> Result<Self, Self::Error> {
        if value == Arm64Reg::ZERO {
            Ok(Reg::ZERO)
        } else {
            let gpr: Reg = value.try_into()?;
            Ok(gpr.into())
        }
    }
}

#[allow(unused)]
impl Reg {
    pub const ZERO: RegOrZero = RegOrZero::Zero;
    pub const SP: RegOrSp = RegOrSp::Sp;
    pub const FP: Reg = Reg::R29;
    pub const LR: Reg = Reg::R30;
}

pub enum RegOrZero {
    Reg(Reg),
    Zero,
}

pub enum RegOrSp {
    Reg(Reg),
    Sp,
}


impl From<Reg> for RegOrZero {
    fn from(value: Reg) -> Self {
        Self::Reg(value)
    }
}

impl From<Reg> for RegOrSp {
    fn from(value: Reg) -> Self {
        Self::Reg(value)
    }
}

trait Register {
    fn encoding(self) -> u32;
}

impl Register for Reg {
    fn encoding(self) -> u32 {
        self as u32
    }
}

impl Register for RegOrZero {
    fn encoding(self) -> u32 {
        match self {
            RegOrZero::Reg(reg) => reg.encoding(),
            RegOrZero::Zero => 31,
        }
    }
}

impl Register for RegOrSp {
    fn encoding(self) -> u32 {
        match self {
            RegOrSp::Reg(reg) => reg.encoding(),
            RegOrSp::Sp => 31,
        }
    }
}

pub struct InstrEncoder {
    val: u32,
    valid_bits: usize,
}

impl InstrEncoder {
    fn new() -> Self {
        Self {
            val: 0,
            valid_bits: 0,
        }
    }

    fn push_value_of_size(&mut self, value: u32, bits: usize) {
        assert!(value <= ((1u64 << bits) - 1) as u32);
        self.push_value_of_size_unchecked_range(value, bits);
    }

    fn push_value_of_size_unchecked_range(&mut self, value: u32, bits: usize) {
        assert!(self.valid_bits + bits <= 32);
        self.val |= value << (32 - self.valid_bits - bits);
        self.valid_bits += bits;
    }

    fn push_reg(&mut self, reg: impl Register) {
        self.push_value_of_size(reg.encoding(), 5);
    }

    fn get_instr(self) -> u32 {
        assert_eq!(self.valid_bits, 32);
        let val = self.val;
        std::mem::forget(self);
        val
    }

    fn push_int<T: Integer>(&mut self, value: T) {
        const { assert!(T::BITS <= 32) };
        self.push_value_of_size_unchecked_range(value.to_unsigned().as_u32(), T::BITS);
    }
}

impl Drop for InstrEncoder {
    fn drop(&mut self) {
        panic!("must call InstrEncoder::get_instr()")
    }
}

#[repr(u32)]
pub enum PairAddressingMode {
    /// `<STP|LDP> <Rt1>, <Rt2>, [<Rn|SP>], #<imm>`
    PostIndex = 1,
    /// `<STP|LDP> <Rt1>, <Rt2>, [<Rn|SP>{, #<imm>}]`
    SignedOffset,
    /// `<STP|LDP> <Rt1>, <Rt2>, [<Rn|SP>, #<imm>]!`
    PreIndex,
}

impl From<crate::lir::arm64::PairAddressingMode> for PairAddressingMode {
    fn from(value: crate::lir::arm64::PairAddressingMode) -> Self {
        match value {
            crate::lir::arm64::PairAddressingMode::PostIndex => PairAddressingMode::PostIndex,
            crate::lir::arm64::PairAddressingMode::SignedOffset => PairAddressingMode::SignedOffset,
            crate::lir::arm64::PairAddressingMode::PreIndex => PairAddressingMode::PreIndex,
        }
    }
}

#[allow(unused)]
impl Arm64Encoder {
    pub fn new() -> Self {
        Self::default()
    }

    pub fn get_bytes(&self) -> &[u8] {
        &self.data
    }

    pub fn push(&mut self, encoder: InstrEncoder) {
        self.data.extend(encoder.get_instr().to_le_bytes());
    }

    fn sub_imm_impl(&mut self, bits64: bool, l_shift_by_12: bool, dest: impl Into<RegOrSp>, minuend: impl Into<RegOrSp>, subtrahend: u12) {
        let mut instr = InstrEncoder::new();

        instr.push_value_of_size(bits64 as u32, 1);

        instr.push_value_of_size(0xA2, 8);
        instr.push_value_of_size(l_shift_by_12 as u32, 1);
        instr.push_int(subtrahend);
        instr.push_reg(minuend.into());
        instr.push_reg(dest.into());

        self.push(instr);
    }

    pub fn sub64_imm(&mut self, l_shift_by_12: bool, dest: impl Into<RegOrSp>, minuend: impl Into<RegOrSp>, subtrahend: u12) {
        self.sub_imm_impl(true, l_shift_by_12, dest, minuend, subtrahend);
    }

    pub fn sub32_imm(&mut self, l_shift_by_12: bool, dest: impl Into<RegOrSp>, minuend: impl Into<RegOrSp>, subtrahend: u12) {
        self.sub_imm_impl(false, l_shift_by_12, dest, minuend, subtrahend);
    }

    pub fn add64_imm(&mut self, l_shift_by_12: bool, dest: impl Into<RegOrSp>, addend1: impl Into<RegOrSp>, addend2: u12) {
        self.add_imm_impl(true, l_shift_by_12, dest.into(), addend1.into(), addend2);
    }

    pub fn add32_imm(&mut self, l_shift_by_12: bool, dest: impl Into<RegOrSp>, addend1: impl Into<RegOrSp>, addend2: u12) {
        self.add_imm_impl(false, l_shift_by_12, dest.into(), addend1.into(), addend2);
    }

    fn add_imm_impl(&mut self, bits64: bool, l_shift_by_12: bool, dest: RegOrSp, addend1: RegOrSp, addend2: u12) {
        let mut instr = InstrEncoder::new();

        instr.push_value_of_size(bits64 as u32, 1);

        instr.push_value_of_size(0x22, 8);
        instr.push_value_of_size(l_shift_by_12 as u32, 1);
        instr.push_int(addend2);
        instr.push_reg(addend1);
        instr.push_reg(dest);

        self.push(instr);
    }

    fn adr_impl(&mut self, l_shift_by_12: bool, dest: Reg, imm: i32) {
        assert!((-1048576..=1048575).contains(&imm));

        let mut instr = InstrEncoder::new();

        instr.push_value_of_size(l_shift_by_12 as u32, 1);
        instr.push_value_of_size((imm & 0b11) as u32, 2);
        instr.push_value_of_size(0x10, 5);
        instr.push_value_of_size(((imm >> 2) & 0x0007_FFFF) as u32, 19);
        instr.push_reg(dest);

        self.push(instr);
    }

    pub fn adrp(&mut self, dest: Reg, imm: i32) {
        self.adr_impl(true, dest, imm)
    }

    pub fn adr(&mut self, dest: Reg, imm: i32) {
        self.adr_impl(false, dest, imm)
    }

    fn access_pair_impl(&mut self, bits64: bool, mode: PairAddressingMode, is_load: bool, val1: Reg, val2: Reg, addr: impl Into<RegOrSp>, imm: i16) {
        let fac = 4 << (bits64 as i16);
        assert!((-64 * fac..=63 * fac).contains(&imm) && imm % fac == 0);
        let imm7 = imm / fac;

        let mut instr = InstrEncoder::new();

        // 64-bit
        instr.push_value_of_size(bits64 as u32, 1);
        instr.push_value_of_size(10, 5);
        instr.push_value_of_size(mode as u32, 3);
        instr.push_value_of_size(is_load as u32, 1);
        instr.push_value_of_size((imm7 as u16 & 0x7f) as u32, 7);
        instr.push_reg(val2);
        instr.push_reg(addr.into());
        instr.push_reg(val1);

        self.push(instr);
    }

    pub fn stp64(&mut self, mode: PairAddressingMode, src1: Reg, src2: Reg, dest_addr: impl Into<RegOrSp>, imm: i16) {
        self.access_pair_impl(true, mode, false, src1, src2, dest_addr, imm);
    }

    pub fn stp32(&mut self, mode: PairAddressingMode, src1: Reg, src2: Reg, dest_addr: impl Into<RegOrSp>, imm: i16) {
        self.access_pair_impl(false, mode, false, src1, src2, dest_addr, imm);
    }

    pub fn ldp64(&mut self, mode: PairAddressingMode, dest1: Reg, dest2: Reg, src_addr: impl Into<RegOrSp>, imm: i16) {
        self.access_pair_impl(true, mode, true, dest1, dest2, src_addr, imm);
    }

    pub fn ldp32(&mut self, mode: PairAddressingMode, dest1: Reg, dest2: Reg, src_addr: impl Into<RegOrSp>, imm: i16) {
        self.access_pair_impl(false, mode, true, dest1, dest2, src_addr, imm);
    }

    // used for str & ldr with unsigned offsets
    fn mem_access_reg_impl(&mut self, size: DataSize, opc: u32, reg: RegOrZero, addr: impl Into<RegOrSp>, imm: u16) {
        let fac = 1u32 << (size as u32);
        assert!((imm as u32).is_multiple_of(fac));
        let imm12 = imm as u32 / fac;
        assert!(imm12 <= 4095);

        assert!(opc.bit_width() <= 2, "invalid opcode");

        let mut instr = InstrEncoder::new();

        instr.push_value_of_size(size as u32, 2);
        instr.push_value_of_size(0x39, 6);
        instr.push_value_of_size(opc, 2);
        instr.push_value_of_size(imm12, 12);
        instr.push_reg(addr.into());
        instr.push_reg(reg);

        self.push(instr);
    }

    pub fn str64(&mut self, src: impl Into<RegOrZero>, dest_addr: impl Into<RegOrSp>, imm: u16) {
        self.mem_access_reg_impl(DataSize::Bits64, 0b00, src.into(), dest_addr, imm);
    }

    pub fn str32(&mut self, src: impl Into<RegOrZero>, dest_addr: impl Into<RegOrSp>, imm: u16) {
        self.mem_access_reg_impl(DataSize::Bits32, 0b00, src.into(), dest_addr, imm);
    }

    pub fn str16(&mut self, src: impl Into<RegOrZero>, dest_addr: impl Into<RegOrSp>, imm: u16) {
        self.mem_access_reg_impl(DataSize::Bits16, 0b00, src.into(), dest_addr, imm);
    }

    pub fn str8(&mut self, src: impl Into<RegOrZero>, dest_addr: impl Into<RegOrSp>, imm: u16) {
        self.mem_access_reg_impl(DataSize::Bits8, 0b00, src.into(), dest_addr, imm);
    }

    pub fn ldr64(&mut self, dest: impl Into<RegOrZero>, src_addr: impl Into<RegOrSp>, imm: u16) {
        self.mem_access_reg_impl(DataSize::Bits64, 0b01, dest.into(), src_addr, imm);
    }

    pub fn ldr32(&mut self, dest: impl Into<RegOrZero>, src_addr: impl Into<RegOrSp>, imm: u16) {
        self.mem_access_reg_impl(DataSize::Bits32, 0b01, dest.into(), src_addr, imm);
    }

    pub fn ldr16(&mut self, dest: impl Into<RegOrZero>, src_addr: impl Into<RegOrSp>, imm: u16) {
        self.mem_access_reg_impl(DataSize::Bits16, 0b01, dest.into(), src_addr, imm);
    }

    pub fn ldr8(&mut self, dest: impl Into<RegOrZero>, src_addr: impl Into<RegOrSp>, imm: u16) {
        self.mem_access_reg_impl(DataSize::Bits8, 0b01, dest.into(), src_addr, imm);
    }

    pub fn ldrs8_32(&mut self, dest: impl Into<RegOrZero>, src_addr: impl Into<RegOrSp>, imm: u16) {
        self.mem_access_reg_impl(DataSize::Bits8, 0b11, dest.into(), src_addr, imm);
    }

    pub fn ldrs8_64(&mut self, dest: impl Into<RegOrZero>, src_addr: impl Into<RegOrSp>, imm: u16) {
        self.mem_access_reg_impl(DataSize::Bits8, 0b10, dest.into(), src_addr, imm);
    }

    pub fn ldrs16_32(&mut self, dest: impl Into<RegOrZero>, src_addr: impl Into<RegOrSp>, imm: u16) {
        self.mem_access_reg_impl(DataSize::Bits16, 0b11, dest.into(), src_addr, imm);
    }

    pub fn ldrs16_64(&mut self, dest: impl Into<RegOrZero>, src_addr: impl Into<RegOrSp>, imm: u16) {
        self.mem_access_reg_impl(DataSize::Bits16, 0b10, dest.into(), src_addr, imm);
    }

    pub fn ldrs32_64(&mut self, dest: impl Into<RegOrZero>, src_addr: impl Into<RegOrSp>, imm: u16) {
        self.mem_access_reg_impl(DataSize::Bits32, 0b10, dest.into(), src_addr, imm);
    }

    fn mov_wide_impl(&mut self, bits64: bool, opcode: u32, dest: Reg, imm: u16, shift_amount: u8) {
        let num_chunks = if bits64 {
            4
        } else {
            2
        };
        assert!(shift_amount.is_multiple_of(16) && (shift_amount / 16) < num_chunks);
        assert!(opcode < 4);

        let mut instr = InstrEncoder::new();

        // 64-bit
        instr.push_value_of_size(bits64 as u32, 1);

        instr.push_value_of_size(opcode, 2);
        instr.push_value_of_size(0x25, 6);
        instr.push_value_of_size(shift_amount as u32 / 16, 2);
        instr.push_value_of_size(imm as u32, 16);
        instr.push_reg(dest);

        self.push(instr);
    }

    pub fn movz64(&mut self, dest: Reg, imm: u16, shift_amount: u8) {
        self.mov_wide_impl(true, 2, dest, imm, shift_amount);
    }

    pub fn movz32(&mut self, dest: Reg, imm: u16, shift_amount: u8) {
        self.mov_wide_impl(false, 2, dest, imm, shift_amount);
    }

    pub fn movk64(&mut self, dest: Reg, imm: u16, shift_amount: u8) {
        self.mov_wide_impl(true, 3, dest, imm, shift_amount);
    }

    pub fn movk32(&mut self, dest: Reg, imm: u16, shift_amount: u8) {
        self.mov_wide_impl(false, 3, dest, imm, shift_amount);
    }

    pub fn movn64(&mut self, dest: Reg, imm: u16, shift_amount: u8) {
        self.mov_wide_impl(true, 0, dest, imm, shift_amount);
    }

    pub fn movn32(&mut self, dest: Reg, imm: u16, shift_amount: u8) {
        self.mov_wide_impl(false, 0, dest, imm, shift_amount);
    }

    pub fn macro_mov64_abs(&mut self, dest: Reg, value: u64) {
        self.movz64(dest, (value & 0xFFFF) as u16, 0);
        self.movk64(dest, (value >> 16 & 0xFFFF) as u16, 16);
        self.movk64(dest, (value >> 32 & 0xFFFF) as u16, 32);
        self.movk64(dest, (value >> 48 & 0xFFFF) as u16, 48);
    }

    // TODO: this should also handle sp as a destination, and zero as a source.
    fn mov_reg_impl(&mut self, bits64: bool, dest: Reg, src: RegOrSp) {
        if matches!(src, RegOrSp::Sp) {
            self.add_imm_impl(bits64, false, dest.into(), src, u12::new(0u16));
        } else {
            // TODO: this instruction is actually just an alias of ORR. I should implement that instruction
            // and call the implementation here.
            // See also: https://developer.arm.com/documentation/ddi0602/2023-12/Base-Instructions/MOV--register---Move--register---an-alias-of-ORR--shifted-register--
            let mut instr = InstrEncoder::new();
            instr.push_value_of_size(bits64 as u32, 1);
            instr.push_value_of_size(0x150, 10);
            instr.push_reg(src);
            instr.push_value_of_size(0x1F, 11);
            instr.push_reg(dest);

            self.push(instr);
        }
    }

    pub fn mov64(&mut self, dest: Reg, src: impl Into<RegOrSp>) {
        self.mov_reg_impl(true, dest, src.into());
    }

    pub fn mov32(&mut self, dest: Reg, src: impl Into<RegOrSp>) {
        self.mov_reg_impl(false, dest, src.into());
    }

    pub fn bl(&mut self, offset: i32) {
        assert!((-134217728..=134217724).contains(&offset) && offset % 4 == 0);
        let imm26 = ((offset / 4) as u32) & 0x03FF_FFFF;

        let mut instr = InstrEncoder::new();
        instr.push_value_of_size(0x25, 6);

        instr.push_value_of_size(imm26, 26);

        self.push(instr);
    }

    pub fn blr(&mut self, addr: Reg) {
        let mut instr = InstrEncoder::new();

        instr.push_value_of_size(0x358FC0, 22);
        instr.push_reg(addr);
        instr.push_value_of_size(0, 5);

        self.push(instr);
    }

    pub fn svc(&mut self, imm: u16) {
        let mut instr = InstrEncoder::new();
        instr.push_value_of_size(0x6a0, 11);
        instr.push_value_of_size(imm as u32, 16);
        instr.push_value_of_size(1, 5);
        self.push(instr);
    }

    pub fn ret(&mut self, return_addr: Reg) {
        let mut instr = InstrEncoder::new();
        instr.push_value_of_size(0x35_97c0, 22);
        instr.push_reg(return_addr);
        instr.push_value_of_size(0, 5);

        self.push(instr);
    }

    pub fn nop(&mut self) {
        self.data.extend(0xd503201fu32.to_le_bytes());
    }

    /// Allocate space for `n` instructions. Returns the offset, for convenience. Useful when you need to generate
    /// instructions with unknown values that need to be filled in later.
    pub fn allocate_instructions(&mut self, n: usize) -> usize {
        let offset = self.data.len();
        self.data.extend(std::iter::repeat_n(0, n * 4));
        offset
    }

    pub fn load_fixed_up_address(&mut self, dest: Reg, id: FixupLocationId) {
        let fixup = Fixup {
            offset: self.allocate_instructions(2),
            id,
        };
        let fixup = Arm64Fixup {
            fixup,
            dest,
        };
        self.fixups.push(fixup);
    }

    #[cfg(target_arch="aarch64")]
    pub fn allocate(self) -> region::Allocation {
        let mut thunk = region::alloc(self.data.len(), region::Protection::WRITE_EXECUTE).unwrap();
        unsafe {
            pthread_jit_write_protect_np(0);
            let thunk_ptr = thunk.as_mut_ptr::<u8>();
            thunk_ptr.copy_from(self.data.as_ptr(), self.data.len());
            pthread_jit_write_protect_np(1);
            sys_icache_invalidate(thunk_ptr as *mut _, self.data.len());
        }
        thunk
    }
}

impl CodeBlob for Arm64Encoder {
    fn len(&self) -> usize {
        self.data.len()
    }

    fn perform_fixups_impl<'a>(&'a mut self, code_addr: usize, mut get_fixup_addr: Box<dyn FnMut(FixupLocationId) -> (usize, Indirection) + 'a>) -> &'a [u8] {
        for fixup in &self.fixups {
            let (fixup_addr, indirection) = get_fixup_addr(fixup.id);
            let code_addr = code_addr + fixup.offset;

            let page_mask = 0x0FFF;
            let page_offset = (fixup_addr >> 12) as i64 - (code_addr >> 12) as i64;

            let mut fixed_up_code = Arm64Encoder::new();
            fixed_up_code.adrp(fixup.dest, page_offset.try_into().unwrap());
            match indirection {
                Indirection::Direct => fixed_up_code.ldr64(fixup.dest, fixup.dest, (fixup_addr & page_mask).try_into().unwrap()),
                Indirection::Indirect => fixed_up_code.add64_imm(false, fixup.dest, fixup.dest, narrow(fixup_addr & page_mask).unwrap()),
            }
            self.data[fixup.offset..][..8].copy_from_slice(fixed_up_code.get_bytes());
        }

        &self.data
    }
}
