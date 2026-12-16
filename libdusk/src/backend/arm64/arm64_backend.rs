use arbitrary_int::u12;

use crate::backend::Backend;
use crate::backend::arm64::*;
use crate::driver::Driver;
use crate::index_vec::IndexVec;
use crate::lir;
use crate::lir::Function;
use crate::lir::arm64::IntWidth;
use crate::lir::arm64::PairAccessOffsetImmediate;
use crate::lir::arm64::Arm64Instr;
use crate::lir::arm64::RetOperand;
use crate::lir::cursor::Cursor as _;
use crate::lir::func::LirInstr;
use crate::lir::func::FrameSlotId;
use crate::mir::FuncId;
use crate::linker::exe::*;
use crate::target::{Arch, OperatingSystem};

pub struct Arm64Backend;

impl Arm64Backend {
    pub fn new() -> Self {
        Self
    }
}

impl Backend for Arm64Backend {
    type Instr = Arm64Instr;

    fn arch(&self) -> Arch {
        Arch::Arm64
    }

    fn lower_func(&self, d: &Driver, func_index: FuncId, is_main: bool, exe: &mut dyn Exe) -> Function<Arm64Instr> {
        d.build_lir(d.mir.functions[func_index].get().unwrap(), is_main, exe)
    }

    fn generate_func(&self, d: &Driver, func_index: ExeFuncId, func: &crate::lir::Function<Self::Instr>, is_main: bool, exe: &mut dyn Exe) {
        let mut code = Arm64Encoder::new();

        assert_eq!(func.make_cursor().blocks_iter().count(), 1);

        let mut cursor = func.make_cursor();
        cursor.goto_top(func.entry_block().unwrap());
        while let Some(instr) = cursor.next_instr() {
            match func.instrs[instr] {
                Arm64Instr::PseudoDuskCall { callee, .. } => {
                    let fixup = exe.use_dusk_func(callee);
                    // TODO: use bl with an immediate PC offset when possible
                    code.load_fixed_up_address(Reg::R9, fixup);
                    code.blr(Reg::R9);
                },
                Arm64Instr::PseudoSysCall { immediate, .. } => {
                    code.svc(immediate);
                },
                Arm64Instr::PseudoFormFixupAddress { ref dest, target } => {
                    let dest: Reg = dest.try_into().unwrap();
                    code.load_fixed_up_address(dest, target);
                },
                Arm64Instr::Blr { location } => {
                    let location: Reg = location.try_into().unwrap();
                    code.blr(location);
                },
                Arm64Instr::Ret { ret_location } => {
                    code.ret(ret_location.try_into().unwrap());
                },
                Arm64Instr::Nop => code.nop(),
                Arm64Instr::Mov { width, src, ref dest } => {
                    let src: RegOrSp = src.try_into().unwrap();
                    match width {
                        lir::arm64::IntWidth::W32 => code.mov32(dest.try_into().unwrap(), src),
                        lir::arm64::IntWidth::W64 => code.mov64(dest.try_into().unwrap(), src),
                    }
                },
                Arm64Instr::MovK { width, immediate, shift, src, ref dest } => {
                    debug_assert_eq!(src.reg(), dest.reg());
                    match width {
                        lir::arm64::IntWidth::W32 => code.movk32(dest.try_into().unwrap(), immediate, shift),
                        lir::arm64::IntWidth::W64 => code.movk64(dest.try_into().unwrap(), immediate, shift),
                    }
                },
                Arm64Instr::MovZ { width, immediate, shift, ref dest } => {
                    match width {
                        lir::arm64::IntWidth::W32 => code.movz32(dest.try_into().unwrap(), immediate, shift),
                        lir::arm64::IntWidth::W64 => code.movz64(dest.try_into().unwrap(), immediate, shift),
                    }
                },
                Arm64Instr::MovN { width, immediate, shift, ref dest } => {
                    match width {
                        lir::arm64::IntWidth::W32 => code.movn32(dest.try_into().unwrap(), immediate, shift),
                        lir::arm64::IntWidth::W64 => code.movn64(dest.try_into().unwrap(), immediate, shift),
                    }
                },
                Arm64Instr::SubImmediate { width, ref dest, src, immediate, l_shift_immediate_by_12 } => {
                    let dest: RegOrSp = dest.try_into().unwrap();
                    let src: RegOrSp = src.try_into().unwrap();
                    match width {
                        lir::arm64::IntWidth::W32 => code.sub32_imm(l_shift_immediate_by_12, dest, src, immediate),
                        lir::arm64::IntWidth::W64 => code.sub64_imm(l_shift_immediate_by_12, dest, src, immediate),
                    }
                },
                Arm64Instr::AddImmediate { width, ref dest, src, immediate, l_shift_immediate_by_12 } => {
                    let dest: RegOrSp = dest.try_into().unwrap();
                    let src: RegOrSp = src.try_into().unwrap();
                    match width {
                        lir::arm64::IntWidth::W32 => code.add32_imm(l_shift_immediate_by_12, dest, src, immediate),
                        lir::arm64::IntWidth::W64 => code.add64_imm(l_shift_immediate_by_12, dest, src, immediate),
                    }
                },
                Arm64Instr::Stp { src1, src2, location, offset, addressing_mode } => {
                    let src1 = src1.try_into().unwrap();
                    let src2 = src2.try_into().unwrap();
                    let location: RegOrSp = location.try_into().unwrap();
                    code.stp(addressing_mode.into(), src1, src2, location, offset);
                },
                Arm64Instr::Ldp { ref dest1, ref dest2, location, offset, addressing_mode } => {
                    let dest1 = dest1.try_into().unwrap();
                    let dest2 = dest2.try_into().unwrap();
                    let location: RegOrSp = location.try_into().unwrap();
                    code.ldp(addressing_mode.into(), dest1, dest2, location, offset);
                },
                Arm64Instr::Ldr { ref dest, location, offset } => {
                    let dest: RegOrZero = dest.try_into().unwrap();
                    let location: RegOrSp = location.try_into().unwrap();
                    code.ldr(dest, location, offset);
                },
                Arm64Instr::Ldrs { dest_width, ref dest, location, offset } => {
                    let dest: RegOrZero = dest.try_into().unwrap();
                    let location: RegOrSp = location.try_into().unwrap();
                    code.ldrs(dest_width, dest, location, offset);
                },
                Arm64Instr::Str { src, location, offset } => {
                    let src: RegOrZero = src.try_into().unwrap();
                    let location: RegOrSp = location.try_into().unwrap();
                    code.str(src, location, offset);
                },
                Arm64Instr::PseudoMovImmediate32 { .. } | Arm64Instr::PseudoMovImmediate64 { .. }
                    | Arm64Instr::PseudoParams { .. } | Arm64Instr::PseudoLoadStack { .. }
                    | Arm64Instr::PseudoStoreStack { .. } | Arm64Instr::PseudoRet(_) => unreachable!("internal compiler error: this pseudo-instruction should have been replaced"),
            }
        }

        exe.add_func_code(func_index, Box::new(code));
    }
}

// impl AnyBackend for Arm64Backend {
//     fn arch(&self) -> Arch {
//         Arch::Arm64
//     }

//     fn compile_func(&self, d: &Driver, func_index: FuncId, is_main: bool, exe: &mut dyn Exe) {
//         let func = d.mir.functions[func_index].get().unwrap();
//         assert_eq!(func.make_cursor().blocks_iter().count(), 1);
//         assert_eq!(func.num_parameters(), 0);

//         match d.os {
//             OperatingSystem::MacOS => {
//                 let frame_size = 16;
//                 code.stp64(PairAddressMode::SignedOffset, Reg::FP, Reg::LR, Reg::SP, -16);
//                 code.sub64_imm(false, Reg::SP, Reg::SP, frame_size);
//                 let exe = exe.as_objc_exe().expect("Objective-C features unimplemented for current executable format, but are required on macOS");
//                 let mut cursor = func.make_cursor();
//                 cursor.goto_top(func.entry_block);
//                 while let Some(instr) = cursor.next_instr() {
//                     match &func.instrs[instr].kind {
//                         InstrKind::Const(konst) => {
//                             match konst {
//                                 &Const::Str { id, .. } => {
//                                     let libobjc = exe.import_dynamic_library("libobjc");
//                                     let objc_msg_send = exe.import_symbol(libobjc, "_objc_msgSend".to_string());
//                                     let objc_msg_send = exe.use_imported_symbol(objc_msg_send);
//                                     code.load_fixed_up_address(Reg::R16, objc_msg_send);

//                                     let cfstring = exe.use_constant_nsstring(&d.mir.strings[id]);
//                                     code.load_fixed_up_address(Reg::R0, cfstring);

//                                     let string_by_appending_string = exe.use_objc_selector(c"stringByAppendingString:");
//                                     code.load_fixed_up_address(Reg::R1, string_by_appending_string);

//                                     let cfstring_to_append = exe.use_constant_nsstring(c" LOLOLOLOLOLOL YOU'VE BEEN Appended To");
//                                     code.load_fixed_up_address(Reg::R2, cfstring_to_append);

//                                     code.blr(Reg::R16);

//                                     // TODO: move string to stack, also maybe don't append another string to the end.
//                                 },
//                                 _ => todo!("{}", d.display_const(konst)),
//                             }
//                         },
//                         InstrKind::Call(call) => match *call {
//                             CallKind::LegacyIntrinsic { intr, .. } => {
//                                 match intr {
//                                     LegacyIntrinsic::Print => {
//                                         let foundation = exe.import_framework("Foundation");
//                                         let puts = exe.import_symbol(foundation, "_NSLog".to_string());
//                                         let puts = exe.use_imported_symbol(puts);
//                                         code.load_fixed_up_address(Reg::R16, puts);

//                                         // TODO: make sure argument is in x0 (currently assumed because of how string literals are implemented)
//                                         code.blr(Reg::R16);
//                                     },
//                                     _ => todo!("{}", d.display_mir_call(func, call)),
//                                 }
//                             },
//                             _ => todo!("{}", d.display_mir_call(func, call)),
//                         },
//                         _ => todo!("{}", d.display_mir_instr(func, instr)),
//                     }
//                 }

//                 let terminator = cursor.terminator().unwrap();
//                 match *terminator {
//                     TerminatorKind::Ret(value) => {
//                         let ret_void = matches!(func.values[value].kind, ValueKind::Void);
//                         // If this is the main function, we should return 0 despite the high-level return type being `void`.
//                         if is_main {
//                             assert!(ret_void);
//                             // TODO: this should actually be a 32-bit move, if we supported that. Not that it matters in this case.
//                             code.movz64(Reg::R0, 0, 0);
//                         } else {
//                             todo!();
//                         }
//                     },
//                     _ => todo!("{}", d.display_mir_terminator(func, terminator)),
//                 }
//                 code.add64_imm(false, Reg::SP, Reg::SP, frame_size);
//                 code.ldp64(PairAddressMode::SignedOffset, Reg::FP, Reg::LR, Reg::SP, -16);
//                 code.ret(Reg::LR);
//             },
//             OperatingSystem::Windows => {
//                 let kernel32 = exe.import_dynamic_library("KERNEL32.dll");
//                 let get_std_handle = exe.import_symbol(kernel32, "GetStdHandle".to_string());
//                 let write_console = exe.import_symbol(kernel32, "WriteConsoleA".to_string());
//                 let exit_process = exe.import_symbol(kernel32, "ExitProcess".to_string());
//                 let lstrlen = exe.import_symbol(kernel32, "lstrlenA".to_string());

//                 let frame_size = 16;
//                 code.stp64(PairAddressMode::SignedOffset, Reg::FP, Reg::LR, Reg::SP, -frame_size);
//                 code.mov64(Reg::FP, Reg::SP);
//                 let mut cursor = func.make_cursor();
//                 cursor.goto_top(func.entry_block);
//                 while let Some(instr) = cursor.next_instr() {
//                     match &func.instrs[instr].kind {
//                         InstrKind::Const(konst) => {
//                             match konst {
//                                 &Const::Str { id, .. } => {
//                                     code.load_fixed_up_address(Reg::R0, exe.use_cstring(&d.mir.strings[id]));
//                                 },
//                                 _ => todo!("{}", d.display_const(konst)),
//                             }
//                         },
//                         InstrKind::Call(call) => match *call {
//                             CallKind::LegacyIntrinsic { intr, .. } => {
//                                 match intr {
//                                     LegacyIntrinsic::Print => {
//                                         // Store string address in x19 (assuming it's already in x0 for now, which is obviously dumb)
//                                         code.mov64(Reg::R19, Reg::R0);

//                                         // Store stdout handle in x20
//                                         // TODO: implement whatever instruction "mov w0, -11" expands to.
//                                         code.macro_mov64_abs(Reg::R0, -11i64 as u64);
//                                         code.load_fixed_up_address(Reg::R16, exe.use_imported_symbol(get_std_handle));
//                                         code.blr(Reg::R16);
//                                         code.mov64(Reg::R20, Reg::R0);

//                                         // Store string length in w21
//                                         code.mov64(Reg::R0, Reg::R19);
//                                         code.load_fixed_up_address(Reg::R16, exe.use_imported_symbol(lstrlen));
//                                         code.blr(Reg::R16);
//                                         code.mov32(Reg::R21, Reg::R0);

//                                         // Call WriteConsoleA
//                                         code.movk64(Reg::R4, 0, 0);
//                                         code.movk64(Reg::R3, 0, 0);
//                                         code.mov32(Reg::R2, Reg::R21);
//                                         code.mov64(Reg::R1, Reg::R19);
//                                         code.mov64(Reg::R0, Reg::R20);
//                                         code.load_fixed_up_address(Reg::R16, exe.use_imported_symbol(write_console));
//                                         code.blr(Reg::R16);
//                                     },
//                                     _ => todo!("{}", d.display_mir_call(func, call)),
//                                 }
//                             },
//                             _ => todo!("{}", d.display_mir_call(func, call)),
//                         },
//                         _ => todo!("{}", d.display_mir_instr(func, instr)),
//                     }
//                 }
//                 let terminator = cursor.terminator().unwrap();
//                 match *terminator {
//                     TerminatorKind::Ret(value) => {
//                         let ret_void = matches!(func.values[value].kind, ValueKind::Void);
//                         // If this is the main function, we should call ExitProcess.
//                         if is_main {
//                             assert!(ret_void);
//                             // TODO: this should actually be a 32-bit move, if we supported that. Not that it matters in this case.
//                             code.movz64(Reg::R0, 0, 0);
//                             code.load_fixed_up_address(Reg::R16, exe.use_imported_symbol(exit_process));
//                             code.blr(Reg::R16);
//                         } else {
//                             todo!();
//                         }
//                     },
//                     _ => todo!("{}", d.display_mir_terminator(func, terminator)),
//                 }
//                 code.ldp64(PairAddressMode::SignedOffset, Reg::FP, Reg::LR, Reg::SP, frame_size);
//                 code.ret(Reg::LR);
//             },
//             OperatingSystem::Linux => {
//                 code.stp64(PairAddressMode::PreIndex, Reg::R29, Reg::R30, Reg::SP, -16);
//                 code.mov64(Reg::R29, Reg::SP);

//                 let mut cursor = func.make_cursor();
//                 cursor.goto_top(func.entry_block);
//                 while let Some(instr) = cursor.next_instr() {
//                     match &func.instrs[instr].kind {
//                         InstrKind::Const(konst) => {
//                             match konst {
//                                 &Const::Str { id, .. } => {
//                                     code.load_fixed_up_address(Reg::R0, exe.use_cstring(&d.mir.strings[id]));
//                                 },
//                                 _ => todo!("{}", d.display_const(konst)),
//                             }
//                         },
//                         InstrKind::Call(call) => match *call {
//                             CallKind::LegacyIntrinsic { intr, .. } => {
//                                 match intr {
//                                     LegacyIntrinsic::Print => {
//                                         // String address (assuming it's already in x0 for now, which is obviously dumb)
//                                         code.mov64(Reg::R1, Reg::R0);

//                                         // stdout fd
//                                         code.movz64(Reg::R0, 1, 0);

//                                         // string length
//                                         // TODO: don't hardcode this! (obviously)
//                                         code.movz64(Reg::R2, 14, 0);

//                                         // syscall number
//                                         code.movz64(Reg::R8, 0x40, 0);

//                                         // syscall
//                                         code.svc(0);
//                                     },
//                                     _ => todo!("{}", d.display_mir_call(func, call)),
//                                 }
//                             },
//                             _ => todo!("{}", d.display_mir_call(func, call)),
//                         }

//                         _ => todo!("{}", d.display_mir_instr(func, instr)),
//                     }
//                 }
//                 let terminator = cursor.terminator().unwrap();
//                 match *terminator {
//                     TerminatorKind::Ret(value) => {
//                         let ret_void = matches!(func.values[value].kind, ValueKind::Void);
//                         // If this is the main function, we should call exit().
//                         if is_main {
//                             assert!(ret_void);
//                             // exit code
//                             code.movz64(Reg::R0, 7, 0);
//                             // syscall number
//                             code.movz64(Reg::R8, 93, 0);
//                             // syscall
//                             code.svc(0);
//                             code.nop();
//                         } else {
//                             todo!();
//                         }
//                     },
//                     _ => todo!("{}", d.display_mir_terminator(func, terminator)),
//                 }
//                 code.ldp64(PairAddressMode::PostIndex, Reg::R29, Reg::R30, Reg::SP, 16);
//                 code.ret(Reg::LR);
//             },
//             OperatingSystem::Android => todo!(),
//         }

//         exe.add_code_blob(Box::new(code));
//     }
// }
