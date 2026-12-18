use std::{alloc, assert_matches};
use std::collections::HashMap;
use std::convert::TryInto;
use std::ffi::{CStr, CString, c_void, OsString};
use std::mem;
use std::slice;
use std::fmt::{Write, Debug};
use std::sync::{RwLock, LazyLock};
use std::borrow::Cow;
#[cfg(windows)]
use std::cmp::min;
use std::io::Write as IoWrite;

use indenter::indented;
use smallvec::SmallVec;
use paste::paste;
use num_bigint::{BigInt, Sign};
use crate::display_adapter;
use crate::index_vec::{IndexVec, range_iter};
#[allow(unused)]
use crate::util::{nearest_multiple_of_16, nearest_multiple_of_8};

use crate::interpreter::driver_rpc::DriverRpc;
use crate::target::Arch;
use crate::ast::{CompilerTestCondition, EnumId, ExternFunctionRef, ExternModId, GenericCtx, GenericParamId, LegacyIntrinsic, NewNamespaceId};
use crate::dvm::{self, Call, DirectCall, MessageKind};
use crate::mir::{BlockId, CallKind, CompilerTestCase, Const, ExternFunction, FuncId, Function, InstrId, InstrKind, JumpTarget, StaticId, TerminatorKind, VOID_VALUE, ValueId};
use crate::ty::{EnumType, FloatWidth, FunctionType, IntWidth, LegacyInternalType, QualType, StructType, Type};
use crate::internal_types::{DuskBridge, InternalField, internal_fields};

use crate::driver::{DRIVER, Driver};
use crate::mir::FunctionRef;
#[cfg(target_arch="x86_64")]
use crate::backend::x64::*;
#[cfg(target_arch="aarch64")]
use crate::backend::arm64::*;

mod driver_rpc;

pub type Result<T> = std::result::Result<T, EvalError>;

#[derive(Debug, Clone)]
pub enum InternalValue {
    Mod(NewNamespaceId),
    FunctionPointer { generic_arguments: Vec<Type>, func: FuncId },
    StrLit(CString),
    Args(Vec<CString>),
}

#[derive(Debug)]
pub enum Value {
    /// An inline value
    Inline(SmallVec<[u8; 64 / 8]>),
    /// An owned pointer to a piece of memory on the interpreter stack
    OwnedPointer(Box<[u8]>),
    UnownedPointer(UnownedPointer),
    Internal { val: InternalValue, indirection: u8 },
    Nothing,
}

#[derive(Debug, Clone, Copy)]
pub struct UnownedPointer {
    pub allocation: *const [u8],
    pub offset: usize,
}

unsafe impl Send for UnownedPointer {
}
unsafe impl Sync for UnownedPointer {
}

#[derive(Debug)]
pub enum Pointer {
    Unowned(UnownedPointer),
    Opaque(usize),
}

impl Pointer {
    pub fn as_raw_ptr(&self) -> *mut u8 {
        match *self {
            Pointer::Unowned(ptr) => ptr.allocation.cast_mut().cast(),
            Pointer::Opaque(addr) => core::ptr::with_exposed_provenance_mut(addr),
        }
    }
}

impl std::ops::Add<usize> for Pointer {
    type Output = Pointer;
    fn add(self, rhs: usize) -> Self::Output {
        match self {
            Self::Unowned(allocation) => {
                let mut ptr = allocation;
                ptr.offset += rhs;
                Self::Unowned(ptr)
            },
            Self::Opaque(addr) => Self::Opaque(addr + rhs)
        }
    }
}

impl Clone for Value {
    fn clone(&self) -> Value {
        match *self {
            Value::Inline(ref storage) => Value::Inline(storage.clone()),
            Value::OwnedPointer(ref value) => Value::UnownedPointer(UnownedPointer { allocation: &**value, offset: 0 }),
            Value::UnownedPointer(UnownedPointer { allocation, offset })  => Value::UnownedPointer(UnownedPointer { allocation, offset }),
            Value::Internal { ref val, indirection } => Value::Internal { val: val.clone(), indirection },
            Value::Nothing => Value::Nothing,
        }
    }
}

macro_rules! int_conversions {
    ($($ty_name:ty),+) => {
        impl Value {
            paste! {
                $(
                    #[allow(dead_code)]
                    fn [<as_ $ty_name>](&self) -> $ty_name {
                        $ty_name::from_le_bytes(self.as_bytes_without_driver().as_ref().try_into().unwrap())
                    }

                    #[allow(dead_code)]
                    fn [<from_ $ty_name>](val: $ty_name) -> Value {
                        Value::from_bytes(val.to_le_bytes().as_ref())
                    }
                )+
            }
        }
    }
}
int_conversions!(u8, u16, u32, u64, usize, i8, i16, i32, i64, isize);

impl Driver {
    fn eval_struct_lit(&self, strukt: &StructType, fields: impl Iterator<Item=Value> + Debug) -> Value {
        let layout = self.layout_struct(strukt);
        let mut buf = SmallVec::new();
        buf.resize(layout.size, 0);
        for (i, field) in fields.enumerate() {
            let offset = layout.field_offsets[i];
            let ty = &strukt.field_tys[i];
            let size = self.size_of(ty);
            let val = field.as_bytes(self);
            buf[offset..][..size].copy_from_slice(&val);
        }
        Value::Inline(buf)
    }
}

#[derive(Debug)]
struct Enum {
    discriminant: u32,
    payload: Value,
}

impl Value {
    pub fn as_allocation(&self) -> Pointer {
        match *self {
            Value::OwnedPointer(ref buf) => {
                Pointer::Unowned(UnownedPointer { allocation: &**buf, offset: 0 })
            },
            Value::UnownedPointer(allocation) => Pointer::Unowned(allocation),
            _ => Pointer::Opaque(self.as_usize())
        }
    }

    fn as_bytes_with_driver_maybe(&self, d: Option<&Driver>) -> Cow<'_, [u8]> {
        match *self {
            Value::Inline(ref storage) => Cow::Borrowed(storage.as_ref()),
            Value::OwnedPointer(ref ptr) => unsafe {
                let address_bits = ptr as *const Box<[u8]> as *const u8;
                Cow::Borrowed(slice::from_raw_parts(address_bits, size_of::<usize>()))
            },
            Value::UnownedPointer(UnownedPointer { allocation, offset }) => {
                let address_bits = allocation as *const u8 as usize + offset;
                Cow::Owned(address_bits.to_le_bytes().to_vec())
            },
            Value::Internal { val: InternalValue::FunctionPointer { ref generic_arguments, func }, indirection: 0 } if d.is_some() => {
                assert!(generic_arguments.is_empty());
                Cow::Owned(d.unwrap().fetch_inverse_thunk(func).as_bytes_without_driver().to_vec())
            },
            Value::Internal { .. } => panic!("Can't get bytes of a compiler internal data structure!"),
            Value::Nothing => Cow::Borrowed(&[]),
        }
    }
    fn as_bytes(&self, d: &Driver) -> Cow<'_, [u8]> {
        self.as_bytes_with_driver_maybe(Some(d))
    }
    fn as_bytes_without_driver(&self) -> Cow<'_, [u8]> {
        self.as_bytes_with_driver_maybe(None)
    }

    /// Interprets the value as a pointer and loads from it
    fn load(&self, size: usize) -> Value {
        match *self {
            Value::Inline(_) => {
                let ptr = self.as_raw_ptr();
                let slice = unsafe { std::slice::from_raw_parts(ptr, size) };
                let buf = SmallVec::from_slice(slice);
                Value::Inline(buf)
            },
            Value::OwnedPointer(ref val) => {
                let buf = SmallVec::from_slice(&val[..size]);
                Value::Inline(buf)
            },
            Value::UnownedPointer(UnownedPointer { allocation, offset }) => unsafe {
                let buf = SmallVec::from_slice(&allocation.as_ref().unwrap()[offset..(offset+size)]);
                Value::Inline(buf)
            },
            Value::Internal { ref val, indirection } => Value::Internal { val: val.clone(), indirection: indirection - 1 },
            Value::Nothing => panic!("can't load from nothing"),
        }
    }

    fn store(&mut self, val: Value) {
        match val {
            Value::Internal { val, indirection } => *self = Value::Internal { val, indirection: indirection + 1 },
            _ => {
                let ptr = self.as_raw_ptr();
                let val = val.as_bytes_without_driver();
                let slice = unsafe { std::slice::from_raw_parts_mut(ptr, val.len()) };
                slice.copy_from_slice(&val);
            }
        }
    }

    pub fn as_big_int(&self, signed: bool) -> BigInt {
        if signed {
            BigInt::from_signed_bytes_le(self.as_bytes_without_driver().as_ref())
        } else {
            BigInt::from_bytes_le(Sign::Plus, self.as_bytes_without_driver().as_ref())
        }
    }

    pub fn as_str(&self) -> &str {
        unsafe { CStr::from_ptr(self.as_raw_ptr() as *const _).to_str().unwrap() }
    }

    pub fn as_raw_ptr(&self) -> *mut u8 {
        std::ptr::with_exposed_provenance_mut(usize::from_le_bytes(self.as_bytes_without_driver().as_ref().try_into().unwrap()))
    }

    fn as_f64(&self) -> f64 {
        f64::from_bits(self.as_u64())
    }

    fn as_f32(&self) -> f32 {
        f32::from_bits(self.as_u32())
    }

    fn as_bool(&self) -> bool {
        let bytes = self.as_bytes_without_driver();
        assert!(bytes.len() == 1);
        bytes[0] != 0
    }

    fn as_enum(&self, enum_ty: &EnumType, d: &Driver) -> Enum {
        let bytes = self.as_bytes(d);
        const DISCRIMINANT_SIZE: usize = 4;
        let discriminant_bytes = &bytes[..DISCRIMINANT_SIZE];
        let discriminant = u32::from_le_bytes(discriminant_bytes.try_into().unwrap());
        let layout = d.layout_enum(enum_ty);
        let payload_offset = layout.payload_offsets[discriminant as usize];
        assert!(payload_offset >= DISCRIMINANT_SIZE);
        Enum {
            discriminant,
            payload: Value::from_bytes(&bytes[payload_offset..]),
        }
    }

    fn as_internal(&self) -> &InternalValue {
        match self {
            Value::Internal { val, indirection } => {
                assert_eq!(*indirection, 0, "can't get pointer to internal compiler data structure without dereferencing");
                val
            },
            _ => panic!("Can't get non-internal compiler data structure as internal compiler data structure"),
        }
    }

    pub unsafe fn as_arbitrary_value<T>(&self) -> &T {
        // TODO: alignment!
        unsafe { &*(self.as_bytes_without_driver().as_ptr() as *const T) }
    }

    fn as_ty(&self) -> Type {
        unsafe { self.as_arbitrary_value::<Type>().clone() }
    }

    pub fn as_mod(&self) -> NewNamespaceId {
        match *self.as_internal() {
            InternalValue::Mod(id) => id,
            _ => panic!("Can't get non-module as module"),
        }
    }

    pub fn from_allocation(allocation: Pointer) -> Value {
        match allocation {
            Pointer::Opaque(addr) => Value::from_usize(addr),
            Pointer::Unowned(allocation) => Value::UnownedPointer(allocation),
        }
    }

    fn from_bytes(bytes: &[u8]) -> Value {
        let storage = SmallVec::from_slice(bytes);
        Value::Inline(storage)
    }

    fn from_big_int(big_int: BigInt, width: IntWidth, is_signed: bool, arch: Arch) -> Value {
        let size = match width {
            IntWidth::W8 => 1,
            IntWidth::W16 => 2,
            IntWidth::W32 => 4,
            IntWidth::W64 => 8,
            IntWidth::Pointer => arch.pointer_size() / 8,
        };
        let (mut bytes, extension) = if is_signed {
            (
                big_int.to_signed_bytes_le(),
                match big_int.sign() {
                    Sign::Plus | Sign::NoSign => 0x00,
                    Sign::Minus => 0xFF,
                }
            )
        } else {
            let (sign, bytes) = big_int.to_bytes_le();
            assert!(!matches!(sign, Sign::Minus), "Can't put negative value in an unsigned int");
            (bytes, 0x00)
        };

        assert!(bytes.len() <= size, "Integer is too big");
        while bytes.len() < size {
            bytes.push(extension);
        }

        Value::from_bytes(&bytes)
    }

    pub fn from_cstr(str: &CStr) -> Value {
        let bytes = str.to_bytes_with_nul();
        Value::UnownedPointer(UnownedPointer { allocation: bytes, offset: 0 })
    }

    pub fn from_const(konst: &Const, driver: &Driver) -> Value {
        match *konst {
            Const::Int { ref lit, ref ty } => match ty {
                &Type::Int { width, is_signed } => Value::from_big_int(lit.clone(), width, is_signed, driver.arch),
                _ => panic!("unexpected int constant type {:?}", ty),
            },
            Const::Float { lit, ref ty } => match driver.size_of(ty) {
                4 => Value::from_f32(lit as f32),
                8 => Value::from_f64(lit),
                _ => panic!("Unrecognized float constant size"),
            },
            Const::Bool(val) => Value::from_bool(val),
            Const::Str { id, .. } => Value::from_cstr(&driver.mir.strings[id]),
            Const::StrLit(ref lit) => Value::from_internal(InternalValue::StrLit(lit.clone())),
            Const::Ty(ref ty) => Value::from_new_internal(ty.clone(), driver),
            Const::Void => Value::Nothing,
            Const::Mod(id) => Value::from_mod(id),
            Const::Variant { enuum, index, .. } => Value::from_variant(driver, enuum, index, Value::Nothing),
            Const::StructLit { ref fields, id } => {
                let field_tys: Vec<_> = fields.iter().map(|val| val.ty()).collect();
                let fields = fields.iter().map(|val| Value::from_const(val, driver));
                let strukt = StructType {
                    field_tys,
                    identity: id,
                };
                driver.eval_struct_lit(&strukt, fields)
            },
            Const::Invalid => panic!("internal compiler error: should never try to convert invalid constant to interpreter value"),
        }
    }

    fn from_f32(val: f32) -> Value {
        Value::from_u32(val.to_bits())
    }

    fn from_f64(val: f64) -> Value {
        Value::from_u64(val.to_bits())
    }

    fn from_bool(val: bool) -> Value {
        Value::from_u8(u8::from(val))
    }

    fn from_variant(d: &Driver, enuum: EnumId, index: usize, payload: Value) -> Value {
        let enums = d.mir.enums.pin();
        let layout = enums.get(&enuum).unwrap();
        let payload_offset = layout.payload_offsets[index];
        let mut bytes = Vec::new();
        bytes.extend(Value::from_u32(index as u32).as_bytes_without_driver().as_ref());
        while bytes.len() < payload_offset {
            bytes.push(0);
        }
        bytes.extend(payload.as_bytes_without_driver().as_ref());
        Value::from_bytes(&bytes)
    }

    fn from_internal(val: InternalValue) -> Value {
        Value::Internal { val, indirection: 0 }
    }

    fn from_new_internal<T: DuskBridge>(val: T, d: &Driver) -> Value {
        T::bridge_to_dusk(val, d)
    }

    pub unsafe fn from_arbitrary_value<T>(val: T) -> Value {
        let addr = &raw const val as *const u8;
        let bytes = unsafe {
            slice::from_raw_parts(addr, size_of::<T>())
        };
        let value = Value::from_bytes(bytes);
        std::mem::forget(val);
        value
    }

    pub fn from_mod(id: NewNamespaceId) -> Value {
        Self::from_internal(InternalValue::Mod(id))
    }
}

#[derive(Copy, Clone)]
enum ProgramCounter {
    Instr(InstrId),
    Terminator(BlockId),
}

impl Interpreter<'_> {
    fn jump_to(&mut self, target: &JumpTarget) {
        let frame = self.stack.last_mut().unwrap();

        frame.block = target.block;
        let func = &self.func_cache[frame.func];
        let block = &func.blocks[target.block];
        assert_eq!(
            target.arguments.len(), block.params.len(),
            "internal compiler error: {} basic block arguments provided, but {} were expected.",
            target.arguments.len(),
            block.params.len(),
        );

        // Clone all arguments into a Vec before writing into parameters, just in case a block jumps back to itself with swapped parameters.
        // Otherwise we would overwrite a parameter before we get a chance to read it, like so:
        //     %bb0(%a: any, %b: any):
        //         jump %bb0(%b, %a)
        let arguments: Vec<_> = target.arguments.iter().map(|&arg| frame.results[&arg].clone()).collect();
        for (arg, &param) in arguments.into_iter().zip(&block.params) {
            frame.results.insert(param, arg);
        }
        frame.pc = block.instrs.first().map(ProgramCounter::Instr).unwrap_or(ProgramCounter::Terminator(target.block));
    }
}

pub struct StackFrame {
    func: FuncCacheEntryId,
    block: BlockId,
    pc: ProgramCounter,
    results: HashMap<ValueId, Value>,
    generic_assignments: HashMap<GenericParamId, Type>,
}

fn canonicalize_type(ty: &Type, generic_assignments: &HashMap<GenericParamId, Type>) -> Type {
    match ty {
        Type::GenericParam(id) => if let Some(result) = generic_assignments.get(id) {
            result.clone()
        } else {
            ty.clone()
        },
        Type::TypeVar(_) => panic!("shouldn't be possible"),
        Type::Pointer(pointee) =>
            Type::Pointer(
                Box::new(QualType { ty: canonicalize_type(&pointee.ty, generic_assignments), is_mut: pointee.is_mut })
            ),
        &Type::Function(FunctionType { ref param_tys, has_c_variadic_param, ref return_ty }) =>
            Type::Function(
                FunctionType {
                    param_tys: param_tys.iter().map(|ty| canonicalize_type(ty, generic_assignments)).collect(),
                    has_c_variadic_param,
                    return_ty: Box::new(canonicalize_type(return_ty, generic_assignments)),
                }
            ),
        &Type::Struct(StructType { ref field_tys, identity }) => Type::Struct(
            StructType {
                field_tys: field_tys.iter().map(|ty| canonicalize_type(ty, generic_assignments)).collect(),
                identity,
            }
        ),
        &Type::Enum(EnumType { ref payload_tys, identity }) => Type::Enum(
            EnumType {
                payload_tys: payload_tys.iter().map(|ty| canonicalize_type(ty, generic_assignments)).collect(),
                identity,
            }
        ),
        ty => ty.clone(),
    }
}

impl StackFrame {
    fn canonicalize_type(&self, ty: &Type) -> Type {
        canonicalize_type(ty, &self.generic_assignments)
    }

    fn get_val(&self, value: ValueId) -> &Value {
        self.results.get(&value).unwrap()
    }

    fn get_val_mut(&mut self, value: ValueId) -> &mut Value {
        self.results.entry(value).or_insert(Value::Nothing)
    }
}

#[derive(Copy, Clone, Debug, PartialEq, Eq)]
pub enum InterpMode {
    CompileTime,
    RunTime,
    TestCompiler,
}

#[cfg(windows)]
struct Allocation(region::Allocation);
#[cfg(windows)]
unsafe impl Sync for Allocation {}
#[cfg(windows)]
unsafe impl Send for Allocation {}

#[allow(unused)]
struct CachedLib {
    #[allow(unused)]
    base: *mut c_void,
    objc_classes: Vec<*const c_void>,
}
unsafe impl Sync for CachedLib {}
unsafe impl Send for CachedLib {}

define_index_type!(pub struct FuncCacheEntryId = u32;);

pub struct Interpreter<'driver> {
    func_cache: IndexVec<FuncCacheEntryId, Function>,
    func_map: HashMap<FuncId, FuncCacheEntryId>,
    stack: Vec<StackFrame>,
    driver: &'driver Driver,
    driver_rpc: DriverRpc<'driver>,
}

impl<'driver> Interpreter<'driver> {
    pub fn new(driver: &'driver Driver) -> Self {
        let driver_rpc = DriverRpc::new(driver);
        Self {
            func_cache: IndexVec::new(),
            func_map: HashMap::new(),
            stack: Vec::new(),
            driver,
            driver_rpc,
        }
    }

    pub fn clear(&mut self) {
        self.func_cache.clear();
        self.func_map.clear();
        self.stack.clear();
    }

    fn get_or_insert_function_by_id(&mut self, func: FuncId) -> FuncCacheEntryId {
        *self.func_map.entry(func)
            .or_insert_with(|| {
                let copy = self.driver_rpc.copy_mir_function(func);
                self.func_cache.push(copy)
            })
    }

    fn get_or_insert_function(&mut self, func_ref: FunctionRef) -> FuncCacheEntryId {
        match func_ref {
            FunctionRef::Id(id) => self.get_or_insert_function_by_id(id),
            FunctionRef::Ref(func) => self.func_cache.push(func),
        }
    }
}

pub struct InterpreterGlobalState {
    statics: HashMap<StaticId, Value>,
    pub allocations: HashMap<usize, alloc::Layout>,
    switch_cache: HashMap<BlockId, HashMap<Box<[u8]>, JumpTarget>>,
    #[cfg(windows)]
    inverse_thunk_cache: HashMap<FuncId, Allocation>,
    #[allow(unused)]
    lib_cache: HashMap<ExternModId, CachedLib>,
    mode: InterpMode,
    command_line_args: Vec<CString>,
}

impl InterpreterGlobalState {
    pub fn new(mode: InterpMode) -> Self {
        Self {
            statics: HashMap::new(),
            allocations: HashMap::new(),
            switch_cache: HashMap::new(),
            #[cfg(windows)]
            inverse_thunk_cache: HashMap::new(),
            lib_cache: HashMap::new(),
            command_line_args: Vec::new(),
            mode,
        }
    }
}

macro_rules! bin_op {
    ($salf:ident, $func:ident, $args:ident, $conv:ident, $first_ty:ident | $($ty:ident)|+, {$sign:tt}) => {{
        bin_op!(@preamble $salf, $func, $args, lhs, rhs, ty, final_val);
        bin_op!(@kontinue $salf, $func, ty, lhs, rhs, $conv, $first_ty | $($ty)|+, {$sign}, final_val);
        final_val.expect("Unexpected type for arguments")
    }};
    ($salf:ident, $func:ident, $args:ident, $conv:ident, $ty:ident, {$sign:tt}) => {{
        bin_op!(@preamble $salf, $func, $args, lhs, rhs, ty, final_val);
        bin_op!(@kontinue $salf, $func, ty, lhs, rhs, $conv, $ty, {$sign}, final_val);
        final_val.expect("Unexpected type for arguments")
    }};
    (@kontinue $salf:ident, $func:ident, $ty_var:ident, $lhs:ident, $rhs:ident, $conv:ident, $first_ty:ident | $($ty:ident)|+, {$sign:tt}, $final_val:ident) => {
        bin_op!(@kontinue $salf, $func, $ty_var, $lhs, $rhs, $conv, $first_ty, {$sign}, $final_val);
        bin_op!(@kontinue $salf, $func, $ty_var, $lhs, $rhs, $conv, $($ty)|+, {$sign}, $final_val);
    };
    (@kontinue $salf:ident, $func:ident, $ty:ident, $lhs:ident, $rhs:ident, $conv:ident, SignedInt, {$sign:tt}, $final_val:ident) => {
        if let Type::Int { width, is_signed } = $ty {
            // We assume in the match below that pointer-sized ints are 64 bits
            assert_eq!($salf.driver.arch.pointer_size(), 64);
            use IntWidth::*;
            match (width, is_signed) {
                (W8, true) => bin_op!(@out $final_val, $func, $conv, i8, $lhs, $rhs, {$sign}),
                (W16, true) => bin_op!(@out $final_val, $func, $conv, i16, $lhs, $rhs, {$sign}),
                (W32, true) => bin_op!(@out $final_val, $func, $conv, i32, $lhs, $rhs, {$sign}),
                (W64, true) | (Pointer, true) => bin_op!(@out $final_val, $func, $conv, i64, $lhs, $rhs, {$sign}),
                _ => {},
            }
        }
    };
    (@kontinue $salf:ident, $func:ident, $ty:ident, $lhs:ident, $rhs:ident, $conv:ident, UnsignedInt, {$sign:tt}, $final_val:ident) => {
        if let Type::Int { width, is_signed } = $ty {
            // We assume in the match below that pointer-sized ints are 64 bits
            assert_eq!($salf.driver.arch.pointer_size(), 64);
            use IntWidth::*;
            match (width, is_signed) {
                (W8, false) => bin_op!(@out $final_val, $func, $conv, u8, $lhs, $rhs, {$sign}),
                (W16, false) => bin_op!(@out $final_val, $func, $conv, u16, $lhs, $rhs, {$sign}),
                (W32, false) => bin_op!(@out $final_val, $func, $conv, u32, $lhs, $rhs, {$sign}),
                (W64, false) | (Pointer, false) => bin_op!(@out $final_val, $func, $conv, u64, $lhs, $rhs, {$sign}),
                _ => {},
            }
        }
    };
    (@kontinue $salf:ident, $func:ident, $ty:ident, $lhs:ident, $rhs:ident, $conv:ident, Float, {$sign:tt}, $final_val:ident) => {
        if let Type::Float(width) = $ty {
            match width {
                FloatWidth::W32 => bin_op!(@out $final_val, $func, $conv, f32, $lhs, $rhs, {$sign}),
                FloatWidth::W64 => bin_op!(@out $final_val, $func, $conv, f64, $lhs, $rhs, {$sign}),
            }
        }
    };
    (@kontinue $salf:ident, $func:ident, $ty:ident, $lhs:ident, $rhs:ident, $conv:ident, Bool, {$sign:tt}, $final_val:ident) => {
        if let Type::Bool = $ty {
            bin_op!(@out $final_val, $func, $conv, bool, $lhs, $rhs, {$sign});
        }
    };
    (@kontinue $salf:ident, $func:ident, $ty:ident, $lhs:ident, $rhs:ident, $conv:ident, Int, {$sign:tt}, $final_val:ident) => {
        bin_op!(@kontinue $salf, $func, $ty, $lhs, $rhs, $conv, UnsignedInt | SignedInt, {$sign}, $final_val);
    };
    (@preamble $salf:ident, $func:ident, $args:ident, $lhs:ident, $rhs:ident, $ty:ident, $final_val:ident) => {
        let frame = $salf.stack.last().unwrap();
        assert_eq!($args.len(), 2);
        let ($lhs, $rhs) = ($args[0], $args[1]);
        let $ty = $func.type_of_val($lhs);
        assert_eq!($ty, $func.type_of_val($rhs));
        let ($lhs, $rhs) = (frame.get_val($lhs), frame.get_val($rhs));
        let mut $final_val = None;
    };
    (@out $final_val:ident, $func:ident, no_convert, $ty:ident, $lhs:ident, $rhs:ident, {$sign:tt}) => {
        paste!($final_val = Some($lhs.[<as_ $ty>]() $sign $rhs.[<as_ $ty>]()));
    };
    (@out $final_val:ident, $func:ident, convert, $ty:ident, $lhs:ident, $rhs:ident, {$sign:tt}) => {
        paste!($final_val = Some(Value::[<from_ $ty>]($lhs.[<as_ $ty>]() $sign $rhs.[<as_ $ty>]())))
    };
    (@out $final_val:ident, $func:ident, bool_convert, $ty:ident, $lhs:ident, $rhs:ident, {$sign:tt}) => {
        paste!($final_val = Some(Value::from_bool($lhs.[<as_ $ty>]() $sign $rhs.[<as_ $ty>]())))
    };
}

#[cfg_attr(not(windows), allow(unused))]
extern "C" fn interp_ffi_entry_point(func: u32, params: *const *const (), return_value_addr: *mut ()) {
    let func_id = FuncId::new(func);

    let driver = DRIVER.read().unwrap().clone();
    let func_ty = driver.mir.functions[func_id].get().unwrap().ty.clone();
    let return_ty = func_ty.return_ty.as_ref().clone();
    let mut arguments = Vec::with_capacity(func_ty.param_tys.len());
    macro_rules! get_param {
        ($index:ident) => {
            unsafe {
                **(params.add($index) as *const *const _)
            }
        }
    }
    for (i, ty) in func_ty.param_tys.iter().enumerate() {
        let val = match ty {
            Type::Int { width: IntWidth::W8, .. } => Value::from_u8(get_param!(i)),
            Type::Int { width: IntWidth::W16, .. } => Value::from_u16(get_param!(i)),
            Type::Int { width: IntWidth::W32, .. } => Value::from_u32(get_param!(i)),
            Type::Int { width: IntWidth::W64 | IntWidth::Pointer, .. } | Type::Pointer(_) => {
                assert_eq!(driver.arch.pointer_size(), 64);
                Value::from_u64(get_param!(i))
            },
            _ => todo!("parameter type {:?}", ty),
        };
        arguments.push(val);
    }

    let mut interp = Interpreter::new(&driver);
    let Ok(return_value) = interp.call_direct(FunctionRef::Id(func_id), arguments, Vec::new()) else {
        // TODO: catch and handle this in a more reasonable way. This is tricky for a few reasons. For one, DLS and the
        // compiler want different things. DLS would want to gracefully send the error over to the client, while the
        // compiler would want to print it out. This implies adding some sort of callback or trait object which enables
        // the libdusk client to define what they want to do with diagnostics like this. However, even if we solved
        // that issue, we'd still have to deal with the fact that above us on the stack is a native function which
        // is expecting us to return a value that we don't have. This is all leading me to the mildly unfortunate
        // conclusion that I'm going to have to move the interpreter to a separate process, and devise some sort of IPC
        // scheme. If I did that, the interpreter process(es) could panic as much as it wanted, while the main process
        // is able to gracefully detect and report said panics. This would also obviate the need for a callback or
        // trait object.
        //
        // See also: https://github.com/dusklang/dusk/issues/124
        panic!("userspace code failed during call from ffi");
    };
    macro_rules! set_ret_val {
        ($val:expr) => {
            unsafe {
                *(return_value_addr as *mut _) = $val;
            }
        }
    }
    match return_ty {
        Type::Int { width: IntWidth::W8, .. } => set_ret_val!(return_value.as_u8()),
        Type::Int { width: IntWidth::W16, .. } => set_ret_val!(return_value.as_u16()),
        Type::Int { width: IntWidth::W32, .. } => set_ret_val!(return_value.as_u32()),
        Type::Int { width: IntWidth::W64 | IntWidth::Pointer, .. } | Type::Pointer(_) => {
            assert_eq!(driver.arch.pointer_size(), 64);
            set_ret_val!(return_value.as_u64());
        },
        _ => todo!("parameter type {:?}", return_ty),
    }
}

impl Driver {
    pub fn value_to_const(&self, val: Value, ty: Type) -> Const {
        match ty {
            Type::Int { is_signed, .. } => {
                let lit = val.as_big_int(is_signed);
                Const::Int { lit, ty }
            },
            Type::Float(width) => {
                let lit = match width {
                    FloatWidth::W32 => val.as_f32() as f64,
                    FloatWidth::W64 => val.as_f64(),
                };
                Const::Float { lit, ty }
            },
            Type::Bool => Const::Bool(val.as_bool()),
            Type::Pointer(ref pointee) => {
                assert!(!pointee.is_mut);
                assert!(pointee.ty == Type::i8() || pointee.ty == Type::u8());
                let string = match val.as_allocation() {
                    Pointer::Opaque(addr) => unsafe {
                        #[cfg(debug_assertions)]
                        println!("NOTICE: about to blindly copy null-terminated data from an arbitrary address to the global strings!");
                        CString::from(CStr::from_ptr(addr as *const _))
                    },
                    Pointer::Unowned(allocation) => unsafe {
                        let slice = allocation.allocation.as_ref().unwrap();
                        CString::from(CStr::from_bytes_until_nul(slice).unwrap())
                    },
                };
                let id = self.mir.strings.push(string);
                Const::Str { id, ty }
            },
            Type::Ty => Const::Ty(val.as_ty()),
            Type::Mod => Const::Mod(val.as_mod()),
            Type::Struct(strukt) => {
                let layout = self.layout_struct(&strukt);
                let buf = val.as_bytes_without_driver();
                let mut fields = Vec::new();
                for i in 0..strukt.field_tys.len() {
                    let offset = layout.field_offsets[i];
                    let ty = strukt.field_tys[i].clone();
                    let size = self.size_of(&ty);
                    let val = Value::from_bytes(&buf[offset..][..size]);
                    let konst = self.value_to_const(val, ty.clone());
                    fields.push(konst);
                }
                Const::StructLit { fields, id: strukt.identity }
            },
            Type::Enum(enuum) => {
                let enum_val = &self.mutable_state.try_read().unwrap().ast.enums[enuum.identity];
                let valid = enum_val.variants.iter().map(|variant| variant.payload_ty).all(|ty| ty.is_none());
                assert!(valid, "In order to output value of type {:?} as constant, it must not have any payloads", Type::Enum(enuum));
                Const::Variant { enuum: enuum.identity, index: val.as_enum(&enuum, self).discriminant as usize, payload_tys: enuum.payload_tys.clone() }
            },
            Type::Void => Const::Void,
            Type::LegacyInternal(LegacyInternalType::StringLiteral) => match val.as_internal() {
                InternalValue::StrLit(string) => Const::StrLit(string.clone()),
                _ => panic!("unexpected non-StrLit in StringLiteral"),
            },
            _ => panic!("Can't output value of type `{:?}` as constant", ty),
        }
    }
}

impl Interpreter<'_> {
    #[display_adapter]
    pub fn stack_trace(&self, f: &mut Formatter) {
        for (i, frame) in self.stack.iter().rev().enumerate() {
            let func = &self.func_cache[frame.func];
            write!(f, "{}: {}", i, self.driver.fn_name(func.name))?;

            if i + 1 < self.stack.len() {
                writeln!(f)?;
            }
        }
        Ok(())
    }

    pub fn call_direct(&mut self, func_ref: FunctionRef, arguments: Vec<Value>, generic_arguments: Vec<Type>) -> Result<Value> {
        let func_cache_id = self.get_or_insert_function(func_ref);
        let func = &self.func_cache[func_cache_id];
        let entry_block_id = func.entry_block;

        let mut results = HashMap::new();
        results.insert(VOID_VALUE, Value::Nothing);

        let num_parameters = func.num_parameters();
        if num_parameters != arguments.len() {
            let func_name = func.name.map(|name| self.driver_rpc.get_interned_ident(name))
                .unwrap_or("<anonymous func>".to_string());
            panic!(
                "Compiler bug! Tried to call {} with {} arguments, but {} were expected.",
                func_name,
                arguments.len(),
                num_parameters
            );
        }
        let entry_block = &func.blocks[entry_block_id];
        let pc = entry_block.instrs.first().map(ProgramCounter::Instr).unwrap_or(ProgramCounter::Terminator(entry_block_id));
        for (arg, &param) in arguments.into_iter().zip(&entry_block.params) {
            results.insert(param, arg);
        }

        let mut generic_assignments = HashMap::new();
        assert_eq!(func.generic_params.end - func.generic_params.start, generic_arguments.len());
        for (generic_param, ty) in range_iter(func.generic_params.clone()).zip(generic_arguments.clone()) {
            generic_assignments.insert(generic_param, ty);
        }

        for (generic_param, ty) in range_iter(func.generic_params.clone()).zip(generic_arguments) {
            let ty = canonicalize_type(&ty, &generic_assignments);
            let generic_param_value = func.generic_param_values[&generic_param];
            results.insert(generic_param_value, Value::from_new_internal(ty, self.driver));
        }

        // Visit the generic context chain to assign Type::GenericParam to all generic parameters in scope that are not directly declared by this function.
        // Code example:
        //     fn generic_func<|T|>(param: T) {
        //         value: T = param
        //     }
        // The variable `value`'s explicit type expression will get compiled to its own MIR function which will then get interpreted. That MIR function
        // will not have any generic parameters, nor will it receive any generic arguments for, e.g., the type parameter `T . Nevertheless, that
        // function needs to be able to refer to the generic parameter `T` generically. This is what enables that.
        if let Some(generic_ctx_id) = func.generic_ctx_id {
            self.driver.visit_generic_ctx(generic_ctx_id, |generic_ctx| {
                match *generic_ctx {
                    GenericCtx::Decl { ref parameters, .. } => {
                        for generic_param in range_iter(parameters.clone()) {
                            let ty = Type::GenericParam(generic_param);
                            generic_assignments.entry(generic_param).or_insert(ty.clone());

                            let value = func.generic_param_values[&generic_param];
                            results.entry(value).or_insert(Value::from_new_internal(ty, self.driver));
                        }
                    },
                    GenericCtx::Blank | GenericCtx::DeclRef { .. } => {},
                }
                true
            });
        }

        let new_frame = StackFrame {
            func: func_cache_id,
            block: entry_block_id,
            pc,
            generic_assignments,
            results,
        };
        self.stack.push(new_frame);

        loop {
            match self.execute_next() {
                Ok(val) => if let Some(val) = val {
                    self.stack.pop().unwrap();
                    return Ok(val);
                },
                Err(err) => {
                    self.stack.pop().unwrap();
                    return Err(err)
                },
            }
        }
    }

    pub fn compiler_test_call_direct(&mut self, test_case: &CompilerTestCase) -> bool {
        assert_matches!(INTERP.read().unwrap().mode, InterpMode::TestCompiler, "can't call @compiler_test function when not in test-compiler mode");
        let argument_values = test_case.arguments.iter().map(|arg| Value::from_const(arg, self.driver)).collect();
        let test_passed = matches!(
            (self.call_direct(FunctionRef::Id(test_case.func), argument_values, vec![]), test_case.condition),
            (Ok(_), CompilerTestCondition::Success) | (Err(_), CompilerTestCondition::Failure)
        );
        test_passed
    }
}

impl Driver {
    pub fn set_command_line_arguments(&self, args: &[OsString]) {
        INTERP.write().unwrap().command_line_args = args.iter().map(|arg| {
            CString::new(arg.to_string_lossy().as_bytes()).unwrap()
        }).collect();
    }
    pub fn call(&self, func_ref: FunctionRef, arguments: Vec<Value>, generic_arguments: Vec<Type>) -> Result<Value> {
        let response = dvm::send_message(MessageKind::Call(Call::Direct(DirectCall { func_ref, arguments, generic_arguments }))).unwrap();
        match response {
            dvm::Response::Direct(result) => result,
            dvm::Response::CommunicationError => Err(EvalError::Dvm),
            _ => panic!("incorrect response type"),
        }
    }
    pub fn compiler_test_call(&self, test_case: &CompilerTestCase) -> bool {
        let response = dvm::send_message(
            MessageKind::Call(
                Call::CompilerTest(test_case.clone())
            )
        ).unwrap();
        match response {
            dvm::Response::CompilerTest { passed } => passed,
            dvm::Response::CommunicationError => false,
            _ => panic!("incorrect response type"),
        }
    }
}

impl Driver {
    /// Generates a so-called "inverse thunk", which is a native function with the appropriate calling convention for
    /// func, which accepts all of func's parameters, allocates space on the stack for func's return value, and calls
    /// into the interpreter. It then returns the value given by the interpreter. For example, given the following Dusk
    /// function:
    ///     ```dusk
    ///     fn add(a: u32, b: u32): u32 { a + b }
    ///     ```
    /// `fetch_inverse_thunk` would generate a thunk that closely corresponds to the following C code:
    ///     ```c
    ///     #include <stdint.h>
    ///     #define ADD_FUNC_ID (insert the FuncId of add here)
    ///
    ///     void interp_ffi_entry_point(uint32_t func, void const* const* params, void* return_value_addr);
    ///
    ///     uint32_t add(uint32_t a, uint32_t b) {
    ///         void* parameters[] = {&a, &b};
    ///         uint32_t return_value;
    ///         interp_ffi_entry_point(ADD_FUNC_ID, parameters, &return_value);
    ///         return return_value;
    ///     }
    ///     ```
    #[cfg(windows)]
    #[cfg(target_arch="x86_64")]
    pub fn fetch_inverse_thunk(&self, func_id: FuncId) -> Value {
        if let Some(alloc) = INTERP.read().unwrap().inverse_thunk_cache.get(&func_id) {
            return Value::from_usize(alloc.0.as_ptr::<()>() as usize);
        }

        let function_sigs = self.mir.function_sigs.pin();
        let signature = function_sigs.get(&func_id).unwrap();
        let param_tys = signature.ty.param_tys.clone();

        let mut thunk = X64Encoder::new();
        // Store the first four parameters in shadow space in reverse order
        for (i, param_ty) in param_tys.iter().take(4).enumerate().rev() {
            let offset = (i as i32 + 1) * 8;
            match *param_ty {
                Type::Int { width: IntWidth::W16, .. } => {
                    // Store i'th argument as 16-bit value
                    let registers = [Reg16::Cx, Reg16::Dx, Reg16::R8w, Reg16::R9w];
                    thunk.store16(Reg64::Rsp + offset, registers[i]);
                },
                Type::Int { width: IntWidth::W32, .. } => {
                    // Store i'th argument as 32-bit value
                    let registers = [Reg32::Ecx, Reg32::Edx, Reg32::R8d, Reg32::R9d];
                    thunk.store32(Reg64::Rsp + offset, registers[i]);
                },
                Type::Pointer(_) | Type::Int { width: IntWidth::W64 | IntWidth::Pointer, .. } => {
                    assert_eq!(self.arch.pointer_size(), 64);
                    // Store i'th argument as 64-bit value
                    let registers = [Reg64::Rcx, Reg64::Rdx, Reg64::R8, Reg64::R9];
                    thunk.store64(Reg64::Rsp + offset, registers[i]);
                },
                _ => todo!("parameter type {:?}", param_ty),
            }
        }
        let param_address_array_space = param_tys.len() as i32 * 8;
        // round up to the nearest multiple of 8 if necessary, to make sure that the parameter address array is 8-byte
        // aligned.
        let return_value_space = nearest_multiple_of_8(self.size_of(&signature.ty.return_ty) as i32);
        assert!(return_value_space <= 8, "return values bigger than 8 bytes are not yet supported in inverse thunks!");
        let call_space = 4 * 8;
        let total_stack_allocation = nearest_multiple_of_16(param_address_array_space + return_value_space + call_space) + 8;
        let return_value_offset = call_space;
        let param_address_array_offset = return_value_offset + return_value_space;
        let shadow_offset = total_stack_allocation + 8;

        // Allocate the necessary space on the stack
        thunk.sub64_imm(Reg64::Rsp, total_stack_allocation);

        // Fill the parameter array with the addresses of each parameter.
        for (i, param_ty) in param_tys.iter().enumerate() {
            let rsp_offset = i as i32 * 8;
            // Get the address
            if self.size_of(param_ty) > 8 {
                // If the value is larger than 64 bits, it was passed by address. Therefore, we should load this
                // address from shadow space directly, instead of loading the address of the address.
                thunk.load64(Reg64::Rax, Reg64::Rsp + (shadow_offset + rsp_offset))
            } else {
                thunk.lea64(Reg64::Rax, Reg64::Rsp + (shadow_offset + rsp_offset));
            }
            // Store the address in the array.
            thunk.store64(Reg64::Rsp + (param_address_array_offset + rsp_offset), Reg64::Rax);
        }

        // Pass arguments to interpreter entry point
        thunk.lea64(Reg64::R8, Reg64::Rsp + return_value_offset);
        thunk.lea64(Reg64::Rdx, Reg64::Rsp + param_address_array_offset);
        thunk.mov32_imm(Reg32::Ecx, func_id.index() as i32);

        // Call interp_ffi_entry_point
        thunk.movabs(Reg64::Rax, (interp_ffi_entry_point as usize as isize).try_into().unwrap());
        thunk.call_direct(Reg64::Rax);

        // Move return value into *ax
        match &*signature.ty.return_ty {
            Type::Int { width: IntWidth::W16, .. } => thunk.load16(Reg16::Ax, Reg64::Rsp + return_value_offset),
            Type::Int { width: IntWidth::W32, .. } => thunk.load32(Reg32::Eax, Reg64::Rsp + return_value_offset),
            Type::Pointer(_) | Type::Int { width: IntWidth::W64 | IntWidth::Pointer, .. } => {
                assert_eq!(self.arch.pointer_size(), 64);
                thunk.load64(Reg64::Rax, Reg64::Rsp + return_value_offset);
            },
            _ if self.size_of(&signature.ty.return_ty) == 0 => {},
            _ => todo!("return type {:?}", signature.ty.return_ty),
        }

        // Return the stack to its previous state
        thunk.add64_imm(Reg64::Rsp, total_stack_allocation);

        // Return
        thunk.ret();

        let thunk = thunk.allocate();
        let val = Value::from_usize(thunk.as_ptr::<u8>() as usize);
        INTERP.write().unwrap().inverse_thunk_cache.insert(func_id, Allocation(thunk));

        val
    }
    #[cfg(any(not(windows), not(target_arch="x86_64")))]
    pub fn fetch_inverse_thunk(&self, _func_id: FuncId) -> Value {
        panic!("getting a function pointer to a Dusk function is not yet supported on your platform");
    }
}

#[cfg(windows)]
unsafe fn open_dyn_lib(path: *const i8) -> *mut c_void {
    unsafe { winapi::um::libloaderapi::LoadLibraryA(path) as *mut _ }
}
#[cfg(not(windows))]
unsafe fn open_dyn_lib(path: *const i8) -> *mut c_void {
    unsafe { libc::dlopen(path, libc::RTLD_LAZY) }
}
#[cfg(windows)]
unsafe fn get_dyn_lib_symbol(dyn_lib: *mut c_void, name: *const i8) -> *const c_void {
    unsafe { winapi::um::libloaderapi::GetProcAddress(dyn_lib as *mut _, name) as *const _ }
}
#[cfg(not(windows))]
unsafe fn get_dyn_lib_symbol(dyn_lib: *mut c_void, name: *const i8) -> *const c_void {
    unsafe { libc::dlsym(dyn_lib, name) }
}
#[cfg(windows)]
unsafe fn free_dyn_lib(dyn_lib: *mut c_void) {
    winapi::um::libloaderapi::FreeLibrary(dyn_lib as *mut _);
}
#[cfg(not(windows))]
unsafe fn free_dyn_lib(dyn_lib: *mut c_void) {
    unsafe { libc::dlclose(dyn_lib); }
}

impl Driver {
    #[cfg(windows)]
    #[cfg(target_arch="x86_64")]
    fn generate_thunk(&self, func: &ExternFunction, func_address: i64, arg_tys: &[Type]) -> region::Allocation {
        assert!(!func.ty.has_c_variadic_param, "C variadic parameters are not yet supported on your platform");

        let mut thunk = X64Encoder::new();
        thunk.store64(Reg64::Rsp + 16, Reg64::Rdx);
        thunk.store64(Reg64::Rsp + 8, Reg64::Rcx);

        let mut extension: i32 = 40;
        if arg_tys.len() > 4 {
            extension += ((arg_tys.len() - 3) / 2 * 16) as i32;
        }
        thunk.sub64_imm(Reg64::Rsp, extension);

        assert_eq!(arg_tys.len(), func.ty.param_tys.len());
        for i in (0..arg_tys.len()).rev() {
            // get pointer to arguments
            thunk.load64(Reg64::Rax, Reg64::Rsp + (extension + 8));

            // get pointer to i'th argument
            thunk.load64(Reg64::Rax, Reg64::Rax + (i as i32 * 8));

            match func.ty.param_tys[i] {
                Type::Int { width: IntWidth::W16, .. } => {
                    // Read i'th argument as 16-bit value
                    let registers = [Reg16::Cx, Reg16::Dx, Reg16::R8w, Reg16::R9w, Reg16::Ax];
                    thunk.load16(registers[min(i, 4)], Reg64::Rax);

                    // If this is one of the first four parameters, then we're done. Otherwise, we must store the parameter on the stack.
                    if i >= 4 {
                        let offset = (32 + (i-4) * 8) as i32;
                        thunk.store16(Reg64::Rsp + offset, Reg16::Ax);
                    }
                },
                Type::Int { width: IntWidth::W32, .. } => {
                    // Read i'th argument as 32-bit value
                    let registers = [Reg32::Ecx, Reg32::Edx, Reg32::R8d, Reg32::R9d, Reg32::Eax];
                    thunk.load32(registers[min(i, 4)], Reg64::Rax);

                    // If this is one of the first four parameters, then we're done. Otherwise, we must store the parameter on the stack.
                    if i >= 4 {
                        let offset = (32 + (i-4) * 8) as i32;
                        thunk.store32(Reg64::Rsp + offset, Reg32::Eax);
                    }
                },
                Type::Pointer(_) | Type::Int { width: IntWidth::W64 | IntWidth::Pointer, .. } => {
                    assert_eq!(self.arch.pointer_size(), 64);
                    // Read i'th argument as 64-bit value
                    let registers = [Reg64::Rcx, Reg64::Rdx, Reg64::R8, Reg64::R9, Reg64::Rax];
                    thunk.load64(registers[min(i, 4)], Reg64::Rax);

                    // If this is one of the first four parameters, then we're done. Otherwise, we must store the parameter on the stack.
                    if i >= 4 {
                        let offset = (32 + (i-4) * 8) as i32;
                        thunk.store64(Reg64::Rsp + offset, Reg64::Rax);
                    }
                },
                _ => todo!("parameter type {:?}", func.ty.param_tys[i]),
            }
        }

        // Call function
        thunk.movabs(Reg64::R10, func_address);
        thunk.call_direct(Reg64::R10);

        // get pointer to return value
        thunk.load64(Reg64::Rcx, Reg64::Rsp + (extension + 16));

        // TODO: large values require passing a pointer as the first parameter
        // copy return value to the passed in location
        match &*func.ty.return_ty {
            Type::Int { width: IntWidth::W16, .. } => thunk.store16(Reg64::Rcx, Reg16::Ax),
            Type::Int { width: IntWidth::W32, .. } => thunk.store32(Reg64::Rcx, Reg32::Eax),
            Type::Pointer(_) | Type::Int { width: IntWidth::W64 | IntWidth::Pointer, .. } => {
                assert_eq!(self.arch.pointer_size(), 64);
                thunk.store64(Reg64::Rcx, Reg64::Rax);
            },
            _ => todo!("return type {:?}", func.ty.return_ty),
        }

        thunk.add64_imm(Reg64::Rsp, extension);
        thunk.ret();

        thunk.allocate()
    }
    #[cfg(unix)]
    #[cfg(target_arch="x86_64")]
    fn generate_thunk(&self, func: &ExternFunction, func_address: i64, arg_tys: &[Type]) -> region::Allocation {
        assert!(!func.ty.has_c_variadic_param, "C variadic parameters are not yet supported on your platform");

        let mut thunk = X64Encoder::new();
        thunk.push64(Reg64::Rbp);
        thunk.mov64(Reg64::Rbp, Reg64::Rsp);

        // Copy the two arguments to the stack
        let extension = 16;
        thunk.sub64_imm(Reg64::Rsp, extension);
        thunk.store64(Reg64::Rbp - 8, Reg64::Rdi);
        thunk.store64(Reg64::Rbp - 16, Reg64::Rsi);

        assert!(arg_tys.len() <= 6, "more than 6 arguments are not yet supported on x64 UNIX platforms");
        assert_eq!(arg_tys.len(), func.ty.param_tys.len());
        for i in 0..arg_tys.len() {
            // get pointer to arguments
            thunk.load64(Reg64::Rax, Reg64::Rbp - 8);

            // get pointer to i'th argument
            thunk.load64(Reg64::Rax, Reg64::Rax + (i as i32 * 8));

            match func.ty.param_tys[i] {
                Type::Int { width: IntWidth::W16, .. } => {
                    // Read i'th argument as 16-bit value
                    let registers = [Reg16::Di, Reg16::Si, Reg16::Dx, Reg16::Cx, Reg16::R8w, Reg16::R9w];
                    thunk.load16(registers[i], Reg64::Rax);
                },
                Type::Int { width: IntWidth::W32, .. } => {
                    // Read i'th argument as 32-bit value
                    let registers = [Reg32::Edi, Reg32::Esi, Reg32::Edx, Reg32::Ecx, Reg32::R8d, Reg32::R9d];
                    thunk.load32(registers[i], Reg64::Rax);
                },
                Type::Pointer(_) | Type::Int { width: IntWidth::W64 | IntWidth::Pointer, .. } => {
                    assert_eq!(self.arch.pointer_size(), 64);
                    // Read i'th argument as 64-bit value
                    let registers = [Reg64::Rdi, Reg64::Rsi, Reg64::Rdx, Reg64::Rcx, Reg64::R8, Reg64::R9];
                    thunk.load64(registers[i], Reg64::Rax);
                },
                _ => todo!("parameter type {:?}", func.ty.param_tys[i]),
            }
        }

        // Call the function
        thunk.movabs(Reg64::R10, func_address);
        thunk.call_direct(Reg64::R10);

        // get pointer to return value
        if !matches!(*func.ty.return_ty, Type::Void) {
            thunk.load64(Reg64::Rcx, Reg64::Rbp - 16);
        }

        match &*func.ty.return_ty {
            Type::Int { width: IntWidth::W16, .. } => thunk.store16(Reg64::Rcx, Reg16::Ax),
            Type::Int { width: IntWidth::W32, .. } => thunk.store32(Reg64::Rcx, Reg32::Eax),
            Type::Pointer(_) | Type::Int { width: IntWidth::W64 | IntWidth::Pointer, .. } => {
                assert_eq!(self.arch.pointer_size(), 64);
                thunk.store64(Reg64::Rcx, Reg64::Rax);
            },
            Type::Void => {},

            _ => todo!("return type {:?}", func.ty.return_ty),
        }

        thunk.add64_imm(Reg64::Rsp, extension);
        thunk.pop64(Reg64::Rbp);
        thunk.ret();

        thunk.allocate()
    }
    #[cfg(all(target_os="macos", target_arch="aarch64"))]
    fn generate_thunk(&self, func: &ExternFunction, func_address: i64, arg_tys: &[Type]) -> region::Allocation {
        use arbitrary_int::u12;

        use crate::lir::arm64::{PairAccessOffsetImmediate, DataSize, MemoryOffset12};

        let mut thunk = Arm64Encoder::new();

        let mut needed_stack_space = 32u16; // args (8 + 8), fp (8), lr (8)
        if func.ty.has_c_variadic_param {
            for ty in &arg_tys[func.ty.param_tys.len()..] {
                match ty {
                    Type::Int { .. } | Type::Pointer(_) => needed_stack_space += 8,
                    _ => todo!(),
                }
            }
        }
        needed_stack_space = nearest_multiple_of_16(needed_stack_space as i32).try_into().unwrap();

        // Prologue
        thunk.sub64_imm(false, Reg::SP, Reg::SP, u12::try_new(needed_stack_space).unwrap());
        thunk.stp(PairAddressingMode::SignedOffset, Reg::FP, Reg::LR, Reg::SP, PairAccessOffsetImmediate::try_new(crate::lir::arm64::IntWidth::W64, (needed_stack_space - 16).try_into().unwrap()).unwrap());
        thunk.add64_imm(false, Reg::FP, Reg::SP, u12::try_new(needed_stack_space - 16).unwrap());
        thunk.str(Reg::R0, Reg::SP, MemoryOffset12::new(DataSize::Bits64, (needed_stack_space - 24).into()));
        thunk.str(Reg::R1, Reg::SP, MemoryOffset12::new(DataSize::Bits64, (needed_stack_space - 32).into()));

        // Using an array here is kind of dumb, but whatever.
        let gprs = [Reg::R0, Reg::R1, Reg::R2, Reg::R3, Reg::R4, Reg::R5, Reg::R6, Reg::R7];
        let mut next_gpr = 0u32;

        let mut stack_offset = 0u16;

        // Pass arguments

        // x8 = addr of arguments array;
        thunk.ldr(Reg::R8, Reg::SP, MemoryOffset12::new(DataSize::Bits64, (needed_stack_space - 24).into()));
        for (i, ty) in arg_tys.iter().enumerate() {
            // x9 = addr of current argument;
            thunk.ldr(Reg::R9, Reg::R8, MemoryOffset12::new(DataSize::Bits64, (8_usize * i).try_into().unwrap()));
            match ty {
                Type::Int { width, .. } => {
                    let reg = if i < func.ty.param_tys.len() {
                        // TODO: pass additional non-variadic arguments on the stack
                        assert!(next_gpr < 8);
                        let reg = gprs[next_gpr as usize];
                        next_gpr += 1;
                        reg
                    } else {
                        // C variadic argument
                        Reg::R9
                    };
                    let size = match width {
                        IntWidth::Pointer | IntWidth::W64 => {
                            assert_eq!(self.arch.pointer_size(), 64);
                            DataSize::Bits64
                        },
                        IntWidth::W32 => DataSize::Bits32,
                        IntWidth::W16 => DataSize::Bits16,
                        IntWidth::W8 => DataSize::Bits8,
                    };
                    thunk.ldr(reg, Reg::R9, MemoryOffset12::new(size, 0));
                    if i >= func.ty.param_tys.len() {
                        thunk.str(reg, Reg::SP, MemoryOffset12::new(DataSize::Bits64, stack_offset.into()));
                        stack_offset += 8;
                    }
                },
                Type::Pointer(_) => {
                    assert_eq!(self.arch.pointer_size(), 64);
                    let reg = if i < func.ty.param_tys.len() {
                        // TODO: pass additional non-variadic arguments on the stack
                        assert!(next_gpr < 8);
                        let reg = gprs[next_gpr as usize];
                        next_gpr += 1;
                        reg
                    } else {
                        // C variadic argument
                        Reg::R9
                    };
                    thunk.ldr(reg, Reg::R9, MemoryOffset12::new(DataSize::Bits64, 0));
                    if i >= func.ty.param_tys.len() {
                        thunk.str(reg, Reg::SP, MemoryOffset12::new(DataSize::Bits64, stack_offset.into()));
                        stack_offset += 8;
                    }
                },
                _ => todo!(),
            }
        }

        // Do the actual call
        thunk.macro_mov64_abs(Reg::R9, func_address as u64);
        thunk.blr(Reg::R9);

        // Store the return value, if any
        match *func.ty.return_ty {
            Type::Int { width, .. } => {
                // x8 = addr of return value;
                thunk.ldr(Reg::R8, Reg::SP, MemoryOffset12::new(DataSize::Bits64, (needed_stack_space - 32).into()));
                let size = match width {
                    IntWidth::Pointer | IntWidth::W64 => {
                        assert_eq!(self.arch.pointer_size(), 64);
                        DataSize::Bits64
                    },
                    IntWidth::W32 => DataSize::Bits32,
                    IntWidth::W16 => DataSize::Bits16,
                    IntWidth::W8 => DataSize::Bits8,
                };
                thunk.str(Reg::R0, Reg::R8, MemoryOffset12::new(size, 0));
            },
            Type::Pointer(_) => {
                // x8 = addr of return value;

                thunk.ldr(Reg::R8, Reg::SP, MemoryOffset12::new(DataSize::Bits64, (needed_stack_space - 32).into()));
                assert_eq!(self.arch.pointer_size(), 64);
                thunk.str(Reg::R0, Reg::R8, MemoryOffset12::new(DataSize::Bits64, 0));
            },
            Type::Void => {},
            _ => todo!(),
        }

        // Epilogue
        thunk.ldp(PairAddressingMode::SignedOffset, Reg::FP, Reg::LR, Reg::SP, PairAccessOffsetImmediate::try_new(crate::lir::arm64::IntWidth::W64, (needed_stack_space - 16).try_into().unwrap()).unwrap());
        thunk.add64_imm(false, Reg::SP, Reg::SP, u12::try_new(needed_stack_space).unwrap());
        thunk.ret(Reg::LR);

        thunk.allocate()
    }
    #[cfg(all(any(not(any(windows, unix)), not(target_arch="x86_64")), not(all(target_os="macos", target_arch="aarch64"))))]
    fn generate_thunk(&self, _func: &ExternFunction, _func_address: i64, _arg_tys: &[Type]) -> region::Allocation {
        panic!("calling native functions not yet supported on your platform");
    }

    pub fn extern_call(&self, func_ref: ExternFunctionRef, mut args: Vec<Box<[u8]>>, arg_tys: Vec<Type>) -> Result<Value> {
        let indirect_args: Vec<*mut u8> = args.iter_mut()
            .map(|arg| arg.as_mut_ptr())
            .collect();

        let extern_mods = self.mir.extern_mods.pin();
        let library = extern_mods.get(&func_ref.extern_mod).unwrap();
        let func = &library.imported_functions[func_ref.index];
        // TODO: cache library and proc addresses (and thunks when possible)
        let dyn_lib = unsafe { open_dyn_lib(library.library_path.as_ptr()) };
        if dyn_lib.is_null() {
            self.diag.report_error(format!("unable to load library {:?}", library.library_path), library.library_path_range, "library declared here");
            return Err(EvalError::ExternCall);
        }
        let func_name = CString::new(func.name.clone()).unwrap();
        let func_ptr = unsafe { get_dyn_lib_symbol(dyn_lib, func_name.as_ptr()) };
        if func_ptr.is_null() {
            self.diag.report_error(format!("unable to load function {:?} from library {:?}", func_name, library.library_path), func.name_range, "function declared here");
            return Err(EvalError::ExternCall);
        }
        let func_address: i64 = func_ptr as i64;

        let thunk = self.generate_thunk(func, func_address, &arg_tys);
        unsafe {
            let thunk_ptr = thunk.as_ptr::<u8>();
            type Thunk = fn(*const *mut u8, *mut u8);
            let thunk: Thunk = mem::transmute(thunk_ptr);
            let mut return_val_storage = SmallVec::new();
            return_val_storage.resize(self.size_of(&func.ty.return_ty), 0);
            thunk(indirect_args.as_ptr(), return_val_storage.as_mut_ptr());

            free_dyn_lib(dyn_lib);

            Ok(Value::Inline(return_val_storage))
        }
    }
}

#[derive(Debug)]
pub enum EvalError {
    MirGeneration,
    Dvm,
    Interp,
    ExternCall,
}

impl Interpreter<'_> {
    #[display_adapter]
    fn panic_message(&self, msg: Option<ValueId>, f: &mut Formatter) {
        let frame = self.stack.last().unwrap();
        let msg = msg.map(|msg| frame.get_val(msg).as_raw_ptr());
        write!(f, "compile-time code panicked")?;
        if let Some(mut msg) = msg {
            write!(f, ": ")?;
            unsafe {
                while *msg != 0 {
                    write!(f, "{}", *msg as char)?;
                    msg = msg.offset(1);
                }
            }
        }
        writeln!(f, "\nStack trace:")?;
        write!(indented(f), "{}", self.stack_trace())?;
        Ok(())
    }

    /// Execute the next instruction. Iff the instruction is a return, this function returns its `Value`. Otherwise, it returns `None`.
    // NOTE FOR CORRECTNESS: If you return an Err() result, you MUST first report an error! Otherwise
    // compilation could end up "succeeding", even though compile-time code execution failed.
    fn execute_next(&mut self) -> Result<Option<Value>> {
        let val = {
            let frame = self.stack.last().unwrap();
            let pc = frame.pc;
            let func = &self.func_cache[frame.func];
            match pc {
                ProgramCounter::Instr(next_instr) => match func.instrs[next_instr].kind.clone() {
                    InstrKind::Const(konst) => Value::from_const(&konst.clone(), self.driver),
                    InstrKind::Alloca(ty) => {
                        let storage = vec![0; self.driver.size_of(&ty)];
                        Value::OwnedPointer(storage.into_boxed_slice())
                    },
                    InstrKind::LogicalNot(val) => {
                        let val = frame.get_val(val).as_bool();
                        Value::from_bool(!val)
                    },
                    InstrKind::FunctionRef { ref generic_arguments, func } => {
                        Value::from_internal(InternalValue::FunctionPointer { generic_arguments: generic_arguments.clone(), func })
                    },
                    #[cfg(target_os = "macos")]
                    InstrKind::ObjcClassRef { extern_mod, index } => {
                        let extern_mods = self.driver.mir.extern_mods.pin();
                        let library = extern_mods.get(&extern_mod).unwrap();
                        let mut interp = INTERP.write().unwrap();
                        let cache = interp.lib_cache.entry(extern_mod).or_insert_with(|| {
                            // TODO: cache library and proc addresses (and thunks when possible)
                            let base = unsafe { open_dyn_lib(library.library_path.as_ptr()) };
                            if base.is_null() {
                                self.driver.diag.report_error(format!("unable to load library {:?}", library.library_path), library.library_path_range, "library declared here");
                            }
                            let mut objc_classes = Vec::new();
                            for class_name in &self.driver.mutable_state.try_read().unwrap().ast.extern_mods[extern_mod].objc_class_references {
                                let class_name = CString::new(class_name.clone()).unwrap();
                                let class_ptr = unsafe { objc::runtime::objc_getClass(class_name.as_ptr()) };
                                objc_classes.push(class_ptr as *const c_void);
                            }
                            CachedLib {
                                base,
                                objc_classes
                            }
                        });
                        Value::from_usize(cache.objc_classes[index] as usize)
                    },
                    #[cfg(not(target_os = "macos"))]
                    InstrKind::ObjcClassRef { .. } => unimplemented!("cannot refer to Objective-C class on a non-macOS platform"),
                    InstrKind::Call(ref call) => {
                        self.execute_call(call, pc)?
                    },
                    InstrKind::Reinterpret(instr, _) => frame.get_val(instr).clone(),
                    InstrKind::Truncate(instr, ref ty) => {
                        let frame = self.stack.last().unwrap();
                        let bytes = frame.get_val(instr).as_bytes_without_driver();
                        let new_size = self.driver.size_of(ty);
                        Value::from_bytes(&bytes[0..new_size])
                    },
                    InstrKind::SignExtend(val, ref dest_ty) => {
                        let frame = self.stack.last().unwrap();
                        let src_ty = func.type_of_val(val);
                        let val = frame.get_val(val);
                        match (src_ty, dest_ty) {
                            (
                                &Type::Int { is_signed: src_is_signed, .. },
                                &Type::Int { width: dest_width, is_signed: dest_is_signed }
                            ) => Value::from_big_int(val.as_big_int(src_is_signed), dest_width, dest_is_signed, self.driver.arch),
                            (_, _) => panic!("Invalid operand types to sign extension")
                        }
                    },
                    InstrKind::ZeroExtend(val, ref dest_ty) => {
                        let frame = self.stack.last().unwrap();
                        let src_ty = func.type_of_val(val);
                        let val = frame.get_val(val);
                        match (src_ty, dest_ty) {
                            (
                                &Type::Int { is_signed: src_is_signed, .. },
                                &Type::Int { width: dest_width, is_signed: dest_is_signed }
                            ) => Value::from_big_int(val.as_big_int(src_is_signed), dest_width, dest_is_signed, self.driver.arch),
                            (_, _) => panic!("Invalid operand types to zero extension")
                        }
                    },
                    InstrKind::FloatCast(instr, ref ty) => {
                        let frame = self.stack.last().unwrap();
                        let val = frame.get_val(instr);
                        match (val.as_bytes_without_driver().len(), self.driver.size_of(ty)) {
                            (x, y) if x == y => val.clone(),
                            (4, 8) => Value::from_f64(val.as_f32() as f64),
                            (8, 4) => Value::from_f32(val.as_f64() as f32),
                            (4, _) | (8, _) => panic!("Unexpected destination float cast type size"),
                            (_, 4) | (_, 8) => panic!("Unexpected source float cast type size"),
                            (_, _) => panic!("Unexpected float cast type sizes"),
                        }
                    },
                    InstrKind::FloatToInt(op, ref dest_ty) => {
                        let frame = self.stack.last().unwrap();
                        let val = frame.get_val(op);
                        let src_ty = func.type_of_val(op);
                        let src_size = self.driver.size_of(src_ty);

                        match dest_ty {
                            &Type::Int { width, is_signed } => {
                                let big_int = if is_signed {
                                    let int = match src_size * 8 {
                                        32 => val.as_f32() as i64,
                                        64 => val.as_f64() as i64,
                                        _ => panic!("Invalid float size"),
                                    };
                                    BigInt::from(int)
                                } else {
                                    let int = match src_size * 8 {
                                        32 => val.as_f32() as u64,
                                        64 => val.as_f64() as u64,
                                        _ => panic!("Invalid float size"),
                                    };
                                    BigInt::from(int)
                                };
                                Value::from_big_int(big_int, width, is_signed, self.driver.arch)
                            },
                            _ => panic!("Invalid destination type in float to int cast: {:?}", dest_ty),
                        }
                    }
                    InstrKind::IntToFloat(op, ref dest_ty) => {
                        let frame = self.stack.last().unwrap();
                        let val = frame.get_val(op);
                        let src_ty = func.type_of_val(op);
                        let dest_size = self.driver.size_of(dest_ty);
                        match src_ty {
                            &Type::Int { is_signed, .. } => {
                                let big_int = val.as_big_int(is_signed);
                                if is_signed {
                                    let int: i64 = big_int.try_into().unwrap();
                                    match dest_size * 8 {
                                        32 => Value::from_f32(int as _),
                                        64 => Value::from_f64(int as _),
                                        _ => panic!("Invalid destination size in int to float cast"),
                                    }
                                } else {
                                    let int: u64 = big_int.try_into().unwrap();
                                    match dest_size * 8 {
                                        32 => Value::from_f32(int as _),
                                        64 => Value::from_f64(int as _),
                                        _ => panic!("Invalid destination size in int to float cast"),
                                    }
                                }
                            },
                            _ => panic!("Invalid source type in int to float cast: {:?}", src_ty),
                        }
                    }
                    InstrKind::Load(location) => {
                        let frame = self.stack.last().unwrap();
                        let ty = func.type_of_instr(next_instr);
                        let ty = frame.canonicalize_type(ty);
                        let size = self.driver.size_of(&ty);
                        let frame = self.stack.last_mut().unwrap();
                        frame.get_val(location).load(size)
                    },
                    InstrKind::Store { location, value } => {
                        let val = frame.get_val(value).clone();
                        let frame = self.stack.last_mut().unwrap();
                        let result = frame.get_val_mut(location);
                        result.store(val);
                        Value::Nothing
                    },
                    InstrKind::AddressOfStatic(statik) => {
                        if let InterpMode::CompileTime = INTERP.read().unwrap().mode {
                            panic!("Can't access static at compile time!");
                        }
                        let static_value = Value::from_const(&self.driver.mir.statics[statik].val.clone(), self.driver);
                        let mut interp = INTERP.write().unwrap();
                        let statik = interp.statics.entry(statik)
                            .or_insert(static_value)
                            .as_bytes_without_driver();
                        Value::UnownedPointer(UnownedPointer { allocation: &*statik, offset: 0 })
                    },
                    InstrKind::Pointer { value, is_mut } => {
                        let ty = frame.get_val(value).as_ty().ptr_with_mut(is_mut);
                        Value::from_new_internal(ty, self.driver)
                    },
                    InstrKind::FunctionTy { ref param_tys, has_c_variadic_param, ret_ty } => {
                        let param_tys = param_tys.iter()
                            .map(|&ty| frame.get_val(ty).as_ty())
                            .collect();
                        let ret_ty = frame.get_val(ret_ty).as_ty();
                        let ty = Type::Function(FunctionType { param_tys, has_c_variadic_param, return_ty: Box::new(ret_ty) });
                        Value::from_new_internal(ty, self.driver)
                    }
                    InstrKind::Struct { ref fields, id } => {
                        let mut field_tys = Vec::new();
                        for &field in fields {
                            field_tys.push(frame.get_val(field).as_ty());
                        }
                        let strukt = StructType {
                            field_tys,
                            identity: id,
                        };
                        Value::from_new_internal(Type::Struct(strukt), &self.driver)
                    },
                    InstrKind::Enum { ref variants, id } => {
                        if !self.driver.mir.enums.pin().contains_key(&id) {
                            let mut payload_tys = Vec::new();
                            for &variant in variants {
                                payload_tys.push(frame.get_val(variant).as_ty());
                            }
                            let layout = self.driver.layout_enum(&EnumType { payload_tys, identity: id });
                            self.driver.mir.enums.pin().insert(
                                id,
                                layout,
                            );
                        }
                        let payload_tys = self.driver.mir.enums.pin().get(&id).unwrap().payload_tys.to_vec();
                        Value::from_new_internal(Type::Enum(EnumType { identity: id, payload_tys }), self.driver)
                    }
                    InstrKind::StructLit { ref fields, id } => {
                        let frame = self.stack.last().unwrap();
                        let field_tys: Vec<_> = fields.iter()
                            .map(|&field_val| {
                                let ty = func.type_of_val(field_val);
                                frame.canonicalize_type(ty)
                            })
                            .collect();
                        let fields: Vec<_> = fields.iter()
                            .map(|&instr| frame.get_val(instr).clone())
                            .collect();
                        let strukt = StructType {
                            field_tys,
                            identity: id,
                        };
                        self.driver.eval_struct_lit(&strukt, fields.into_iter())
                    },
                    InstrKind::Variant { enuum, index, payload } => {
                        let payload = frame.get_val(payload).clone();
                        Value::from_variant(self.driver, enuum, index, payload)
                    },
                    InstrKind::PayloadAccess { val, variant_index: _ } => {
                        let enum_ty = func.type_of_val(val).as_enum().unwrap();
                        let enum_val = frame.get_val(val).as_enum(enum_ty, self.driver);
                        enum_val.payload
                    },
                    InstrKind::DiscriminantAccess { val } => {
                        let enum_ty = func.type_of_val(val).as_enum().unwrap();
                        let enuum = frame.get_val(val).as_enum(enum_ty, self.driver);
                        Value::from_u32(enuum.discriminant)
                    },
                    InstrKind::DirectFieldAccess { val, index } => {
                        let frame = self.stack.last().unwrap();
                        let bytes = frame.get_val(val).as_bytes_without_driver();
                        let strukt = match func.type_of_val(val) {
                            Type::Struct(strukt) => strukt,
                            _ => panic!("Can't directly get field of non-struct"),
                        };
                        let layout = self.driver.layout_struct(strukt);
                        let size = self.driver.size_of(&strukt.field_tys[index]);
                        let offset = layout.field_offsets[index];
                        Value::from_bytes(&bytes[offset..][..size])
                    },
                    InstrKind::IndirectFieldAccess { val, index } => {
                        let addr = frame.get_val(val).as_allocation();
                        let base_ty = &func.type_of_val(val).deref().unwrap().ty;
                        let strukt = match base_ty {
                            Type::Struct(strukt) => strukt,
                            _ => panic!("Can't directly get field of non-struct"),
                        };
                        let offset = self.driver.layout_struct(strukt).field_offsets[index];
                        Value::from_allocation(addr + offset)
                    },
                    InstrKind::InternalFieldAccess { val, field } => {
                        let val = frame.get_val(val).as_internal();
                        match (val, field) {
                            (InternalValue::StrLit(lit), InternalField::StringLiteral(field)) => {
                                use internal_fields::StringLiteral::*;
                                match field {
                                    length => {
                                        Value::from_usize(lit.as_bytes().len())
                                    },
                                    data => Value::from_cstr(lit),
                                }
                            },
                            pair => unimplemented!("unimplemented internal field access: {:?}", pair),
                        }
                    },
                    InstrKind::Invalid => panic!("Must not have invalid instruction in an interpreted function!"),
                },
                ProgramCounter::Terminator(block) => {
                    let val = match func.blocks[block].terminator.as_ref().unwrap().clone() {
                        TerminatorKind::Ret(instr) => {
                            let val = frame.get_val(instr).clone();
                            Some(val)
                        },
                        TerminatorKind::Jump(ref target) => {
                            self.jump_to(target);
                            None
                        },
                        TerminatorKind::CondBr { condition, ref true_target, ref false_target } => {
                            let condition = frame.get_val(condition).as_bool();
                            let target = if condition { true_target } else { false_target };
                            self.jump_to(target);
                            None
                        },
                        TerminatorKind::SwitchBr { scrutinee, ref cases, ref catch_all_target } => {
                            // TODO: this is a very crude (and possibly slow) way of supporting arbitrary integer scrutinees
                            let scrutinee = frame.get_val(scrutinee).as_bytes_without_driver().clone();
                            let interp = INTERP.read().unwrap();
                            let target = if let Some(table) = interp.switch_cache.get(&block) {
                                table.get(scrutinee.as_ref()).cloned()
                            } else {
                                drop(interp);
                                let mut table = HashMap::new();
                                for case in cases.clone() {
                                    let val = Value::from_const(&case.value, &self.driver);
                                    let val = val.as_bytes_without_driver();
                                    table.insert(val.as_ref().to_owned().into_boxed_slice(), case.target);
                                }
                                INTERP.write().unwrap().switch_cache.entry(block).or_insert(table)
                                    .get(scrutinee.as_ref()).cloned()
                            }.unwrap_or(catch_all_target.clone());

                            self.jump_to(&target);
                            None
                        },
                        TerminatorKind::Call(ref call) => {
                            let Err(err) = self.execute_call(call, pc) else {
                                panic!("terminator call returned normally");
                            };
                            return Err(err)
                        },
                    };
                    return Ok(val);
                },
            }
        };

        let frame = self.stack.last_mut().unwrap();
        frame.pc = match frame.pc {
            ProgramCounter::Instr(instr) => {
                let func = &self.func_cache[frame.func];
                let instr_result = func.instrs[instr].value;
                let next_pc = if let Some(next_instr) = func.instr_nodes[instr].next() {
                    ProgramCounter::Instr(next_instr)
                } else {
                    let block = func.instr_nodes[instr].block.unwrap();
                    ProgramCounter::Terminator(block)
                };
                *frame.get_val_mut(instr_result) = val;
                next_pc
            },
            ProgramCounter::Terminator(_) => panic!("can't get next instruction after a terminator"),
        };
        Ok(None)
    }

    fn execute_call(&mut self, call: &CallKind, pc: ProgramCounter) -> Result<Value> {
        let frame = self.stack.last().unwrap();
        let func = &self.func_cache[frame.func];
        let val = match *call {
            CallKind::Call { ref arguments, ref generic_arguments, func } => {
                let mut copied_args = Vec::new();
                copied_args.reserve_exact(arguments.len());
                for &arg in arguments {
                    copied_args.push(frame.get_val(arg).clone());
                }
                let generic_arguments = generic_arguments.iter()
                    .map(|arg| frame.canonicalize_type(arg))
                    .collect();
                self.call_direct(FunctionRef::Id(func), copied_args, generic_arguments)?
            },
            CallKind::ExternCall { ref arguments, func: callee } => {
                let mut copied_args = Vec::new();
                copied_args.reserve_exact(arguments.len());
                let mut arg_tys = Vec::new();
                arg_tys.reserve_exact(arguments.len());
                for &arg in arguments {
                    copied_args.push(frame.get_val(arg).as_bytes_without_driver().as_ref().to_owned().into_boxed_slice());
                    arg_tys.push(func.type_of_val(arg).clone());
                }
                self.driver.extern_call(callee, copied_args, arg_tys)?
            },
            CallKind::Intrinsic { ref arguments, intr } => {
                let arguments: Vec<&Value> = arguments.iter().map(|&arg| frame.get_val(arg)).collect();
                let intr = self.driver.mutable_state.try_read().unwrap().ast.intrinsics[intr].clone();

                intr.kind.call(self.driver, arguments)
            },
            CallKind::LegacyIntrinsic { ref arguments, intr, .. } => {
                match intr {
                    LegacyIntrinsic::Mult => bin_op!(self, func, arguments, convert, Int | Float, {*}),
                    LegacyIntrinsic::Div => bin_op!(self, func, arguments, convert, Int | Float, {/}),
                    LegacyIntrinsic::Mod => bin_op!(self, func, arguments, convert, Int | Float, {%}),
                    LegacyIntrinsic::Add => bin_op!(self, func, arguments, convert, Int | Float, {+}),
                    LegacyIntrinsic::Sub => bin_op!(self, func, arguments, convert, Int | Float, {-}),
                    LegacyIntrinsic::Less => bin_op!(self, func, arguments, bool_convert, Int | Float, {<}),
                    LegacyIntrinsic::LessOrEq => bin_op!(self, func, arguments, bool_convert, Int | Float, {<=}),
                    LegacyIntrinsic::Greater => bin_op!(self, func, arguments, bool_convert, Int | Float, {>}),
                    LegacyIntrinsic::GreaterOrEq => bin_op!(self, func, arguments, bool_convert, Int | Float, {>=}),
                    LegacyIntrinsic::Eq => {
                        let ty = func.type_of_val(arguments[0]);
                        match ty {
                            Type::Enum(_) => {
                                assert_eq!(arguments.len(), 2);
                                let frame = self.stack.last().unwrap();
                                let a = frame.get_val(arguments[0]);
                                let b = frame.get_val(arguments[1]);
                                let a = a.as_big_int(false);
                                let b = b.as_big_int(false);
                                Value::from_bool(a == b)
                            }
                            _ => bin_op!(self, func, arguments, bool_convert, Int | Float | Bool, {==}),
                        }
                    },
                    LegacyIntrinsic::NotEq => {
                        let ty = func.type_of_val(arguments[0]);
                        match ty {
                            Type::Enum(_) => {
                                assert_eq!(arguments.len(), 2);
                                let frame = self.stack.last().unwrap();
                                let a = frame.get_val(arguments[0]);
                                let b = frame.get_val(arguments[1]);
                                let a = a.as_big_int(false);
                                let b = b.as_big_int(false);
                                Value::from_bool(a != b)
                            }
                            _ => bin_op!(self, func, arguments, bool_convert, Int | Float | Bool, {!=}),
                        }
                    },
                    LegacyIntrinsic::BitwiseAnd => bin_op!(self, func, arguments, convert, Int | Bool, {&}),
                    LegacyIntrinsic::BitwiseOr => bin_op!(self, func, arguments, convert, Int | Bool, {|}),
                    LegacyIntrinsic::BitwiseXor => bin_op!(self, func, arguments, convert, Int | Bool, {^}),
                    LegacyIntrinsic::LeftShift => bin_op!(self, func, arguments, convert, Int, {<<}),
                    LegacyIntrinsic::RightShift => bin_op!(self, func, arguments, convert, Int, {>>}),
                    LegacyIntrinsic::LogicalNot => panic!("Unexpected logical not intrinsic, should've been replaced by instruction"),
                    LegacyIntrinsic::Neg => {
                        assert_eq!(arguments.len(), 1);
                        let frame = self.stack.last().unwrap();
                        let arg = arguments[0];
                        let ty = func.type_of_val(arg);
                        let arg = frame.get_val(arg);
                        match *ty {
                            Type::Int { width, is_signed } => {
                                Value::from_big_int(-arg.as_big_int(is_signed), width, is_signed, self.driver.arch)
                            },
                            Type::Float(width) => match width {
                                FloatWidth::W32 => Value::from_f32(-arg.as_f32()),
                                FloatWidth::W64 => Value::from_f64(-arg.as_f64()),
                            },
                            _ => panic!("Unexpected type for intrinsic arguments"),
                        }
                    },
                    LegacyIntrinsic::BitwiseNot => {
                        assert_eq!(arguments.len(), 1);
                        let arg = arguments[0];
                        let ty = func.type_of_val(arg);
                        let arg = frame.get_val(arg);
                        match ty {
                            &Type::Int { width, .. } => {
                                match width {
                                    IntWidth::Pointer | IntWidth::W64 => {
                                        assert_eq!(self.driver.arch.pointer_size(), 64);
                                        Value::from_u64(!arg.as_u64())
                                    },
                                    IntWidth::W32 => Value::from_u32(!arg.as_u32()),
                                    IntWidth::W16 => Value::from_u16(!arg.as_u16()),
                                    IntWidth::W8  => Value::from_u8(!arg.as_u8()),
                                }
                            },
                            _ => panic!("Unexpected type for intrinsic arguments")
                        }
                    },
                    LegacyIntrinsic::Pos => {
                        assert_eq!(arguments.len(), 1);
                        frame.get_val(arguments[0]).clone()
                    },
                    LegacyIntrinsic::Panic => {
                        assert!(arguments.len() <= 1);
                        if INTERP.read().unwrap().mode != InterpMode::TestCompiler {
                            let panic_message = self.panic_message(arguments.first().copied()).to_string();
                            let range = if let ProgramCounter::Instr(instr) = pc {
                                func.source_ranges.get(&instr).copied()
                            } else {
                                None
                            }.unwrap_or_default();
                            self.driver.diag.report_error(panic_message, range, "panic occured here");
                        }
                        return Err(EvalError::Interp);
                    },
                    LegacyIntrinsic::Print => {
                        let frame = self.stack.last().unwrap();
                        assert_eq!(arguments.len(), 1);
                        let id = arguments[0];
                        let val = frame.get_val(id);
                        let ty = func.type_of_val(id);
                        match ty {
                            Type::Pointer(_) => unsafe {
                                let mut ptr = val.as_raw_ptr();
                                while *ptr != 0 {
                                    print!("{}", *ptr as char);
                                    ptr = ptr.offset(1);
                                }
                            },
                            Type::Int { .. } => print!("{}", val.as_u8() as char),
                            _ => panic!("Unexpected type passed to `print`: {:?}", ty),
                        }
                        std::io::stdout().flush().unwrap();
                        Value::Nothing
                    },
                    LegacyIntrinsic::PrintType => {
                        let frame = self.stack.last().unwrap();
                        assert_eq!(arguments.len(), 1);
                        let ty = frame.get_val(arguments[0]).as_ty();
                        let ty = frame.canonicalize_type(&ty);
                        print!("{:?}", ty);
                        Value::Nothing
                    },
                    LegacyIntrinsic::AlignOf => {
                        let frame = self.stack.last().unwrap();
                        assert_eq!(arguments.len(), 1);
                        let ty = frame.get_val(arguments[0]).as_ty();
                        let ty = frame.canonicalize_type(&ty);
                        Value::from_usize(self.driver.align_of(&ty))
                    },
                    LegacyIntrinsic::StrideOf => {
                        let frame = self.stack.last().unwrap();
                        assert_eq!(arguments.len(), 1);
                        let ty = frame.get_val(arguments[0]).as_ty();
                        let ty = frame.canonicalize_type(&ty);
                        Value::from_usize(self.driver.stride_of(&ty))
                    },
                    LegacyIntrinsic::SizeOf => {
                        let frame = self.stack.last().unwrap();
                        assert_eq!(arguments.len(), 1);
                        let ty = frame.get_val(arguments[0]).as_ty();
                        let ty = frame.canonicalize_type(&ty);

                        Value::from_usize(self.driver.size_of(&ty))
                    },
                    LegacyIntrinsic::OffsetOf => {
                        assert_eq!(arguments.len(), 2);
                        let ty = frame.get_val(arguments[0]).as_ty();
                        let field_name = unsafe { CStr::from_ptr(frame.get_val(arguments[1]).as_raw_ptr() as *const _) };
                        let field_name = self.driver.interner.read().unwrap().get(field_name.to_str().unwrap());
                        let mut offset = None;
                        if let Some(field_name) = field_name {
                            match ty {
                                Type::Struct(strukt) => {
                                    let layout = self.driver.layout_struct(&strukt);
                                    for (index, field) in self.driver.mutable_state.try_read().unwrap().ast.structs[strukt.identity].fields.iter().enumerate() {
                                        if field_name == field.name {
                                            offset = Some(layout.field_offsets[index]);
                                            break;
                                        }
                                    }
                                }
                                _ => panic!("Can't get field offset on a non-struct type"),
                            }
                        }
                        let offset = offset.expect("No such field name in call to offset_of");
                        Value::from_usize(offset)
                    },
                    LegacyIntrinsic::GetNumArgs => {
                        Value::from_usize(INTERP.read().unwrap().command_line_args.len())
                    },
                    LegacyIntrinsic::GetArg => {
                        assert_eq!(arguments.len(), 1);
                        let index = frame.get_val(arguments[0]).as_usize();
                        let command_line_args = &INTERP.read().unwrap().command_line_args;
                        Value::from_internal(InternalValue::StrLit(command_line_args[index].clone()))
                    },
                    LegacyIntrinsic::Import => {
                        assert_eq!(arguments.len(), 1);
                        let val = frame.get_val(arguments[0]);
                        let ptr = val.as_raw_ptr();

                        let str = unsafe { CStr::from_ptr(ptr as _) };
                        let path = str.to_str().unwrap();
                        let ProgramCounter::Instr(instr) = pc else {
                            panic!("internal compiler error: import instruction in terminator position?");
                        };
                        let range = self.driver.get_range_with_mir_ctx(instr, Some(func));
                        let (file, _) = self.driver.lookup_file(range).unwrap();
                        let base_path = self.driver.src_map.files[file].location.as_path();
                        let path = base_path
                            .map(|base| base.parent().unwrap().join(path))
                            .unwrap_or_else(|| path.into());
                        let file = self.driver.src_map.add_file_on_disk(path).unwrap();
                        self.driver.parse_file(file).unwrap();

                        let added_module = *self.driver.ast.global_scopes.pin().get(&file).expect("no global scope found for imported module");
                        Value::from_mod(added_module)
                    },
                    _ => panic!("Call to unimplemented intrinsic {:?}", intr),
                }
            },
        };

        Ok(val)
    }
}

pub static INTERP: LazyLock<RwLock<InterpreterGlobalState>> = LazyLock::new(|| RwLock::new(InterpreterGlobalState::new(InterpMode::CompileTime)));

pub fn restart_interp(mode: InterpMode) {
    *INTERP.write().unwrap() = InterpreterGlobalState::new(mode);
}
