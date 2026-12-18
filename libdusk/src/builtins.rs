use std::ffi::CString;
use std::mem;
use std::alloc;

use internal_types::ExternParam;
use smallvec::{smallvec, SmallVec};
use num_bigint::BigInt;
use string_interner::DefaultSymbol as Sym;

use crate::index_vec::empty_range;
use crate::interpreter::Pointer;
use crate::interpreter::UnownedPointer;
use crate::{ast, internal_types};
use crate::source_info::SourceRange;
use crate::ast::{ModScopeNs, LegacyIntrinsic, Expr, Decl, VOID_TYPE, ModScopeNsId, NewNamespaceId, ExprId, StaticDecl, InstanceDecl, NewNamespace, ExternFunctionRef, ExternFunction, ParamList};
use crate::ty::{EnumType, LegacyInternalType, Type};
use crate::mir::Const;

use crate::driver::Driver;
use crate::ast::ScopeState;
use crate::autopop::AutoPopStackEntry;
use crate::parser::ParseResult;
use crate::interpreter::INTERP;

use crate::internal_types::{ModuleBuilder, Module, ExternFunctionBuilder};

use dusk_proc_macros::{ef, df, dusk_bridge};

#[dusk_bridge]
impl Driver {
    #[path="compiler.ModuleBuilder"]
    fn new(&self) -> ModuleBuilder {
        let namespace = self.mutable_state.try_write().unwrap().ast.new_namespaces.push(NewNamespace::default());
        ModuleBuilder { namespace }
    }

    #[path="compiler.ModuleBuilder"]
    fn add_usize_constant(&self, #[self] b: ModuleBuilder, name: &'static str, value: usize) {
        let name = self.interner.write().unwrap().get_or_intern(name);
        let builder = self.new_ast_builder();
        let konst = self.add_const_expr(&builder, Const::Int { lit: BigInt::from(value), ty: Type::usize() });
        let ty = self.add_const_ty(&builder, Type::usize());
        let decl_id = self.add_decl(&builder, Decl::Const { assigned_expr: konst, generic_params: empty_range() }, name, Some(ty), SourceRange::default());
        let static_decl = StaticDecl { name, decl: decl_id };
        self.mutable_state.try_write().unwrap().ast.new_namespaces[b.namespace].static_decls.push(static_decl);
    }

    #[path="compiler.ModuleBuilder"]
    fn add_extern_function(&self, #[self] b: ModuleBuilder, func_builder: ExternFunctionBuilder) {
        // TODO: should group functions from the same library into the same ExternMod, and then also de-duplicate functions within the same ExternMod
        // TODO: also, rename ExternMod, since it no longer corresponds to a lexical module in the source code
        let name = self.interner.write().unwrap().get_or_intern(&func_builder.name);
        let builder = self.new_ast_builder();
        let ret_ty = self.add_const_ty(&builder, func_builder.ret_ty);
        let mut param_tys = SmallVec::new();
        for param in func_builder.params {
            let ty = self.add_const_ty(&builder, param.ty);
            param_tys.push(ty);
        }
        let library_path = self.add_const_expr(&builder, Const::StrLit(CString::new(func_builder.lib_name).unwrap()));
        let param_list = ParamList { param_tys: param_tys.clone(), has_c_variadic_param: func_builder.has_variadic_param };
        let func = ExternFunction {
            name: func_builder.name,
            name_range: SourceRange::default(),
            param_list: param_list.clone(),
            return_ty: ret_ty,
        };
        let extern_mod = crate::ast::ExternMod { library_path, imported_functions: vec![func], objc_class_references: Default::default() };
        let extern_mod = self.mutable_state.try_write().unwrap().ast.extern_mods.push(extern_mod);
        let extern_func_ref = ExternFunctionRef {
            extern_mod,
            index: 0,
        };
        let decl_id = self.add_decl(&builder, Decl::FunctionPrototype { param_list, extern_func: Some(extern_func_ref) }, name, Some(ret_ty), SourceRange::default());
        let static_decl = StaticDecl { name, decl: decl_id };
        self.mutable_state.try_write().unwrap().ast.new_namespaces[b.namespace].static_decls.push(static_decl);
    }

    #[path="compiler.ModuleBuilder"]
    fn add_objc_class_ref(&self, #[self] b: ModuleBuilder, class_name: &'static str, lib_name: &'static str) {
        let name = self.interner.write().unwrap().get_or_intern(class_name);
        let builder = self.new_ast_builder();
        let library_path = self.add_const_expr(&builder, Const::StrLit(CString::new(lib_name).unwrap()));
        let extern_mod = crate::ast::ExternMod { library_path, imported_functions: Default::default(), objc_class_references: vec![class_name.to_string()] };
        let extern_mod = self.mutable_state.try_write().unwrap().ast.extern_mods.push(extern_mod);
        let void_ptr = self.add_const_ty(&builder, Type::Void.ptr());
        let decl_id = self.add_decl(&builder, Decl::ObjcClassRef { extern_mod, index: 0 }, name, Some(void_ptr), SourceRange::default());
        let static_decl = StaticDecl { name, decl: decl_id };
        self.mutable_state.try_write().unwrap().ast.new_namespaces[b.namespace].static_decls.push(static_decl);
    }

    #[path="compiler.ModuleBuilder"]
    fn build(&self, #[self] b: ModuleBuilder) -> Module {
        Module(b.namespace)
    }

    #[path="compiler.ExternFunctionBuilder"]
    fn new(&self, name: &'static str, ret_ty: Type, lib_name: &'static str) -> ExternFunctionBuilder {
        ExternFunctionBuilder { name: name.to_string(), ret_ty, lib_name: lib_name.to_string(), params: Default::default(), has_variadic_param: false }
    }

    #[path="compiler.ExternFunctionBuilder"]
    fn add_param(&self, #[self] b: &mut ExternFunctionBuilder, name: &'static str, ty: Type) {
        assert!(!b.has_variadic_param, "no parameters can be added after a variadic parameter");
        b.params.push(ExternParam { name: name.to_string(), ty });
    }

    #[path="compiler.ExternFunctionBuilder"]
    fn add_variadic_param(&self, #[self] b: &mut ExternFunctionBuilder) {
        assert!(!b.has_variadic_param, "a variadic parameter can only be added once");
        b.has_variadic_param = true;
    }

    fn print_int(&self, val: usize) {
        println!("int: {}", val);
    }

    #[ret_ty(void *mut)]
    fn malloc(&self, size: usize) -> UnownedPointer {
        let layout = alloc::Layout::from_size_align(size, 8).unwrap();
        let buf = unsafe { alloc::alloc(layout) };
        let address = buf as usize;
        INTERP.write().unwrap().allocations.insert(address, layout);
        UnownedPointer {
            allocation: std::ptr::slice_from_raw_parts_mut(buf, size),
            offset: 0,
        }
    }

    fn free(&self, #[ty(void *mut)] ptr: Pointer) {
        let ptr = ptr.as_raw_ptr();
        let address = ptr as usize;
        let layout = INTERP.write().unwrap().allocations.remove(&address).unwrap();
        unsafe { alloc::dealloc(ptr, layout) };
    }
}

struct VariantBuilder {
    name: Sym,
    payload_ty: Option<Type>,
}

struct EnumBuilder {
    name: String,
    variants: Vec<VariantBuilder>,
}
impl Drop for EnumBuilder {
    fn drop(&mut self) {
        panic!("Must end enum with Driver::end_enum()");
    }
}

impl Driver {
    pub fn add_prelude(&self, b: &mut ast::Builder) {
        assert!(self.ast.prelude_namespace.get().is_none());
        let prelude_scope = self.mutable_state.try_write().unwrap().ast.new_namespaces.push(NewNamespace::default());
        let prelude_namespace = self.mutable_state.try_write().unwrap().ast.mod_ns.push(
            ModScopeNs {
                scope: prelude_scope,
                parent: None
            }
        );
        let _prelude_scope = b.push_to_scope_stack(prelude_namespace, ScopeState::Mod { id: prelude_scope, namespace: prelude_namespace, extern_mod: None });
        self.ast.prelude_namespace.set(prelude_namespace).unwrap();

        // Add intrinsics to prelude

        // Integers, floats and bool
        let types = [
            Type::u8(), Type::u16(), Type::u32(), Type::u64(), Type::usize(),
            Type::i8(), Type::i16(), Type::i32(), Type::i64(), Type::isize(),
            Type::f32(), Type::f64(), Type::Bool
        ];
        let inout_types = types.clone().into_iter().map(|ty| ty.inout());
        let pointer_tys = types.clone().into_iter()
            .chain(std::iter::once(Type::Void))
            .map(|ty| ty.ptr());
        let mut_pointer_tys = types.clone().into_iter()
            .chain(std::iter::once(Type::Void))
            .map(|ty| ty.mut_ptr());
        let types: Vec<_> = types.iter().map(|ty| self.add_const_ty(b, ty.clone())).collect();
        let inout_types: Vec<_> = inout_types.map(|ty| self.add_const_ty(b, ty)).collect();

        let pointer_tys: Vec<_> = pointer_tys.map(|ty| self.add_const_ty(b, ty.clone())).collect();
        let mut_pointer_tys: Vec<_> = mut_pointer_tys.map(|ty| self.add_const_ty(b, ty.clone())).collect();

        let numerics = &types[0..12];
        let inout_numerics = &inout_types[0..12];
        let signed_numerics = &numerics[5..];
        let integers = &numerics[0..10];
        let inout_integers = &inout_numerics[0..10];

        let boool        = types[12];
        let inout_bool   = inout_types[12];
        let uu8          = types[0];
        let never        = self.add_const_ty(b, Type::Never);
        let uusize       = self.add_const_ty(b, Type::usize());
        let u8_ptr       = self.add_const_ty(b, Type::u8().ptr());
        let type_type    = self.add_const_ty(b, Type::Ty);
        let mod_type     = self.add_const_ty(b, Type::Mod);

        use LegacyIntrinsic::*;
        for &intr in &[Mult, Div, Mod, Add, Sub] {
            for &ty in numerics {
                self.add_intrinsic(b, intr, smallvec![ty, ty], ty, true);
            }
        }
        for &intr in &[MultAssign, DivAssign, ModAssign, AddAssign, SubAssign] {
            for (&inout_ty, &ty) in inout_numerics.iter().zip(numerics) {
                self.add_intrinsic(b, intr, smallvec![inout_ty, ty], VOID_TYPE, true);
            }
        }
        for &intr in &[Less, LessOrEq, Greater, GreaterOrEq] {
            for &ty in numerics {
                self.add_intrinsic(b, intr, smallvec![ty, ty], boool, true);
            }
        }
        for &intr in &[Eq, NotEq] {
            for &ty in types.iter().chain(&pointer_tys).chain(&mut_pointer_tys) {
                self.add_intrinsic(b, intr, smallvec![ty, ty], boool, true);
            }
        }
        for &intr in &[BitwiseAnd, BitwiseOr, BitwiseXor, LeftShift, RightShift] {
            for &ty in integers {
                self.add_intrinsic(b, intr, smallvec![ty, ty], ty, true);
            }
        }
        for &intr in &[AndAssign, OrAssign, XorAssign, LeftShiftAssign, RightShiftAssign] {
            for (&inout_ty, &ty) in inout_integers.iter().zip(integers) {
                self.add_intrinsic(b, intr, smallvec![inout_ty, ty], VOID_TYPE, true);
            }
        }
        for &intr in &[AndAssign, OrAssign, XorAssign] {
            self.add_intrinsic(b, intr, smallvec![inout_bool, boool], VOID_TYPE, true);
        }
        for &ty in integers {
            self.add_intrinsic(b, BitwiseNot, smallvec![ty], ty, true);
        }
        for &intr in &[LogicalAnd, LogicalOr] {
            self.add_intrinsic(b, intr, smallvec![boool, boool], boool, true);
        }
        for &ty in signed_numerics {
            self.add_intrinsic(b, Neg, smallvec![ty], ty, true);
        }
        for &ty in numerics {
            self.add_intrinsic(b, Pos, smallvec![ty], ty, true);
        }
        self.add_intrinsic(b, LogicalNot, smallvec![boool], boool, true);

        self.add_intrinsic(b, Panic, SmallVec::new(), never, true);
        self.add_intrinsic(b, Panic, smallvec![u8_ptr], never, true);

        self.add_intrinsic(b, Print, smallvec![u8_ptr], VOID_TYPE, true);
        self.add_intrinsic(b, Print, smallvec![uu8], VOID_TYPE, true);
        self.add_intrinsic(b, PrintType, smallvec![type_type], VOID_TYPE, true);

        self.add_intrinsic(b, AlignOf, smallvec![type_type], uusize, true);
        self.add_intrinsic(b, SizeOf, smallvec![type_type], uusize, true);
        self.add_intrinsic(b, StrideOf, smallvec![type_type], uusize, true);
        self.add_intrinsic(b, OffsetOf, smallvec![type_type, u8_ptr], uusize, true);

        self.add_intrinsic(b, Import, smallvec![u8_ptr], mod_type, true);

        macro_rules! types {
            ($($ty:ident),+) => {
                $(self.add_constant_type_decl(b, stringify!($ty), Type::$ty());)+
            };
        }

        types!(
            i8, i16, i32, i64, isize,
            u8, u16, u32, u64, usize,
            f32, f64
        );
        self.add_constant_type_decl(b, "never", Type::Never);
        self.add_constant_type_decl(b, "bool", Type::Bool);
        self.add_constant_type_decl(b, "void", Type::Void);
        self.add_constant_type_decl(b, "module", Type::Mod);

        let compiler_module = self.add_module_decl(b, "compiler");
        let string_lit_type = self.add_const_ty(b, Type::LegacyInternal(LegacyInternalType::StringLiteral));
        self.add_constant_type_decl(b, "StringLiteral", Type::LegacyInternal(LegacyInternalType::StringLiteral));

        // Add Platform enum
        let mut platform_enum = self.start_enum("Platform");
        self.add_variant(&mut platform_enum, "windows", None);
        self.add_variant(&mut platform_enum, "linux", None);
        self.add_variant(&mut platform_enum, "macos", None);
        let platform_enum = self.end_enum(b, platform_enum);

        // TODO: brittle
        let index = if cfg!(target_os = "windows") {
            0
        } else if cfg!(target_os = "linux") {
            1
        } else if cfg!(target_os = "macos") {
            2
        } else {
            todo!("unsupported OS");
        };
        self.add_constant_decl(b, "target", Const::Variant { enuum: platform_enum.identity, index, payload_tys: platform_enum.payload_tys.clone() });
        drop(compiler_module);

        let runtime_module = self.add_module_decl(b, "runtime");
        self.add_intrinsic(b, GetNumArgs, smallvec![], uusize, true);
        self.add_intrinsic(b, GetArg, smallvec![uusize], string_lit_type, true);
        drop(runtime_module);

        if !self.no_core {
            self.add_virtual_file_module(b, "core", include_str!("../core/core.dusk")).unwrap();
        }

        internal_types::register(b, self);
        register_bridged_rust_methods(b, self);
    }

    fn add_constant_decl(&self, b: &ast::Builder, name: &str, value: Const) {
        let expr = self.add_const_expr(b, value);
        let name = self.interner.write().unwrap().get_or_intern(name);
        let decl = self.add_decl(b, Decl::Const { assigned_expr: expr, generic_params: empty_range() }, name, None, SourceRange::default());
        self.mod_scoped_decl(
            b,
            StaticDecl {
                name,
                decl,
            }
        );
    }

    fn add_constant_type_decl(&self, b: &ast::Builder, name: &str, ty: Type) {
        self.add_constant_decl(b, name, Const::Ty(ty));
    }

    pub fn add_decl_to_path(&self, b: &ast::Builder, name: &str, path: &str, decl: Decl, explicit_ty: Option<ExprId>) {
        let scope = self.find_or_build_relative_ns_path(b, path);
        let name = self.interner.write().unwrap().get_or_intern(name);
        if let Decl::MethodIntrinsic(id) = decl {
            let decl_id = self.add_decl(b, Decl::Intrinsic(id), name, explicit_ty, SourceRange::default());
            let static_decl = StaticDecl { name, decl: decl_id };
            self.mutable_state.try_write().unwrap().ast.new_namespaces[scope].static_decls.push(static_decl);

            let decl_id = self.add_decl(b, decl, name, explicit_ty, SourceRange::default());
            self.mutable_state.try_write().unwrap().ast.new_namespaces[scope].instance_decls.push(InstanceDecl { decl: decl_id, field_info: None });
        } else {
            let decl_id = self.add_decl(b, decl, name, explicit_ty, SourceRange::default());
            let static_decl = StaticDecl { name, decl: decl_id };
            self.mutable_state.try_write().unwrap().ast.new_namespaces[scope].static_decls.push(static_decl);
        }
    }

    fn add_module_decl(&self, b: &ast::Builder, name: &str) -> AutoPopStackEntry<ScopeState, ModScopeNsId> {
        let mut ms = self.mutable_state.try_write().unwrap();
        let scope = ms.ast.new_namespaces.push(NewNamespace::default());
        let namespace = ms.ast.mod_ns.push(
            ModScopeNs {
                scope,

                // technically this field could be filled with whatever is on the top of the stack, but it doesn't
                // matter because the only thing going in this module will be builtins, which don't refer to anything
                // else by name
                parent: None,
            }
        );
        drop(ms);
        self.add_constant_decl(b, name, Const::Mod(scope));
        b.push_to_scope_stack(namespace, ScopeState::Mod { id: scope, namespace, extern_mod: None })
    }

    pub fn find_or_build_relative_ns_path(&self, b: &ast::Builder, path: &str) -> NewNamespaceId {
        let mut ns = b.find_nearest_mod_scope().unwrap();

        if path.trim().is_empty() {
            return ns;
        }

        for name in path.split('.').map(str::trim) {
            assert!(!name.is_empty());

            let name = self.interner.write().unwrap().get_or_intern(name);
            let ms = self.mutable_state.try_read().unwrap();
            let matching_decls: Vec<&StaticDecl> = ms.ast.new_namespaces[ns].static_decls.iter().filter(|decl| decl.name == name).collect();

            assert!(matching_decls.len() == 1);
            let decl = matching_decls[0];
            let Decl::Const { assigned_expr: expr, .. } = df!(decl.decl.ast) else { panic!("internal compiler error: expected const decl") };
            let Expr::Const(konst) = ef!(@ms, &expr.ast) else { panic!("internal compiler error: expected const expr") };
            ns = match *konst {
                Const::Mod(new_ns) => new_ns,
                Const::Ty(Type::Internal(id)) => self.mutable_state.try_read().unwrap().ast.internal_types[id].namespace,
                _ => panic!("internal compiler error: expected const mod or type"),
            };
        }
        ns
    }

    fn start_enum(&self, name: &str) -> EnumBuilder {
        EnumBuilder { name: name.to_owned(), variants: Default::default() }
    }

    fn add_variant(&self, b: &mut EnumBuilder, name: &str, payload_ty: Option<Type>) {
        let name = self.interner.write().unwrap().get_or_intern(name);
        b.variants.push(VariantBuilder { name, payload_ty });
    }

    fn end_enum(&self, b: &ast::Builder, enum_b: EnumBuilder) -> EnumType {
        let (expr, id) = self.reserve_enum(b);
        let enum_ty = EnumType {
            payload_tys: enum_b.variants.iter().map(|variant| variant.payload_ty.clone().unwrap_or(Type::Void)).collect(),
            identity: id,
        };
        let mut variants = enum_b.variants.iter().enumerate().map(|(i, variant)| {
            let payload_ty = variant.payload_ty.clone().map(|ty| self.add_const_expr(b, Const::Ty(ty)));
            self.variant_decl(b, variant.name, expr, id, i, payload_ty, SourceRange::default())
        }).collect();

        self.add_constant_type_decl(b, &enum_b.name, Type::Enum(enum_ty.clone()));
        self.finish_enum(mem::take(&mut variants), SourceRange::default(), expr, id);
        mem::forget(enum_b);

        enum_ty
    }

    fn add_virtual_file_module(&self, b: &ast::Builder, name: &str, src: &str) -> ParseResult<()>  {
        let file = self.src_map.add_virtual_file(name, src.to_string()).unwrap();
        self.parse_file(file)?;
        let scope = *self.ast.global_scopes.pin().get(&file).expect("no global scope found for virtual file");
        self.add_constant_decl(b, name, Const::Mod(scope));
        Ok(())
    }
}
