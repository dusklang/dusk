use std::sync::{Arc, LazyLock, OnceLock, RwLock};
use string_interner::DefaultStringInterner as StringInterner;

use crate::ast::{Ast, ExprId, GenericCtx, KnownIdents, MutableAst};
use crate::mir::{Const, Mir};
use crate::target::{Arch, OperatingSystem};
use crate::internal_types::InternalFieldDecls;
use crate::source_info::SourceMap;
use crate::type_interner::TypeInterner;
use crate::tir;
use crate::error::DiagnosticReporter;
use crate::mir::FunctionRef;
use crate::type_provider::TypeProvider;
use crate::interpreter::EvalError;

// TODO: finish making all fields on Driver either immutable, or mutable from multiple threads through a shared reference
// The intent is for high-volume mutation during the main passes of the compiler (e.g., creating AST, TIR and MIR) to take place
// in a more efficient data structure outside of Driver, then merged into the shared data structure when ready.

// This derive is here so that I can initialize the global Driver instance with something. It is *not* recommended that
// anyone actually uses `Driver` in its default state.
#[derive(Default)]
pub struct Driver {
    // Constant compiler options
    pub arch: Arch,
    pub os: OperatingSystem,
    // TODO: bitflags
    pub no_core: bool,
    pub mode: CompilerMode,
    pub output_lir: bool,

    // Concurrently-accessible global state (these don't really need to be Arcs, they just are for the time being).
    pub diag: Arc<DiagnosticReporter>,
    pub types: Arc<TypeInterner>,
    pub interner: Arc<RwLock<StringInterner>>,
    pub src_map: Arc<SourceMap>,
    pub mir: Arc<Mir>,
    pub internal_field_decls: OnceLock<InternalFieldDecls>,
    pub ast: Ast,

    // Mutable state
    pub mutable_state: RwLock<DriverMutableState>,
}

#[derive(Default)]
pub struct DriverMutableState {
    pub tir_builder: tir::Builder,
    pub ast: MutableAst,
}

#[derive(Default, Copy, Clone)]
pub enum CompilerMode {
    #[default]
    Compile,
    Run,
    Dls,
    TestCompiler,
}

impl Driver {
    pub fn new(src_map: SourceMap, arch: Arch, os: OperatingSystem, no_core: bool, mode: CompilerMode, output_lir: bool) -> Self {
        let interner: Arc<RwLock<StringInterner>> = Default::default();
        let ast = Ast {
            known_idents: KnownIdents::new(&interner),
            ..Default::default()
        };
        let val = Self {
            arch,
            os,
            output_lir,
            src_map: Arc::new(src_map),
            interner,
            types: Default::default(),
            diag: Default::default(),
            internal_field_decls: Default::default(),
            no_core,
            mode,
            mir: Default::default(),
            ast,

            mutable_state: Default::default(),

        };
        val.mutable_state.try_write().unwrap().ast.generic_ctxs.push(GenericCtx::Blank);
        val
    }
}
impl Driver {
    pub fn eval_expr(&self, expr: ExprId, tp: &dyn TypeProvider) -> Result<Const, EvalError> {
        let func = self.build_standalone_expr(expr, tp).ok_or_else(|| EvalError::MirGeneration)?;
        let function_ref = FunctionRef::Ref(func);
        let val = self.call(function_ref, Vec::new(), Vec::new())?;
        Ok(self.value_to_const(val, tp.ty(expr).clone()))
    }
}

pub static DRIVER: LazyLock<RwLock<Arc<Driver>>> = LazyLock::new(Default::default);
