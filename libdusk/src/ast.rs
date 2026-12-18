use std::{any, mem};
use std::ffi::CString;
use std::collections::HashMap;
use std::ops::Range;
use std::fmt::Debug;
use std::sync::OnceLock;

use crate::display_adapter;
use crate::pattern_matching::{SwitchScrutineeValueId, PatternMatchingContext};
use crate::index_vec::IndexVec;
use num_bigint::BigInt;
use smallvec::{SmallVec, smallvec};
use string_interner::{DefaultStringInterner as StringInterner, DefaultSymbol as Sym, Symbol};

use crate::mir::{self, Const, ValueKind};
use crate::index_counter::{IndexCounter, ConcurrentIndexCounter};
use crate::source_info::{SourceFileId, SourceRange};
use crate::internal_types::InternalField;

use crate::builtins::IntrinsicKind;
use crate::ty::{Type, InternalType, InternalTypeId};
use crate::autopop::{AutoPopStack, AutoPopStackEntry};
use crate::driver::Driver;
use crate::error::Error;
use crate::index_vec::*;
use crate::builder::{BinOp, UnOp};
use crate::source_info::ToSourceRange;

use dusk_proc_macros::*;

// TODO: build AST directly in a Segment inside of ast::Builder. Then, when done with the ast::Builder, explicitly commit its segment into something
// like a ConcurrentIndexVec<SegmentId, Segment>. It should be possible to lookup any AST data structure you want via something like
// `driver.mutable_state.try_read().unwrap().ast.exprs(expr)`, where expr is an ExprId, where ExprId would then consist of (SegmentId, LocalExprId).

define_index_type!(pub struct SegmentId = u32;);
define_index_type!(pub struct ExprId = u32;);
define_index_type!(pub struct DeclRefId = u32;);
define_index_type!(pub struct ImperScopeId = u32;);
define_index_type!(pub struct CastId = u32;);
define_index_type!(pub struct DeclId = u32;);
define_index_type!(pub struct ItemId = u32;);
define_index_type!(pub struct NewNamespaceId = u32;);
define_index_type!(pub struct StructId = u32;);
define_index_type!(pub struct StructLitId = u32;);
define_index_type!(pub struct EnumId = u32;);
define_index_type!(pub struct PatternMatchingContextId = u32;);
define_index_type!(pub struct StoredDeclId = u32;);
define_index_type!(pub struct ImperScopeNsId = u32;);
define_index_type!(pub struct ModScopeNsId = u32;);
define_index_type!(pub struct ExtendBlockNsId = u32;);
define_index_type!(pub struct ConditionNsId = u32;);
define_index_type!(pub struct GenericContextNsId = u32;);
define_index_type!(pub struct GenericParamId = u32;);
define_index_type!(pub struct TypeVarId = u32;);
define_index_type!(pub struct ExternModId = u32;);
define_index_type!(pub struct ExtendBlockId = u32;);
define_index_type!(pub struct GenericCtxId = u32;);
define_index_type!(pub struct LoopId = u32;);
define_index_type!(pub struct IntrinsicId = u32;);
define_ast_index_type!(pub struct AttrId = u32;);
define_index_type!(pub struct AstContextId = u32;);

#[derive(Debug, Clone)]
pub struct FieldAssignment {
    pub name: Sym,
    pub expr: ExprId,
}

/// A declaration in local (imperative) scope
#[derive(Debug, Clone, Copy)]
pub struct ImperScopedDecl {
    pub name: Sym,
    pub id: DeclId,
}

#[derive(Debug)]
pub struct ImperScopeNs {
    pub decls: Vec<ImperScopedDecl>,
    pub parent: Option<Namespace>,
}

#[derive(Debug)]
pub struct ModScopeNs {
    pub scope: NewNamespaceId,
    pub parent: Option<Namespace>,
}

#[derive(Debug)]
pub struct ExtendBlockNs {
    pub parent: Option<Namespace>,
}

#[derive(Debug)]
pub struct ConditionNs {
    /// The function that this condition namespace refers to
    /// NOTE: updated to the correct value after parsing the function
    pub func: DeclId,
    pub parent: Option<Namespace>,
}

#[derive(Debug)]
pub struct FnDeclParamsNs {
    /// The function decl that this function decl params namespace refers to
    /// NOTE: updated to the correct value after parsing the function
    pub func: DeclId,
    pub parent: Option<Namespace>,
}

#[derive(Debug)]
pub struct GenericContextNs {
    pub generic_params: Range<DeclId>,
    pub parent: Option<Namespace>,
}

#[derive(Debug)]
pub struct FieldInfo {
    pub struct_id: StructId,
    pub field_index: usize,
}

#[derive(Debug)]
pub struct InstanceDecl {
    pub decl: DeclId,
    pub field_info: Option<FieldInfo>,
}

#[derive(Debug)]
pub struct StaticDecl {
    pub decl: DeclId,
    pub name: Sym,
}

#[derive(Debug, Default)]
pub struct NewNamespace {
    // TODO: store decls as groups of overloads, which is probably more efficient

    // For fields & instance methods
    pub instance_decls: Vec<InstanceDecl>,
    // For enum variants, static methods and mod-scoped decls
    pub static_decls: Vec<StaticDecl>,

    // NOTE: below TODO comment copied from former `ModScope` type
    //      TODO: ideally, names declared below a `use modulename.*` should take precedence over conflicting names in
    //      `modulename`, while names declared inside `modulename` should take precedence over names declared before the
    //      `use`.

    // TODO: replace with a Vec of `NewNamespaceId` or something similar
    pub blanket_uses: Vec<Namespace>,
}

#[derive(Debug)]
pub struct ImperScope {
    pub items: Vec<ScopedItem>,
    pub terminal_expr: ExprId,
}

#[derive(Debug, Copy, Clone)]
pub enum Namespace {
    Imper { scope: ImperScopeNsId, end_offset: usize },
    Mod(ModScopeNsId),
    ExtendBlock(ExtendBlockNsId),
    MemberRef { base_expr: ExprId, },
    GenericContext(GenericContextNsId),

    /// Includes the parameters of the function
    Requirement(ConditionNsId),
    /// Includes the parameters of the function, and a magic "return_value" value
    Guarantee(ConditionNsId),
    Invalid,
}

#[derive(Debug)]
pub struct DeclRef {
    pub name: Sym,
    pub namespace: Namespace,
    pub expr: ExprId,
}

#[derive(Debug, Clone)]
pub struct ExtendBlock {
    pub extendee: ExprId,
    pub static_methods: Vec<DeclId>,
    pub instance_methods: Vec<DeclId>,
}

impl ExtendBlock {
    fn new(extendee: ExprId) -> Self {
        Self {
            extendee,
            static_methods: Default::default(),
            instance_methods: Default::default(),
        }
    }
}

#[derive(Debug)]
pub struct ExternMod {
    pub library_path: ExprId,
    pub imported_functions: Vec<ExternFunction>,
    pub objc_class_references: Vec<String>,
}

impl ExternMod {
    pub fn new(library_path: ExprId) -> Self {
        Self {
            library_path,
            imported_functions: Vec::new(),
            objc_class_references: Vec::new(),
        }
    }
}

#[derive(Debug)]
pub struct ExternFunction {
    pub name: String,
    pub name_range: SourceRange,
    pub param_list: ParamList,
    pub return_ty: ExprId,
}

#[derive(Debug, Clone, Copy, PartialEq)]
pub struct ExternFunctionRef {
    pub extern_mod: ExternModId,
    pub index: usize,
}

#[derive(Debug)]
pub enum GenericCtx {
    Blank,
    Decl {
        parameters: Range<GenericParamId>,
        parent: GenericCtxId,
    },
    DeclRef {
        id: DeclRefId,
        parent: GenericCtxId,
    },
}

#[derive(Debug, Clone)]
pub enum Expr {
    Void,
    Error,
    IntLit { lit: BigInt },
    DecLit { lit: f64 },
    StrLit { lit: CString },
    CharLit { lit: i8 },
    BoolLit { lit: bool },
    Const(Const),
    DeclRef { id: DeclRefId, explicit_generic_args: Option<Vec<ExprId>> },
    Call { callee: ExprId, arguments: SmallVec<[ExprId; 2]> },
    AddrOf { expr: ExprId, is_mut: bool },
    /// Transforms type into pointer type
    Pointer { expr: ExprId, is_mut: bool },
    FunctionTy { param_tys: Vec<ExprId>, has_c_variadic_param: bool, ret_ty: ExprId },
    Deref(ExprId),
    Set { lhs: ExprId, rhs: ExprId },
    Do { scope: ImperScopeId },
    If { condition: ExprId, then_scope: ImperScopeId, else_scope: Option<ImperScopeId> },
    While { loop_id: LoopId, condition: ExprId, scope: ImperScopeId },
    For { loop_id: LoopId, binding: DeclId, lower_bound: ExprId, upper_bound: ExprId, scope: ImperScopeId },
    Break(Option<LoopId>),
    Continue(Option<LoopId>),
    Switch {
        scrutinee: ExprId,
        context: PatternMatchingContextId,
        cases: Vec<SwitchCase>,
    },
    Cast { expr: ExprId, ty: ExprId, cast_id: CastId },
    Ret { expr: ExprId, decl: Option<DeclId> },
    Mod { id: NewNamespaceId, extern_library_path: Option<ExprId> },
    Struct(StructId),
    Enum(EnumId),
    StructLit {
        ty: ExprId,
        fields: Vec<FieldAssignment>,
        id: StructLitId,
    },
    ExtendBlock { extendee: ExprId, id: ExtendBlockId },
}

#[derive(Copy, Clone, Debug)]
pub enum Item {
    Expr(ExprId),
    Decl(DeclId),
    Attr(GlobalAttrId),
}

#[derive(Copy, Clone, Debug)]
pub enum ScopedItem {
    Expr { expr: ExprId, has_semicolon: bool },
    Decl(DeclId),
}

impl From<ExprId> for Item {
    fn from(expr: ExprId) -> Self {
        Item::Expr(expr)
    }
}

impl From<DeclId> for Item {
    fn from(decl: DeclId) -> Self {
        Item::Decl(decl)
    }
}

impl From<GlobalAttrId> for Item {
    fn from(attr: GlobalAttrId) -> Self {
        Item::Attr(attr)
    }
}

#[derive(Default, Debug, Clone)]
pub struct ParamList {
    pub param_tys: SmallVec<[ExprId; 2]>,
    pub has_c_variadic_param: bool,
}

#[derive(Debug, Clone)]
pub enum Decl {
    Function {
        param_tys: SmallVec<[ExprId; 2]>,
        params: Range<DeclId>,
        scope: ImperScopeId,
        generic_params: Range<GenericParamId>,
    },
    FunctionPrototype {
        param_list: ParamList,
        extern_func: Option<ExternFunctionRef>,
    },
    ObjcClassRef { extern_mod: ExternModId, index: usize },
    Stored { id: StoredDeclId, is_mut: bool, root_expr: ExprId, },
    PatternBinding { context: PatternMatchingContextId, scrutinee: SwitchScrutineeValueId, root_scrutinee: ExprId, is_mut: bool,  },
    LoopBinding { id: StoredDeclId, is_mut: bool }, // The `i` in `for i in 0..100 {}`
    Parameter {
        /// Parameter index within the function
        index: usize,
    },
    LegacyIntrinsic { intr: LegacyIntrinsic, param_tys: SmallVec<[ExprId; 2]>, function_like: bool },
    Intrinsic(IntrinsicId),
    MethodIntrinsic(IntrinsicId),
    Static(ExprId),
    Const {
        assigned_expr: ExprId,
        generic_params: Range<GenericParamId>,
    },
    Field { strukt: StructId, index: usize },
    InternalField(InternalField),
    Variant { enuum: EnumId, index: usize, payload_ty: Option<ExprId>, },
    /// The magic `return_value` declaration, for use in `@guarantees` attributes
    ReturnValue,
    GenericParam(GenericParamId),
}

#[derive(Debug)]
pub struct FieldDecl {
    pub decl: DeclId,
    pub name: Sym,
    pub ty: ExprId,
}

#[derive(Debug, Clone, Copy)]
pub struct VariantDecl {
    pub decl: DeclId,
    pub name: Sym,
    pub enuum: ExprId,
    pub payload_ty: Option<ExprId>,
}

#[derive(Debug)]
pub struct Struct {
    pub fields: Vec<FieldDecl>,
    pub namespace: NewNamespaceId,
}

#[derive(Debug)]
pub struct Enum {
    pub variants: Vec<VariantDecl>,
    pub namespace: NewNamespaceId,
}

#[derive(Debug, Clone,)]
pub struct SwitchCase {
    pub pattern: Pattern,
    pub scope: ImperScopeId,
    pub scope_range: SourceRange,
}

#[derive(Debug, Clone, Copy, Eq, PartialEq)]
pub struct Ident {
    pub symbol: Sym,
    pub range: SourceRange,
}

#[derive(Debug, Clone)]
pub struct Pattern {
    pub kind: PatternKind,
    pub scrutinee: SwitchScrutineeValueId,
}

#[derive(Debug, Clone)]
pub enum PatternKind {
    ContextualMember {
        name: Ident,
        range: SourceRange,
        payload: Option<Box<Pattern>>,
    },
    NamedCatchAll {
        name: Ident,
        binding_decl: DeclId,
    },
    AnonymousCatchAll(SourceRange),
    IntLit {
        value: u64,
        range: SourceRange,
    },
}

#[derive(Copy, Clone, Debug, PartialEq, Eq)]
pub enum LegacyIntrinsic {
    Mult,
    Div,
    Mod,
    Add,
    Sub,
    Less,
    LessOrEq,
    Greater,
    GreaterOrEq,
    Eq,
    NotEq,
    BitwiseAnd,
    BitwiseOr,
    BitwiseNot,
    BitwiseXor,
    LeftShift,
    RightShift,
    LogicalAnd,
    LogicalOr,
    LogicalNot,
    Neg,
    Pos,

    // modify-assignment operators
    MultAssign,
    DivAssign,
    ModAssign,
    AddAssign,
    SubAssign,
    AndAssign,
    OrAssign,
    XorAssign,
    LeftShiftAssign,
    RightShiftAssign,

    Panic,
    Print,
    SizeOf,
    StrideOf,
    AlignOf,
    OffsetOf,
    PrintType,
    Import,

    GetNumArgs, // runtime.get_num_args()
    GetArg,     // runtime.get_arg(usize)
}

impl LegacyIntrinsic {
    pub fn name(&self) -> &str {
        use LegacyIntrinsic::*;
        match self {
            Mult => "*",
            Div => "/",
            Mod => "%",
            Add => "+",
            Sub => "-",
            Less => "<",
            LessOrEq => "<=",
            Greater => ">",
            GreaterOrEq => ">=",
            Eq => "==",
            NotEq => "!=",
            BitwiseAnd => "&",
            BitwiseOr => "|",
            BitwiseXor => "^",
            BitwiseNot => "~",
            LeftShift => "<<",
            RightShift => ">>",
            LogicalAnd => "&&",
            LogicalOr => "||",
            LogicalNot => "!",
            Neg => "-",
            Pos => "+",

            MultAssign => "*=",
            DivAssign => "/=",
            ModAssign => "%=",
            AddAssign => "+=",
            SubAssign => "-=",
            AndAssign => "&=",
            OrAssign => "|=",
            XorAssign => "^=",
            LeftShiftAssign => "<<=",
            RightShiftAssign => ">>=",

            Panic => "panic",
            Print => "print",
            Import => "import",

            PrintType => "print_type",
            AlignOf => "align_of",
            SizeOf => "size_of",
            StrideOf => "stride_of",
            OffsetOf => "offset_of",

            GetNumArgs => "get_num_args",
            GetArg => "get_arg",
        }
    }
}

pub const THE_ONE_SEGMENT: SegmentId = SegmentId::new(0);
pub const VOID_EXPR: ExprId = ExprId::new(0);
pub const VOID_EXPR_ITEM: ItemId = ItemId::new(0);
pub const ERROR_EXPR: ExprId = ExprId::new(1);
pub const VOID_TYPE: ExprId = ExprId::new(2);
pub const TYPE_TYPE: ExprId = ExprId::new(3);
pub const ERROR_TYPE: ExprId = ExprId::new(4);
pub const RETURN_VALUE_DECL: DeclId = DeclId::new(0);
pub const BLANK_GENERIC_CTX: GenericCtxId = GenericCtxId::new(0);
impl Default for GenericCtxId {
    fn default() -> Self { BLANK_GENERIC_CTX }
}

#[derive(Clone, Copy, Debug)]
pub enum CompilerTestCondition {
    Success,
    Failure,
}

#[derive(Debug, Clone)]
pub enum Attribute {
    Requires(ExprId),
    Guarantees(ExprId),
    Comptime,
    CompilerTest {
        condition: CompilerTestCondition,
        condition_range: Option<SourceRange>,
        arguments: Vec<ExprId>,
    },

    Error(Option<Ident>),
}

#[derive(Clone, Copy)]
pub enum SelfParameterKind {
    Owned,
    Ptr,
    MutPtr,
}

#[derive(Clone, Copy)]
pub struct SelfParameter {
    pub kind: SelfParameterKind,
    pub self_ty: ExprId,
}

#[derive(Default, Debug)]
pub struct AstContext {
    pub attrs: IndexVec<AttrId, Attribute>,
    pub attr_to_items: IndexVec<AttrId, ItemId>,
}

#[derive(Copy, Clone)]
pub struct GlobalAstId<LocalId: Idx> {
    pub ctx: AstContextId,
    pub id: LocalId,
}

#[derive(Default)]
pub struct Ast {
    pub known_idents: KnownIdents,
    pub prelude_namespace: OnceLock<ModScopeNsId>,

    pub global_scopes: papaya::HashMap<SourceFileId, NewNamespaceId>,
    pub bridged_types: papaya::HashMap<any::TypeId, Type>,
    pub generic_arg_type_variables: papaya::HashMap<(DeclRefId, GenericParamId), TypeVarId>,
    pub debug_marked_exprs: papaya::HashSet<ExprId>,
    pub type_vars: ConcurrentIndexCounter<TypeVarId>,

    pub attrs: ConcurrentIndexVec<GlobalAttrId, GlobalAstId<AttrId>>,

    pub ctxs: ConcurrentIndexVec<AstContextId, OnceLock<AstContext>>,
}

#[derive(Default)]
pub struct MutableAst {
    pub items: IndexVec<ItemId, Item>,
    pub exprs: IndexVec<ExprId, Expr>,
    pub source_ranges: IndexVec<ItemId, SourceRange>,
    pub decl_refs: IndexVec<DeclRefId, DeclRef>,
    pub decls: IndexVec<DeclId, Decl>,
    pub decl_attributes: HashMap<DeclId, Vec<GlobalAttrId>>, // TODO: use local AttrIds here, once DeclId becomes local
    pub decl_self_parameters: IndexVec<DeclId, Option<SelfParameter>>,
    pub attr_targets: HashMap<GlobalAttrId, DeclId>,         // TODO: use local AttrIds here, once DeclId becomes local
    pub expr_to_items: IndexVec<ExprId, ItemId>,
    pub decl_to_items: IndexVec<DeclId, ItemId>,
    pub names: IndexVec<DeclId, Sym>,
    pub explicit_tys: IndexVec<DeclId, Option<ExprId>>,
    pub intrinsics: IndexVec<IntrinsicId, IntrinsicInfo>,
    pub imper_scopes: IndexVec<ImperScopeId, ImperScope>,
    pub imper_ns: IndexVec<ImperScopeNsId, ImperScopeNs>,
    pub mod_ns: IndexVec<ModScopeNsId, ModScopeNs>,
    pub extend_block_ns: IndexVec<ExtendBlockNsId, ExtendBlockNs>,
    pub condition_ns: IndexVec<ConditionNsId, ConditionNs>,
    pub generic_context_ns: IndexVec<GenericContextNsId, GenericContextNs>,
    pub new_namespaces: IndexVec<NewNamespaceId, NewNamespace>,
    pub cast_counter: IndexCounter<CastId>,
    pub internal_types: IndexVec<InternalTypeId, InternalType>,
    pub structs: IndexVec<StructId, Struct>,
    pub enums: IndexVec<EnumId, Enum>,
    pub pattern_matching_contexts: IndexVec<PatternMatchingContextId, PatternMatchingContext>,
    pub extern_mods: IndexVec<ExternModId, ExternMod>,
    pub extend_blocks: IndexVec<ExtendBlockId, ExtendBlock>,
    pub struct_lits: IndexCounter<StructLitId>,
    pub expr_to_type_vars: IndexVec<ExprId, TypeVarId>,
    pub generic_ctxs: IndexVec<GenericCtxId, GenericCtx>,
    pub item_generic_ctxs: IndexVec<ItemId, GenericCtxId>,
    pub generic_params: IndexCounter<GenericParamId>,
}

#[derive(Default)]
#[allow(unused)]
struct Segment {
}

pub struct Builder<'ast> {
    fn_decl_stack: Vec<FnDeclState>,
    scope_stack: AutoPopStack<ScopeState>,
    generic_ctx_stack: AutoPopStack<GenericCtxId>,
    imper_roots: IndexVec<ImperRootId, ImperRoot>,

    ctx: AstContext,
    ctx_id: AstContextId,
    ast: &'ast Ast,
}

impl Builder<'_> {
    fn make_global_ref<LocalId: Idx>(&self, local_id: LocalId) -> GlobalAstId<LocalId> {
        GlobalAstId {
            ctx: self.ctx_id,
            id: local_id
        }
    }
}

impl Drop for Builder<'_> {
    fn drop(&mut self) {
        self.ast.ctxs[self.ctx_id].set(mem::take(&mut self.ctx)).unwrap();
    }
}

define_index_type!(pub struct ImperRootId = u32;);

// TODO: switch to AOS here
#[derive(Debug, Clone)]
pub struct GenericParamList {
    pub names: SmallVec<[Sym; 1]>,
    pub ids: Range<GenericParamId>,
    pub ranges: SmallVec<[SourceRange; 1]>,
}

#[derive(Clone)]
pub struct IntrinsicInfo {
    pub param_tys: SmallVec<[ExprId; 2]>,
    pub ret_ty: Type,
    pub kind: IntrinsicKind,
}

impl Driver {
    pub fn create_decls_for_generic_param_list(&self, b: &Builder, list: &GenericParamList) -> Range<DeclId> {
        assert_eq!(list.names.len(), list.ids.end - list.ids.start);
        assert_eq!(list.names.len(), list.ranges.len());
        self.mutable_state.write().unwrap().ast.decls.reserve(list.names.len());
        let first_generic_param = self.mutable_state.write().unwrap().ast.decls.next_idx();
        for ((param, &name), &range) in range_iter(list.ids.clone()).zip(&list.names).zip(&list.ranges) {
            self.add_decl(b, Decl::GenericParam(param), name, Some(VOID_TYPE), range);
        }
        let last_generic_param = self.mutable_state.write().unwrap().ast.decls.next_idx();
        first_generic_param..last_generic_param
    }
}

impl Default for GenericParamList {
    fn default() -> Self {
        Self {
            names: SmallVec::new(),
            ids: empty_range(),
            ranges: SmallVec::new(),
        }
    }
}

#[derive(Debug, Clone, Copy)]
pub struct BufferedStmt {
    expr: ExprId,
    has_semicolon: bool,
}

#[derive(Debug, Clone, Copy)]
pub enum ScopeState {
    Imper {
        id: ImperScopeId,
        // TODO: choose `namespace` or `ns` and use it consistently for all variants of this enum
        namespace: ImperScopeNsId,
        stmt_buffer: Option<BufferedStmt>,
        root: ImperRootId,
    },
    Mod {
        id: NewNamespaceId,
        namespace: ModScopeNsId,
        extern_mod: Option<ExternModId>,
    },
    ExtendBlock {
        namespace: ExtendBlockNsId,
        id: ExtendBlockId,
        extendee: ExprId,
    },
    GenericContext(GenericContextNsId),
    Condition {
        ns: ConditionNsId,
        condition_kind: ConditionKind,
    },
}

#[derive(Debug, Default)]
struct ImperRoot {
    stored_decl_counter: IndexCounter<StoredDeclId>,
    loop_stack: AutoPopStack<LoopState>,
    loop_counter: IndexCounter<LoopId>,
}

#[derive(Debug)]
struct FnDeclState {
    scope: Option<ImperScopeId>,
    params: Range<DeclId>,
    generic_params: Range<DeclId>,
    id: DeclId,
    imper_scope_stack: u32,
}

macro_rules! declare_known_idents {
    ($($name:ident $(= $assignment:expr)?),*) => {
        #[derive(Debug)]
        pub struct KnownIdents {
            $(pub $name: Sym),*
        }

        impl Default for KnownIdents {
            fn default() -> Self {
                Self::uninit()
            }
        }

        impl KnownIdents {
            fn uninit() -> Self {
                KnownIdents {
                    $($name: Sym::try_from_usize((u32::MAX - 1) as usize).unwrap()),*
                }
            }

            pub fn new(interner: &std::sync::RwLock<StringInterner>) -> Self {
                let mut interner = interner.write().unwrap();
                KnownIdents {
                    $(
                        $name: declare_known_idents!(@init interner, $name $(= $assignment)?)
                    ),*
                }
            }
        }
    };
    (@init $interner:expr, $name:ident = $assignment:expr) => {
        $interner.get_or_intern($assignment)
    };
    (@init $interner:expr, $name:ident) => {
        $interner.get_or_intern(stringify!($name))
    };
}
declare_known_idents!(main, requires, guarantees, comptime, compiler_test, failure, success, return_value, invalid_declref, salf = "self", capital_self = "Self", underscore = "_");

#[derive(Debug, Clone, Copy)]
pub struct LoopState {
    id: LoopId,
    name: Option<Ident>,
    used: bool, // whether the loop name has been used by a continue or break
}

impl PartialEq<ScopeState> for ConditionNsId {
    fn eq(&self, other: &ScopeState) -> bool {
        match other {
            ScopeState::Condition { ns, .. } => ns == self,
            _ => false,
        }
    }
}
impl PartialEq<ScopeState> for GenericContextNsId {
    fn eq(&self, other: &ScopeState) -> bool {
        match other {
            ScopeState::GenericContext(ns) => ns == self,
            _ => false,
        }
    }
}
impl PartialEq<ScopeState> for ModScopeNsId {
    fn eq(&self, other: &ScopeState) -> bool {
        match other {
            ScopeState::Mod { namespace: ns, .. } => ns == self,
            _ => false,
        }
    }
}
impl PartialEq<ScopeState> for ImperScopeId {
    fn eq(&self, other: &ScopeState) -> bool {
        match other {
            ScopeState::Imper { id, .. } => id == self,
            _ => false,
        }
    }
}
impl PartialEq<ScopeState> for ExtendBlockId {
    fn eq(&self, other: &ScopeState) -> bool {
        match other {
            ScopeState::ExtendBlock { id, .. } => id == self,
            _ => false,
        }
    }
}
impl PartialEq<LoopState> for LoopId {
    fn eq(&self, other: &LoopState) -> bool {
        other.id == *self
    }
}

#[derive(Debug, Clone, Copy)]
pub enum ConditionKind {
    Requirement, Guarantee,
}

impl Driver {
    pub fn new_ast_builder(&self) -> Builder<'_> {
        let ctx_id = self.ast.ctxs.reserve_next_idx();
        Builder {
            fn_decl_stack: Default::default(),
            scope_stack: Default::default(),
            generic_ctx_stack: Default::default(),
            imper_roots: Default::default(),

            ctx: Default::default(),
            ctx_id,
            ast: &self.ast,
        }
    }

    pub fn initialize_ast(&self) {
        let mut b = self.new_ast_builder();
        self.add_expr(&b, Expr::Void, SourceRange::default());
        self.add_expr(&b, Expr::Error, SourceRange::default());
        self.add_const_ty(&b, Type::Void);
        self.add_const_ty(&b, Type::Ty);
        self.add_const_ty(&b, Type::Error);
        assert_eq!(self.mutable_state.try_read().unwrap().ast.exprs.len(), 5);

        let return_value = self.ast.known_idents.return_value;
        self.add_decl(&b, Decl::ReturnValue, return_value, None, SourceRange::default());

        self.register_internal_fields(&mut b);
        self.add_prelude(&mut b);
    }

    pub fn debug_mark_expr(&self, expr: ExprId) {
        self.ast.debug_marked_exprs.pin().insert(expr);
    }

    #[allow(unused)]
    pub fn expr_is_debug_marked(&self, expr: ExprId) -> bool {
        self.ast.debug_marked_exprs.pin().contains(&expr)
    }

    fn add_item(&self, b: &Builder, item: Item, range: SourceRange) -> ItemId {
        // TODO: I used to require callers to explicitly pass in the generic ctx id, but it seems fine to just take it
        // from the top of the stack. Is there some major downside to this approach that I have since forgotten?
        let generic_ctx = b.generic_ctx_stack.peek().unwrap_or_default();
        let item_id = self.mutable_state.write().unwrap().ast.items.push(item);
        self.mutable_state.write().unwrap().ast.item_generic_ctxs.push_at(item_id, generic_ctx);
        self.mutable_state.write().unwrap().ast.source_ranges.push_at(item_id, range);

        item_id
    }

    fn add_expr(&self, b: &Builder, expr: Expr, range: SourceRange) -> ExprId {
        let expr_id = self.mutable_state.write().unwrap().ast.exprs.push(expr);
        let type_var_id = self.ast.type_vars.next_idx();
        self.mutable_state.write().unwrap().ast.expr_to_type_vars.push_at(expr_id, type_var_id);

        let item_id = self.add_item(b, Item::Expr(expr_id), range);
        self.mutable_state.write().unwrap().ast.expr_to_items.push_at(expr_id, item_id);

        expr_id
    }

    pub fn add_decl_with_self_parameter(&self, b: &Builder, decl: Decl, name: Sym, explicit_ty: Option<ExprId>, range: SourceRange, self_parameter: Option<SelfParameter>) -> DeclId {
        let decl_id = self.mutable_state.write().unwrap().ast.decls.push(decl);
        self.mutable_state.write().unwrap().ast.explicit_tys.push_at(decl_id, explicit_ty);
        self.mutable_state.write().unwrap().ast.names.push_at(decl_id, name);
        self.mutable_state.write().unwrap().ast.decl_self_parameters.push_at(decl_id, self_parameter);

        let item_id = self.add_item(b, Item::Decl(decl_id), range);
        self.mutable_state.write().unwrap().ast.decl_to_items.push_at(decl_id, item_id);

        decl_id
    }

    pub fn add_decl(&self, b: &Builder, decl: Decl, name: Sym, explicit_ty: Option<ExprId>, range: SourceRange) -> DeclId {
        self.add_decl_with_self_parameter(b, decl, name, explicit_ty, range, None)
    }

    pub fn add_attr(&self, b: &mut Builder, attr: Attribute, range: SourceRange) -> GlobalAttrId { // TODO: make this return local AttrId
        let attr_id = b.ctx.attrs.push(attr);
        let global_attr_id = self.ast.attrs.push(b.make_global_ref(attr_id));

        let item_id = self.add_item(b, Item::Attr(global_attr_id), range);
        b.ctx.attr_to_items.push_at(attr_id, item_id);

        global_attr_id
    }

    pub fn int_lit(&self, b: &Builder, lit: BigInt, range: SourceRange) -> ExprId {
        self.add_expr(b, Expr::IntLit { lit }, range)
    }
    pub fn dec_lit(&self, b: &Builder, lit: f64, range: SourceRange) -> ExprId {
        self.add_expr(b, Expr::DecLit { lit }, range)
    }
    pub fn str_lit(&self, b: &Builder, lit: CString, range: SourceRange) -> ExprId {
        self.add_expr(b, Expr::StrLit { lit }, range)
    }
    pub fn char_lit(&self, b: &Builder, lit: i8, range: SourceRange) -> ExprId {
        self.add_expr(b, Expr::CharLit { lit }, range)
    }
    pub fn bool_lit(&self, b: &Builder, lit: bool, range: SourceRange) -> ExprId {
        self.add_expr(b, Expr::BoolLit { lit }, range)
    }
    pub fn cast(&self, b: &Builder, expr: ExprId, ty: ExprId, range: SourceRange) -> ExprId {
        let cast_id = self.mutable_state.write().unwrap().ast.cast_counter.next_idx();
        self.add_expr(b, Expr::Cast { expr, ty, cast_id }, range)
    }
    pub fn stored_decl(&self, b: &mut Builder, name: Sym, generic_params: GenericParamList, explicit_ty: Option<ExprId>, is_mut: bool, root_expr: ExprId, range: SourceRange) -> DeclId {
        b.flush_stmt_buffer(self);
        match b.scope_stack.peek().unwrap() {
            ScopeState::Imper { .. } => {
                let id = b.next_stored_decl();

                let decl_id = self.add_decl(b, Decl::Stored { id, is_mut, root_expr }, name, explicit_ty, range);
                self.scoped_item(b, ScopedItem::Decl(decl_id));
                self.imper_scoped_decl(
                    b,
                    ImperScopedDecl {
                        name,
                        id: decl_id,
                    }
                );
                decl_id
            }
            ScopeState::Mod { .. } => {
                let decl_id = self.add_decl(
                    b,
                    if is_mut {
                        Decl::Static(root_expr)
                    } else {
                        Decl::Const { assigned_expr: root_expr, generic_params: generic_params.ids.clone() }
                    },
                    name,
                    explicit_ty,
                    range,
                );
                self.mod_scoped_decl(
                    b,
                    StaticDecl {
                        name,
                        decl: decl_id
                    }
                );
                decl_id
            },
            ScopeState::Condition { .. } | ScopeState::GenericContext(_) | ScopeState::ExtendBlock { .. } => panic!("Stored decl unsupported in this position"),
        }
    }
    pub fn ret(&self, b: &Builder, expr: ExprId, range: SourceRange) -> ExprId {
        let decl = b.fn_decl_stack.last().map(|decl| decl.id);
        if decl.is_none() {
            self.diag.report_error_no_range_msg("returning outside of a function is invalid", range);
        }
        self.add_expr(b, Expr::Ret { expr, decl }, range)
    }
    pub fn break_expr(&self, b: &Builder, range: SourceRange, label: Option<Ident>) -> ExprId {
        let id = b.lookup_loop_by_label(self, label);
        if label.is_none() && id.is_none() {
            self.control_flow_outside_loop_error("break", range);
        }
        self.add_expr(b, Expr::Break(id), range)
    }
    pub fn continue_expr(&self, b: &Builder, range: SourceRange, label: Option<Ident>) -> ExprId {
        let id = b.lookup_loop_by_label(self, label);
        if label.is_none() && id.is_none() {
            self.control_flow_outside_loop_error("break", range);
        }
        self.add_expr(b, Expr::Continue(id), range)
    }
    pub fn if_expr(&self, b: &Builder, condition: ExprId, then_scope: ImperScopeId, else_scope: Option<ImperScopeId>, range: SourceRange) -> ExprId {
        self.add_expr(
            b,
            Expr::If { condition, then_scope, else_scope },
            range,
        )
    }
    pub fn while_expr(&self, b: &Builder, loop_id: LoopId, condition: ExprId, scope: ImperScopeId, range: SourceRange) -> ExprId {
        self.add_expr(b, Expr::While { loop_id, condition, scope }, range)
    }
    pub fn for_expr(&self, b: &Builder, loop_id: LoopId, binding: DeclId, lower_bound: ExprId, upper_bound: ExprId, scope: ImperScopeId, range: SourceRange) -> ExprId {
        self.add_expr(b, Expr::For { loop_id, binding, lower_bound, upper_bound, scope }, range)
    }
    pub fn switch_expr(&self, b: &Builder, scrutinee: ExprId, context: PatternMatchingContextId, cases: Vec<SwitchCase>, range: SourceRange) -> ExprId {
        self.add_expr(b, Expr::Switch { scrutinee, context, cases }, range)
    }
    pub fn do_expr(&self, b: &Builder, scope: ImperScopeId, range: SourceRange) -> ExprId {
        self.add_expr(b, Expr::Do { scope }, range)
    }
    pub fn field_decl(&self, b: &Builder, name: Sym, strukt: StructId, ty: ExprId, index: usize, range: SourceRange) -> FieldDecl {
        let decl = self.add_decl(b, Decl::Field { strukt, index }, name, Some(ty), range);
        FieldDecl { decl, name, ty }
    }
    pub fn variant_decl(&self, b: &Builder, name: Sym, enuum: ExprId, enum_id: EnumId, index: usize, payload_ty: Option<ExprId>, range: SourceRange) -> VariantDecl {
        let decl = self.add_decl(b, Decl::Variant { enuum: enum_id, index, payload_ty }, name, Some(enuum), range);
        VariantDecl { decl, name, enuum, payload_ty }
    }
    pub fn reserve_struct(&self, b: &Builder) -> (ExprId, StructId) {
        let strukt = self.mutable_state.write().unwrap().ast.structs.push(Struct { fields: Vec::new(), namespace: NewNamespaceId::new(u32::MAX) });
        let expr = self.add_expr(b, Expr::Struct(strukt), Default::default());
        (expr, strukt)
    }
    pub fn finish_struct(&self, fields: Vec<FieldDecl>, range: SourceRange, expr: ExprId, strukt: StructId) {
        let namespace = NewNamespace {
            instance_decls: fields.iter().enumerate().map(|(i, field)| InstanceDecl { decl: field.decl, field_info: Some(FieldInfo { struct_id: strukt, field_index: i }) }).collect(),
            ..Default::default()
        };
        let namespace = self.mutable_state.write().unwrap().ast.new_namespaces.push(namespace);
        self.mutable_state.write().unwrap().ast.structs[strukt] = Struct { fields, namespace };
        *ef!(&mut expr.range) = range;
    }
    pub fn reserve_enum(&self, b: &Builder) -> (ExprId, EnumId) {
        let enuum = self.mutable_state.write().unwrap().ast.enums.push(Enum { variants: Vec::new(), namespace: NewNamespaceId::new(u32::MAX) });
        let expr = self.add_expr(b, Expr::Enum(enuum), Default::default());
        (expr, enuum)
    }
    pub fn finish_enum(&self, variants: Vec<VariantDecl>, range: SourceRange, expr: ExprId, enuum: EnumId) {
        let namespace = NewNamespace {
            static_decls: variants.iter()
                .map(|variant|
                    StaticDecl {
                        decl: variant.decl,
                        name: variant.name
                    }
                ).collect(),
            ..Default::default()
        };
        let namespace = self.mutable_state.write().unwrap().ast.new_namespaces.push(namespace);
        self.mutable_state.write().unwrap().ast.enums[enuum] = Enum { variants, namespace };
        *ef!(&mut expr.range) = range;
    }
    pub fn struct_lit(&self, b: &Builder, ty: ExprId, fields: Vec<FieldAssignment>, range: SourceRange) -> ExprId {
        let id = self.mutable_state.write().unwrap().ast.struct_lits.next_idx();
        self.add_expr(b, Expr::StructLit { ty, fields, id }, range)
    }
    pub fn begin_extend_block(&self, b: &Builder, extendee: ExprId, range: SourceRange) -> (AutoPopStackEntry<ScopeState, ExtendBlockId>, ExprId) {
        let id = self.mutable_state.write().unwrap().ast.extend_blocks.push(ExtendBlock::new(extendee));
        let expr = self.add_expr(b, Expr::ExtendBlock { extendee, id }, range);
        let parent = b.cur_namespace(self);
        let namespace = self.mutable_state.write().unwrap().ast.extend_block_ns.push(ExtendBlockNs { parent: Some(parent) });
        let entry = b.push_to_scope_stack(id, ScopeState::ExtendBlock { namespace, id, extendee });
        (entry, expr)
    }
    pub fn error_expr(&self, b: &Builder, range: SourceRange) -> ExprId {
        self.add_expr(b, Expr::Error, range)
    }
    fn get_pattern_bindings_impl(&self, pattern: &Pattern, decls: &mut Vec<ImperScopedDecl>) {
        match pattern.kind {
            PatternKind::AnonymousCatchAll(_) | PatternKind::IntLit { .. } => {},
            PatternKind::ContextualMember { ref payload, .. } => {
                if let Some(payload) = payload {
                    self.get_pattern_bindings_impl(payload, decls);
                }
            },
            PatternKind::NamedCatchAll { name, binding_decl } => {
                decls.push(ImperScopedDecl { name: name.symbol, id: binding_decl });
            },
        }
    }
    pub fn get_pattern_bindings(&self, pattern: &Pattern) -> Vec<ImperScopedDecl> {
        let mut decls = Vec::new();
        self.get_pattern_bindings_impl(pattern, &mut decls);
        decls
    }
    pub fn create_condition_namespace(&self, b: &Builder) -> ConditionNsId {
        let parent = b.cur_namespace(self);
        self.mutable_state.write().unwrap().ast.condition_ns.push(ConditionNs { func: DeclId::new(u32::MAX), parent: Some(parent) })
    }
    pub fn enter_condition_namespace(&self, b: &Builder, ns: ConditionNsId, condition_kind: ConditionKind) -> AutoPopStackEntry<ScopeState, ConditionNsId> {
        // This condition kind is just a placeholder which will be reset by each attribute. It is done this way so I can share a single
        // condition namespace across all condition attributes on a single function.
        b.push_to_scope_stack(ns, ScopeState::Condition { ns, condition_kind })
    }
    pub fn begin_generic_context(&self, b: &Builder, generic_params: Range<DeclId>) -> AutoPopStackEntry<ScopeState, GenericContextNsId> {
        let parent = b.cur_namespace(self);
        let ns = self.mutable_state.write().unwrap().ast.generic_context_ns.push(GenericContextNs { generic_params, parent: Some(parent) });
        b.push_to_scope_stack(ns, ScopeState::GenericContext(ns))
    }
    pub fn begin_module(&self, b: &Builder, extern_mod: Option<ExternModId>, range: SourceRange) -> (AutoPopStackEntry<ScopeState, ModScopeNsId>, ExprId) {
        let parent = b.cur_namespace(self);
        let id = self.mutable_state.write().unwrap().ast.new_namespaces.push(NewNamespace::default());
        let namespace = self.mutable_state.write().unwrap().ast.mod_ns.push(
            ModScopeNs {
                scope: id, parent: Some(parent)
            }
        );
        let entry = b.push_to_scope_stack(namespace, ScopeState::Mod { id, namespace, extern_mod });
        let extern_library_path = extern_mod.map(|mawd| self.mutable_state.try_read().unwrap().ast.extern_mods[mawd].library_path);
        let expr = self.add_expr(b, Expr::Mod { id, extern_library_path }, range);
        (entry, expr)
    }
    pub fn begin_fn_decl(&self, b: &mut Builder, name: Sym, param_names: SmallVec<[Sym; 2]>, param_tys: SmallVec<[ExprId; 2]>, param_ranges: SmallVec<[SourceRange; 2]>, self_parameter: Option<SelfParameter>, generic_params: Range<GenericParamId>, generic_param_decls: Range<DeclId>, return_ty: ExprId, proto_range: SourceRange) -> DeclId {
        // This is a placeholder value that gets replaced once the parameter declarations get allocated.
        let id = self.add_decl_with_self_parameter(b, Decl::Static(ExprId::new(u32::MAX)), name, Some(return_ty), proto_range, self_parameter);

        assert_eq!(param_names.len(), param_tys.len());
        self.mutable_state.write().unwrap().ast.decls.reserve(param_tys.len());
        let first_param = self.mutable_state.try_read().unwrap().ast.decls.next_idx();
        param_tys.iter()
            .enumerate()
            .zip(&param_names)
            .zip(&param_ranges)
            .for_each(|(((index, ty), &name), &range)| {
                self.add_decl(b, Decl::Parameter { index }, name, Some(*ty), range);
            });
        let last_param = self.mutable_state.try_read().unwrap().ast.decls.next_idx();
        let params = first_param..last_param;

        // `end_fn_decl` will attach the real scope to this decl; we don't have it yet
        *df!(&mut id.ast) = Decl::Function {
            param_tys,
            params: params.clone(),
            scope: ImperScopeId::new(u32::MAX),
            generic_params: generic_params.clone(),
        };
        match b.scope_stack.peek().unwrap() {
            ScopeState::Imper { .. } => {
                b.flush_stmt_buffer(self);
                self.scoped_item(b, ScopedItem::Decl(id));
            },
            ScopeState::Mod { .. } => {
                self.mod_scoped_decl(b, StaticDecl { name, decl: id });
            },
            ScopeState::ExtendBlock { id: extend_block_id, .. } => {
                if self_parameter.is_some() {
                    self.mutable_state.write().unwrap().ast.extend_blocks[extend_block_id].instance_methods.push(id);
                } else {
                    self.mutable_state.write().unwrap().ast.extend_blocks[extend_block_id].static_methods.push(id);
                }
            },
            ScopeState::Condition { .. } | ScopeState::GenericContext(_) => panic!("Function decls are not supported in this position"),
        }
        b.fn_decl_stack.push(
            FnDeclState {
                scope: None,
                params,
                generic_params: generic_param_decls,
                id,
                imper_scope_stack: 0,
            }
        );

        id
    }
    pub fn fn_prototype(&self, b: &Builder, name: Sym, name_range: SourceRange, param_list: ParamList, _param_ranges: SmallVec<[SourceRange; 2]>, return_ty: ExprId, range: SourceRange) -> DeclId {
        let extern_func = match b.scope_stack.peek().unwrap() {
            ScopeState::Mod { extern_mod: Some(extern_mod), .. } => {
                let funcs = &mut self.mutable_state.write().unwrap().ast.extern_mods[extern_mod].imported_functions;
                let index = funcs.len();
                let interner = self.interner.read().unwrap();
                let name = interner.resolve(name).unwrap();
                funcs.push(ExternFunction { name: name.to_string(), name_range, param_list: param_list.clone(), return_ty });
                Some(
                    ExternFunctionRef {
                        extern_mod,
                        index
                    }
                )
            },
            _ => None,
        };
        let id = self.add_decl(b, Decl::FunctionPrototype { param_list, extern_func }, name, Some(return_ty), range);
        match b.scope_stack.peek().unwrap() {
            ScopeState::Imper { .. } => {
                b.flush_stmt_buffer(self);
                self.scoped_item(b, ScopedItem::Decl(id));
            },
            ScopeState::Mod { .. } => {
                self.mod_scoped_decl(b, StaticDecl { name, decl: id });
            },
            ScopeState::ExtendBlock { .. } => panic!("Function prototypes are not supported in this position"),
            ScopeState::Condition { .. } | ScopeState::GenericContext(_) => panic!("Function decls are not supported in this position"),
        }

        id
    }
    pub fn decl_ref(&self, b: &Builder, base_expr: Option<ExprId>, name: Sym, explicit_generic_args: Option<Vec<ExprId>>, arguments: SmallVec<[ExprId; 2]>, has_parens: bool, range: SourceRange, generic_ctx: AutoPopStackEntry<GenericCtxId>) -> ExprId {
        let namespace = match base_expr {
            Some(base_expr) => {
                Namespace::MemberRef { base_expr }
            },
            None => b.cur_namespace(self),
        };
        let GenericCtx::DeclRef { id, .. } = self.mutable_state.try_read().unwrap().ast.generic_ctxs[generic_ctx.id()] else {
            panic!("Invalid generic context passed in");
        };
        let expr = self.add_expr(b, Expr::DeclRef { id, explicit_generic_args }, range);
        self.mutable_state.write().unwrap().ast.decl_refs[id] = DeclRef {
            name,
            namespace,
            expr,
        };
        if has_parens {
            self.add_expr(b, Expr::Call { callee: expr, arguments }, range)
        } else {
            expr
        }
    }
    // TODO: intern constant expressions
    pub fn add_const_expr(&self, b: &Builder, value: Const) -> ExprId {
        self.add_expr(b, Expr::Const(value), SourceRange::default())
    }
    pub fn add_const_ty(&self, b: &Builder, ty: Type) -> ExprId {
        self.add_const_expr(b, Const::Ty(ty))
    }
    pub fn add_intrinsic(&self, b: &Builder, intrinsic: LegacyIntrinsic, param_tys: SmallVec<[ExprId; 2]>, ret_ty: ExprId, function_like: bool) {
        let name = self.interner.write().unwrap().get_or_intern(intrinsic.name());
        let id = self.add_decl(b, Decl::LegacyIntrinsic { intr: intrinsic, param_tys, function_like }, name, Some(ret_ty), SourceRange::default());
        self.mod_scoped_decl(
            b,
            StaticDecl { name, decl: id }
        );
    }
    pub fn internal_field(&self, b: &Builder, field: InternalField, name: &str, ty: Type) -> DeclId {
        let name = self.interner.write().unwrap().get_or_intern(name);
        let ty = self.add_const_ty(b, ty);
        self.add_decl(
            b,
            Decl::InternalField(field), name, Some(ty), SourceRange::default()
        )
    }
    pub fn bin_op(&self, b: &Builder, op: BinOp, lhs: ExprId, rhs: ExprId, range: SourceRange) -> ExprId {
        match op {
            BinOp::Assign => self.add_expr(b, Expr::Set { lhs, rhs }, range),
            _ => {
                let name = self.interner.write().unwrap().get_or_intern(op.symbol());
                // TODO: create generic context before parsing operands
                let generic_ctx = b.begin_decl_ref_generic_ctx(self);
                self.decl_ref(b, None, name, None, smallvec![lhs, rhs], true, range, generic_ctx)
            }
        }
    }
    pub fn un_op(&self, b: &Builder, op: UnOp, expr: ExprId, range: SourceRange) -> ExprId {
        match op {
            UnOp::Deref      => self.add_expr(b, Expr::Deref(expr), range),
            UnOp::AddrOf     => self.add_expr(b, Expr::AddrOf  { expr, is_mut: false }, range),
            UnOp::AddrOfMut  => self.add_expr(b, Expr::AddrOf  { expr, is_mut: true  }, range),
            UnOp::Pointer    => self.add_expr(b, Expr::Pointer { expr, is_mut: false }, range),
            UnOp::PointerMut => self.add_expr(b, Expr::Pointer { expr, is_mut: true  }, range),
            _ => {
                let name = self.interner.write().unwrap().get_or_intern(op.symbol());
                // TODO: create generic context before parsing operand
                let generic_ctx = b.begin_decl_ref_generic_ctx(self);
                self.decl_ref(b, None, name, None, smallvec![expr], true, range, generic_ctx)
            },
        }
    }
    pub fn fn_type(&self, b: &Builder, param_tys: Vec<ExprId>, has_c_variadic_param: bool, ret_ty: ExprId, range: SourceRange) -> ExprId {
        self.add_expr(b, Expr::FunctionTy { param_tys, has_c_variadic_param, ret_ty }, range)
    }
    pub fn begin_new_file(&self, b: &Builder, file: SourceFileId) -> AutoPopStackEntry<ScopeState, ModScopeNsId> {
        let mut global_scope = NewNamespace::default();
        // Use all of prelude
        global_scope.blanket_uses.push(Namespace::Mod(*self.ast.prelude_namespace.get().unwrap()));
        let mut state = self.mutable_state.write().unwrap();
        let global_scope = state.ast.new_namespaces.push(global_scope);
        let global_namespace = state.ast.mod_ns.push(
            ModScopeNs {
                scope: global_scope,
                parent: None
            }
        );
        self.ast.global_scopes.pin().insert(file, global_scope);
        b.push_to_scope_stack(global_namespace, ScopeState::Mod { id: global_scope, namespace: global_namespace, extern_mod: None })
    }

    fn scoped_item(&self, b: &Builder, item: ScopedItem) {
        if let ScopeState::Imper { id, .. } = b.scope_stack.peek().unwrap() {
            self.mutable_state.write().unwrap().ast.imper_scopes[id].items.push(item);
        }
    }

    pub fn imper_scoped_decl(&self, b: &Builder, decl: ImperScopedDecl) {
        if let Some(ScopeState::Imper { namespace, .. }) = b.scope_stack.peek() {
            self.mutable_state.write().unwrap().ast.imper_ns[namespace].decls.push(decl);
        } else {
            panic!("tried to add imperative-scoped declaration in a non-imperative scope");
        }
    }

    pub fn mod_scoped_decl(&self, b: &Builder, decl: StaticDecl) {
        let id = b.find_nearest_mod_scope().expect("tried to add module-scoped declaration where there is no module scope");
        self.mutable_state.write().unwrap().ast.new_namespaces[id].static_decls.push(decl);
    }

    pub fn stmt(&self, b: &Builder, expr: ExprId, has_semicolon: bool) {
        b.flush_stmt_buffer(self);
        b.scope_stack.peek_mut(|state| {
            if let Some(ScopeState::Imper { stmt_buffer, .. }) = state {
                *stmt_buffer = Some(
                    BufferedStmt {
                        expr,
                        has_semicolon,
                    }
                );
            }
        });
        if has_semicolon {
            b.flush_stmt_buffer(self);
        }
    }
    pub fn begin_imper_scope(&self, b: &mut Builder) -> AutoPopStackEntry<ScopeState, ImperScopeId> {
        let parent = b.cur_namespace(self);

        let id = self.mutable_state.write().unwrap().ast.imper_scopes.push(
            ImperScope {
                items: Default::default(),
                terminal_expr: VOID_EXPR,
            }
        );
        let namespace = self.mutable_state.write().unwrap().ast.imper_ns.push(
            ImperScopeNs {
                decls: Vec::new(),
                parent: Some(parent),
            }
        );
        let root = b.get_imper_root().unwrap_or_else(|| {
            b.imper_roots.push(Default::default())
        });
        let scope_entry = b.push_to_scope_stack(
            id,
            ScopeState::Imper {
                id,
                namespace,
                stmt_buffer: None,
                root,
            }
        );

        if let Some(func) = b.fn_decl_stack.last_mut() {
            assert!(func.imper_scope_stack > 0 || func.scope.is_none(), "Can't add multiple top-level scopes to a function decl");
            let is_first_scope = func.imper_scope_stack == 0;
            if is_first_scope {
                func.scope = Some(id);
            }
            func.imper_scope_stack += 1;

            if is_first_scope {
                let name = self.mutable_state.try_read().unwrap().ast.names[func.id];
                let id = func.id;

                let params = func.params.clone();
                let generic_params = func.generic_params.clone();

                // Add the current comp decl to the decl scope, to enable recursion
                self.imper_scoped_decl(
                    b,
                    ImperScopedDecl {
                        name,
                        id
                    }
                );

                // Add parameters to decl scope
                for id in range_iter(params.clone()) {
                    let name = self.mutable_state.try_read().unwrap().ast.names[id];
                    self.imper_scoped_decl(
                        b,
                        ImperScopedDecl {
                            name,
                            id,
                        }
                    );
                }

                // Add generic parameters to decl scope
                for id in range_iter(generic_params.clone()) {
                    let name = self.mutable_state.try_read().unwrap().ast.names[id];
                    self.imper_scoped_decl(
                        b,
                        ImperScopedDecl {
                            name,
                            id,
                        }
                    );
                }
            }
        }

        scope_entry
    }
    pub fn end_imper_scope(&self, b: &Builder, _entry: AutoPopStackEntry<ScopeState, ImperScopeId>, has_terminal_expr: bool) {
        if let Some(ScopeState::Imper { id, stmt_buffer, .. }) = b.scope_stack.peek() {
            if has_terminal_expr {
                let terminal_expr = stmt_buffer.expect("must pass terminal expression via Builder::stmt()");
                self.mutable_state.write().unwrap().ast.imper_scopes[id].terminal_expr = terminal_expr.expr;
            }
        } else {
            panic!("tried to end imperative scope, but the top scope in the stack is not an imperative scope");
        }
    }
    pub fn end_fn_decl(&self, b: &mut Builder) {
        let decl_state = b.fn_decl_stack.pop().unwrap();
        if let Decl::Function { scope, .. } = df!(&mut decl_state.id.ast) {
            *scope = decl_state.scope.unwrap();
        } else {
            panic!("Unexpected decl kind when ending function decl!");
        }
    }
    pub fn get_range(&self, item: impl Into<ToSourceRange>) -> SourceRange {
        self.get_range_with_mir_ctx(item, None)
    }
    pub fn get_range_with_mir_ctx(&self, item: impl Into<ToSourceRange>, ctx: Option<&mir::Function>) -> SourceRange {
        match item.into() {
            ToSourceRange::Item(item) => match item {
                Item::Expr(expr) => ef!(expr.range),
                Item::Decl(decl) => df!(decl.range),
                Item::Attr(attr) => af!(attr.range),
            }
            ToSourceRange::Instr(instr) => ctx.map(|ctx| ctx.source_ranges[&instr]).unwrap_or_default(),
            ToSourceRange::Value(value) => ctx.map(|ctx| match ctx.values[value].kind {
                ValueKind::InstrResult(instr) => ctx.source_ranges[&instr],
                ValueKind::Void | ValueKind::Never | ValueKind::Parameter { .. } | ValueKind::GenericParameter(_) => SourceRange::default(),
            }).unwrap_or_default(),
            ToSourceRange::SourceRange(range) => range,
        }
    }
    fn control_flow_outside_loop_error(&self, kind: &str, range: SourceRange) {
        self.diag.push(
            Error::new(format!("`{}` expression found outside of a loop", kind))
                .adding_primary_range(range, "only valid inside a `for` or `while` loop")
        )
    }
    pub fn visit_generic_ctx(&self, mut generic_ctx_id: GenericCtxId, mut visitor: impl FnMut(&GenericCtx) -> bool) {
        let ms = self.mutable_state.try_read().unwrap();
        loop {
            let generic_ctx = &ms.ast.generic_ctxs[generic_ctx_id];
            if !visitor(generic_ctx) {
                break;
            }
            generic_ctx_id = match *generic_ctx {
                GenericCtx::Blank => break,
                GenericCtx::Decl { parent, .. } | GenericCtx::DeclRef { parent, .. } => parent,
            };
        }
    }
    pub fn lookup_generic_param_in_ctx(&self, generic_param: GenericParamId, generic_ctx_id: GenericCtxId) -> bool {
        let mut found_target = false;
        self.visit_generic_ctx(generic_ctx_id, |generic_ctx| {
            match generic_ctx {
                GenericCtx::Blank | GenericCtx::DeclRef { .. } => true,
                GenericCtx::Decl { parameters, .. } => {
                    if parameters.contains(&generic_param) {
                        found_target = true;
                        false
                    } else {
                        true
                    }
                },
            }
        });
        found_target
    }
}

impl Builder<'_> {
    pub fn is_in_imper_scope(&self) -> bool {
        for scope in self.scope_stack.stack.lock().unwrap().borrow().iter().rev() {
            if matches!(scope, ScopeState::Imper { .. }) {
                return true;
            } else if matches!(scope, ScopeState::Mod { .. } | ScopeState::ExtendBlock { .. }) {
                break;
            }
        }
        false
    }
    pub fn is_in_mod_scope(&self) -> bool {
        for scope in self.scope_stack.stack.lock().unwrap().borrow().iter().rev() {
            if matches!(scope, ScopeState::Mod { .. }) {
                return true;
            } else if matches!(scope, ScopeState::Imper { .. } | ScopeState::ExtendBlock { .. }) {
                break;
            }
        }
        false
    }
    // Returns extendee, not the extend block expression itself
    pub fn is_in_extend_block_scope(&self) -> Option<ExprId> {
        for scope in self.scope_stack.stack.lock().unwrap().borrow().iter().rev() {
            if let &ScopeState::ExtendBlock { extendee, .. } = scope {
                return Some(extendee);
            } else if matches!(scope, ScopeState::Imper { .. } | ScopeState::Mod { .. }) {
                break;
            }
        }
        None
    }
    pub fn begin_decl_ref_generic_ctx(&self, d: &Driver) -> AutoPopStackEntry<GenericCtxId> {
        let invalid_declref = d.ast.known_idents.invalid_declref;
        let id = d.mutable_state.write().unwrap().ast.decl_refs.push(
            DeclRef {
                name: invalid_declref,
                namespace: Namespace::Invalid,
                expr: ERROR_EXPR,
            }
        );
        self.push_generic_ctx(d, |parent| GenericCtx::DeclRef { id, parent })
    }
    fn push_generic_ctx(&self, d: &Driver, ctx: impl FnOnce(GenericCtxId) -> GenericCtx) -> AutoPopStackEntry<GenericCtxId> {
        let parent = self.generic_ctx_stack.peek().unwrap_or_default();
        let generic_ctx = d.mutable_state.write().unwrap().ast.generic_ctxs.push(ctx(parent));
        self.generic_ctx_stack.push(generic_ctx, generic_ctx)
    }
    pub fn begin_decl_generic_ctx(&self, d: &Driver, generic_param_list: GenericParamList) -> AutoPopStackEntry<GenericCtxId> {
        self.push_generic_ctx(d, |parent| GenericCtx::Decl { parameters: generic_param_list.ids, parent })
    }
    // This is a hack to allow intrinsics to be added for comparing enum types
    pub fn find_nearest_mod_scope(&self) -> Option<NewNamespaceId> {
        for &scope in self.scope_stack.stack.lock().unwrap().borrow().iter().rev() {
            match scope {
                ScopeState::Mod { id, .. } => return Some(id),
                _ => continue,
            }
        }
        None
    }
    fn flush_stmt_buffer(&self, d: &Driver) {
        self.scope_stack.peek_mut(|state| {
            if let Some(ScopeState::Imper { id, stmt_buffer, .. }) = state
                && let Some(stmt) = *stmt_buffer {
                    d.mutable_state.write().unwrap().ast.imper_scopes[*id].items.push(ScopedItem::Expr { expr: stmt.expr, has_semicolon: stmt.has_semicolon });
                    *stmt_buffer = None;
                }
        });
    }
    fn cur_namespace(&self, d: &Driver) -> Namespace {
        match self.scope_stack.peek().unwrap() {
            ScopeState::Imper { namespace, .. } => {
                let end_offset = d.mutable_state.try_read().unwrap().ast.imper_ns[namespace].decls.len();
                Namespace::Imper { scope: namespace, end_offset }
            },
            ScopeState::Mod { namespace, .. } => Namespace::Mod(namespace),
            ScopeState::ExtendBlock { namespace, .. } => Namespace::ExtendBlock(namespace),
            ScopeState::GenericContext(ns) => Namespace::GenericContext(ns),
            ScopeState::Condition { ns, condition_kind: ConditionKind::Requirement } => Namespace::Requirement(ns),
            ScopeState::Condition { ns, condition_kind: ConditionKind::Guarantee } => Namespace::Guarantee(ns),
        }
    }
    fn lookup_loop_by_label(&self, d: &Driver, label: Option<Ident>) -> Option<LoopId> {
        let imper_root = self.get_imper_root().unwrap();
        let loop_stack = self.imper_roots[imper_root].loop_stack.clone();
        let loop_stack = loop_stack.stack.lock().unwrap();
        let mut loop_stack = loop_stack.borrow_mut();
        if let Some(label) = label {
            for looop in loop_stack.iter_mut().rev() {
                if looop.name.map(|ident| ident.symbol) == Some(label.symbol) {
                    looop.used = true;
                    return Some(looop.id);
                }
            }
            let label_str = d.interner.read().unwrap().resolve(label.symbol).unwrap().to_owned();
            d.diag.report_error_no_range_msg(
                format!("unable to find loop label `{}`", label_str),
                label.range,
            );
            None
        } else {
            loop_stack.last().map(|state| state.id)
        }
    }
    pub fn push_to_scope_stack<Id: PartialEq<ScopeState> + Debug + Copy>(&self, id: Id, state: ScopeState) -> AutoPopStackEntry<ScopeState, Id> {
        self.scope_stack.push(id, state)
    }
    /// unchecked invariant: must call end_loop after this
    pub fn begin_loop(&mut self, d: &Driver, name: Option<Ident>) -> AutoPopStackEntry<LoopState, LoopId> {
        let imper_root = self.get_imper_root().unwrap();
        let imper_root = &mut self.imper_roots[imper_root];
        let id = imper_root.loop_counter.next_idx();
        let loop_stack = imper_root.loop_stack.clone();
        {
            let loop_stack = loop_stack.stack.lock().unwrap();
            let loop_stack = loop_stack.borrow();
            if let Some(name) = name {
                for state in &*loop_stack {
                    if state.name.map(|ident| ident.symbol) == Some(name.symbol) {
                        // AFAICT this is the first time I have emitted an error from inside the AST generator instead
                        // of the parser. This makes me a little uncomfortable. On the other hand, diagnosing this
                        // inside the parser would require exposing more state to the parser, which I also don't love.
                        let interner = d.interner.read().unwrap();
                        let name_str = interner.resolve(name.symbol).unwrap();
                        d.diag.push(
                            Error::new(format!("loop with label `{}` already exists", name_str))
                                .adding_primary_range(name.range, "")
                                .adding_secondary_range(state.name.unwrap().range, "")
                        );
                        break;
                    }
                }

            }
        }

        loop_stack.push(id, LoopState { id, name, used: false })
    }
    pub fn end_loop(&self, d: &Driver, entry: AutoPopStackEntry<LoopState, LoopId>) {
        let state = entry.stack.peek().unwrap();
        if let Some(name) = state.name
            && !state.used {
                let name_str = d.interner.read().unwrap().resolve(name.symbol).unwrap().to_string();
                d.diag.report_warning_no_range_msg(
                    format!("loop label `{}` never used", name_str),
                    name.range
                );
            }
    }
    pub fn next_stored_decl(&mut self) -> StoredDeclId {
        let imper_root = self.get_imper_root().unwrap();
        self.imper_roots[imper_root].stored_decl_counter.next_idx()
    }

    fn get_imper_root(&self) -> Option<ImperRootId> {
        let stack = self.scope_stack.stack.lock().unwrap();
        let stack = stack.borrow();
        for scope in stack.iter().rev() {
            match *scope {
                ScopeState::Imper { root, .. } => return Some(root),
                ScopeState::Mod { .. } | ScopeState::ExtendBlock { .. } => break,
                ScopeState::Condition { .. } | ScopeState::GenericContext(_) => continue,
            }
        }
        None
    }

    #[allow(unused)]
    #[display_adapter]
    pub fn dump_scope_stack(&self, w: &mut Formatter) {
        for scope in self.scope_stack.stack.lock().unwrap().borrow().iter().rev() {
            writeln!(w, "{:?}", scope)?;
        }
        Ok(())
    }
}

pub trait AstHolder {
    fn get_ast(&self) -> &Ast;
    fn get_ctx(&self, id: AstContextId) -> &AstContext;
}

impl AstHolder for Ast {
    fn get_ast(&self) -> &Ast { self }
    fn get_ctx(&self, id: AstContextId) -> &AstContext {
        self.ctxs[id].get().unwrap()
    }
}

impl AstHolder for Builder<'_> {
    fn get_ast(&self) -> &Ast { self.ast }
    fn get_ctx(&self, id: AstContextId) -> &AstContext {
        if self.ctx_id == id {
            &self.ctx
        } else {
            self.ast.get_ctx(id)
        }
    }
}

pub trait AstIndex: Idx {
    type AstData;

    fn get_ast(self, ast: &impl AstHolder) -> &Self::AstData;
}

pub trait AstItem: Idx {
    fn get_item(self, ast: &impl AstHolder) -> ItemId;
}

impl AstIndex for GlobalAttrId {
    type AstData = Attribute;

    fn get_ast(self, ast: &impl AstHolder) -> &Self::AstData {
        let id = ast.get_ast().attrs[self];
        &ast.get_ctx(id.ctx).attrs[id.id]
    }
}

impl AstItem for GlobalAttrId {
    fn get_item(self, ast: &impl AstHolder) -> ItemId {
        let id = ast.get_ast().attrs[self];
        ast.get_ctx(id.ctx).attr_to_items[id.id]
    }
}

impl Driver {
    pub fn get_ast<I: AstIndex>(&self, index: I) -> &I::AstData {
        index.get_ast(&self.ast)
    }

    pub fn get_item<I: AstItem>(&self, index: I) -> ItemId {
        index.get_item(&self.ast)
    }
}

impl Builder<'_> {
    pub fn get_ast<I: AstIndex>(&self, index: I) -> &I::AstData {
        index.get_ast(self)
    }

    pub fn get_item<I: AstItem>(&self, index: I) -> ItemId {
        index.get_item(self)
    }
}