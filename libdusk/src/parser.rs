use std::collections::HashMap;

use arrayvec::ArrayVec;
use num_bigint::BigInt;
use smallvec::{SmallVec, smallvec};
use string_interner::DefaultSymbol as Sym;
use derivative::Derivative;

use crate::ast::{self, Attribute, CompilerTestCondition, ConditionNsId, DeclId, ERROR_EXPR, ERROR_TYPE, ExprId, ExternMod, FieldAssignment, GlobalAttrId, Ident, ImperScopeId, ImperScopedDecl, Item, LegacyIntrinsic, ParamList, Pattern, PatternKind, PatternMatchingContextId, SelfParameter, SelfParameterKind, SwitchCase, VOID_TYPE};
use crate::pattern_matching::{PatternMatchingContext, SwitchScrutineeValue, SwitchScrutineeValueId, ORIGINAL_SCRUTINEE_VALUE};
use crate::ty::Type;
use crate::source_info::{self, SourceFileId, SourceRange};

use crate::driver::{CompilerMode, Driver};
use crate::ast::{ConditionKind, GenericParamList};
use crate::token::{Token, TokenKind, TokenVec};
use crate::builder::{BinOp, UnOp, OpPlacement};
use crate::error::Error;
use crate::autopop::{AutoPopStack, AutoPopStackEntry};

use dusk_proc_macros::*;

struct Parser {
    toks: TokenVec,
    cur: usize,
    list_stack: AutoPopStack<ListState>,
    list_counter: usize,
}

#[derive(Debug, Clone)]
struct TokenBeginLoc {
    /// zero-based line number
    line: usize,
    /// number of bytes the token is away from the beginning of the line
    offset: usize,

    range: SourceRange,
}

#[derive(Derivative)]
#[derivative(Debug)]
#[derive(Clone)]
struct ListState {
    id: usize,
    first_token_loc: TokenBeginLoc,
    separators: ArrayVec<TokenKind, 2>,
    terminator: Option<TokenKind>,
    last_item_had_separator: bool,
    #[derivative(Debug="ignore")]
    could_begin_item_proc: fn(&TokenKind) -> bool,
}

impl PartialEq<ListState> for usize {
    fn eq(&self, other: &ListState) -> bool {
        *self == other.id
    }
}

#[derive(Debug)]
pub enum ExpectedToken {
    Kind(TokenKind),
    Identifier,
}

impl From<TokenKind> for ExpectedToken {
    fn from(value: TokenKind) -> Self {
        Self::Kind(value)
    }
}

#[derive(Debug)]
pub enum ParseError {
    UnexpectedToken(ExpectedToken),
    UnableToLex,
    Eof,
}
pub type ParseResult<T> = Result<T, ParseError>;

impl ParseError {
    fn unexpected_token(tok: impl Into<ExpectedToken>) -> Self {
        Self::UnexpectedToken(tok.into())
    }
}

#[derive(Debug)]
enum SeparatorResult {
    Implicit,
    Explicit(TokenKind),
    Terminator,
    Eof,
    None,
}

impl Driver {
    pub fn parse_added_files(&self) -> ParseResult<()> {
        while let Some(file) = self.src_map.unparsed_files.pop() {
            self.parse_file(file)?;
        }
        Ok(())
    }

    fn get_tok_begin_loc(&self, range: SourceRange) -> TokenBeginLoc {
        let (_, line, offset) = self.lookup_file_line_and_offset(range.start).unwrap();
        TokenBeginLoc {
            line,
            offset,
            range,
        }
    }

    fn get_cur_begin_loc(&self, p: &Parser) -> TokenBeginLoc {
        let range = p.cur().range;
        self.get_tok_begin_loc(range)
    }

    fn begin_list(&self, p: &mut Parser, could_begin_item_proc: fn(&TokenKind) -> bool, separators: impl IntoIterator<Item=TokenKind>, terminator: Option<TokenKind>) -> AutoPopStackEntry<ListState, usize> {
        let id = p.list_counter;
        p.list_counter += 1;
        let first_token_loc = self.get_cur_begin_loc(p);
        let separators: ArrayVec<TokenKind, 2> = separators.into_iter().collect();
        if let Some(terminator) = &terminator {
            debug_assert!(!separators.contains(terminator));
        }
        debug_assert!(separators.iter().all(|sep| sep.pretty_print_separator().is_some()));
        p.list_stack.push(
            id,
            ListState {
                id,
                first_token_loc,
                separators,
                terminator,
                last_item_had_separator: true,
                could_begin_item_proc,
            }
        )
    }

    fn start_next_list_item(&self, p: &Parser, id: usize) {
        let new_loc = self.get_cur_begin_loc(p);
        let (begin_range, had_separator) = p.list_stack.peek_mut(|state| {
            let state = state.unwrap();
            debug_assert_eq!(id, state.id);
            let begin_range = state.first_token_loc.range;
            let had_separator = state.last_item_had_separator;
            state.last_item_had_separator = true;
            state.first_token_loc = new_loc;
            (begin_range, had_separator)
        });

        let state = p.list_stack.peek().unwrap();
        if !had_separator {
            let range = p.cur().range;
            let mut msg = "expected ".to_string();
            for sep in &state.separators {
                msg.push('\'');
                msg.push_str(sep.pretty_print_separator().unwrap());
                msg.push_str("', ");
            }
            msg.push_str("or a newline followed by no less whitespace than the beginning of the previous item");
            self.diag.report_error("no separator found", range, msg)
                .adding_secondary_range_with_msg(begin_range.first_char_only(), "if on a separate line, the next item must start no later than this column");
        }
    }

    fn has_implicit_separator_impl(&self, p: &Parser, cur: Token, prev_range: SourceRange) -> bool {
        if let Some(state) = p.list_stack.peek() {
            let prev_loc = self.get_tok_begin_loc(prev_range);
            let loc = self.get_tok_begin_loc(cur.range);
            loc.line > prev_loc.line && loc.offset <= state.first_token_loc.offset && (state.could_begin_item_proc)(cur.kind)
        } else {
            false
        }
    }

    fn has_implicit_separator(&self, p: &Parser) -> bool {
        let cur = p.cur();
        let prev_range = p.peek_prev().range;
        self.has_implicit_separator_impl(p, cur, prev_range)
    }

    fn next_tok_has_implicit_separator(&self, p: &Parser) -> bool {
        let cur = p.peek_next();
        let prev_range = p.cur().range;
        self.has_implicit_separator_impl(p, cur, prev_range)
    }

    fn eat_separators(&self, p: &mut Parser) -> SeparatorResult {
        let list_state = p.list_stack.peek().expect("invalid call to expect_separator()");
        let found_implicit = self.has_implicit_separator(p);
        let mut found_explicit = None;
        let mut first_extraneous_separator = None;
        let mut num_separators_found = 0;
        loop {
            let Token { kind: cur_tok, range } = p.cur();
            if Some(cur_tok) == list_state.terminator.as_ref() {
                if num_separators_found == 0 {
                    return SeparatorResult::Terminator;
                } else {
                    break;
                }
            } else if matches!(cur_tok, TokenKind::Eof) {
                return SeparatorResult::Eof;
            } else if list_state.separators.contains(cur_tok) {
                num_separators_found += 1;
                if num_separators_found == 1 {
                    found_explicit = Some((cur_tok.clone(), range));
                } else if num_separators_found == 2 {
                    first_extraneous_separator = Some(range);
                }
                p.next();
            } else {
                break;
            }
        }

        if let Some(first_extraneous_separator) = first_extraneous_separator {
            let ess = if num_separators_found > 2 {
                "s"
            } else {
                ""
            };

            self.diag.report_warning_no_range_msg(format!("extraneous separator{}", ess), first_extraneous_separator)
                .adding_secondary_range_with_msg(found_explicit.as_ref().unwrap().1, "first separator here is sufficient");
        }

        if let Some((tok, _)) = found_explicit {
            SeparatorResult::Explicit(tok)
        } else if found_implicit {
            SeparatorResult::Implicit
        } else {
            p.list_stack.peek_mut(|state| state.unwrap().last_item_had_separator = false);
            SeparatorResult::None
        }
    }

    /// Parses the given file, if not already parsed. Otherwise, immediately returns `Ok(())`.
    pub fn parse_file(&self, file: SourceFileId) -> ParseResult<()> {
        if !self.src_map.should_begin_parsing(file) {
            return Ok(());
        }

        let mut b = self.new_ast_builder();
        let toks = self.lex(file).map_err(|_| ParseError::UnableToLex)?;
        let _new_file = self.begin_new_file(&b, file);
        let mut p = Parser { toks, cur: 0, list_stack: Default::default(), list_counter: 0 };

        p.skip_whitespace();
        let item_list = self.begin_list(&mut p, TokenKind::could_begin_statement, [TokenKind::Semicolon], None);
        loop {
            match p.cur().kind {
                TokenKind::Eof => break,
                TokenKind::CloseCurly => {
                    self.diag.push(
                        Error::new("Extraneous closing brace '}'")
                            .adding_primary_range(p.cur().range, "brace here")
                    );
                    p.next();
                },
                _ => {
                    self.start_next_list_item(&p, item_list.id());
                    self.parse_item(&mut p, &mut b)?;
                    self.eat_separators(&mut p);
                }
            }
        }
        Ok(())
    }

    fn parse_binary_operator(&self, p: &mut Parser) -> Option<BinOp> {
        let op = match p.cur().kind {
            TokenKind::Add => BinOp::Add,
            TokenKind::Sub => BinOp::Sub,
            TokenKind::Asterisk => BinOp::Mult,
            TokenKind::Div => BinOp::Div,
            TokenKind::Mod => BinOp::Mod,
            TokenKind::Assign => BinOp::Assign,
            TokenKind::AddAssign => BinOp::AddAssign,
            TokenKind::SubAssign => BinOp::SubAssign,
            TokenKind::MultAssign => BinOp::MultAssign,
            TokenKind::DivAssign => BinOp::DivAssign,
            TokenKind::ModAssign => BinOp::ModAssign,
            TokenKind::BitwiseAndAssign => BinOp::BitwiseAndAssign,
            TokenKind::BitwiseOrAssign => BinOp::BitwiseOrAssign,
            TokenKind::XorAssign => BinOp::XorAssign,
            TokenKind::LeftShiftAssign => BinOp::LeftShiftAssign,
            TokenKind::RightShiftAssign => BinOp::RightShiftAssign,
            TokenKind::Caret => BinOp::BitwiseXor,
            TokenKind::LeftShift => BinOp::LeftShift,
            TokenKind::RightShift => BinOp::RightShift,
            TokenKind::Equal => BinOp::Eq,
            TokenKind::NotEqual => BinOp::NotEq,
            TokenKind::Lt => BinOp::Less,
            TokenKind::Lte => BinOp::LessOrEq,
            TokenKind::GT => BinOp::Greater,
            TokenKind::Gte => BinOp::GreaterOrEq,
            TokenKind::LogicalOr => BinOp::LogicalOr,
            TokenKind::LogicalAnd => BinOp::LogicalAnd,
            TokenKind::Pipe => BinOp::BitwiseOr,
            TokenKind::Ampersand if p.peek_next().kind != &TokenKind::Mut => BinOp::BitwiseAnd,
            _ => return None,
        };
        // Don't bother checking for postfix placement; it's assumed if this were a postfix operator,
        // this method (`parse_binary_operator`) would never be called.
        let placement = op.placement();
        debug_assert!(placement.contains(OpPlacement::INFIX));
        if placement.contains(OpPlacement::PREFIX) {
            let lhs_whitespace = p.peek_prev_including_whitespace().kind.is_whitespace();
            let rhs_whitespace = !p.peek_next_including_whitespace().kind.could_begin_expression();
            if lhs_whitespace && !rhs_whitespace { return None; }
        }
        p.next();
        Some(op)
    }

    fn parse_prefix_operator(&self, p: &mut Parser) -> Option<(UnOp, SourceRange)> {
        let tok = p.cur();
        let mut range = tok.range;
        let op = match tok.kind {
            TokenKind::Sub        => UnOp::Neg,
            TokenKind::Add        => UnOp::Plus,
            TokenKind::LogicalNot => UnOp::Not,
            TokenKind::Tilde      => UnOp::BitwiseNot,
            TokenKind::Asterisk   => UnOp::Deref,
            TokenKind::Ampersand  => if let TokenKind::Mut = p.peek_next().kind {
                let mut_range = p.next().range;
                range = source_info::concat(range, mut_range);
                UnOp::AddrOfMut
            } else {
                UnOp::AddrOf
            },
            _ => return None,
        };
        debug_assert!(op.placement().contains(OpPlacement::PREFIX));
        p.next();
        Some((op, range))
    }

    fn parse_postfix_operator(&self, p: &mut Parser) -> Option<(UnOp, SourceRange)> {
        let lhs_whitespace = p.peek_prev_including_whitespace().kind.is_whitespace();
        let tok = p.cur();
        let mut range = tok.range;
        let op = match tok.kind {
            TokenKind::Asterisk => if let TokenKind::Mut = p.peek_next().kind {
                let mut_range = p.next().range;
                range = source_info::concat(range, mut_range);
                UnOp::PointerMut
            } else {
                UnOp::Pointer
            },
            _ => return None,
        };
        let placement = op.placement();
        debug_assert!(placement.contains(OpPlacement::POSTFIX));
        if placement.contains(OpPlacement::PREFIX) {
            debug_assert!(
                placement.contains(OpPlacement::INFIX),
                "Operators that can be prefix and postfix but not infix are not supported. See https://github.com/dusk-lang/dusk/issues/14"
            );
            let rhs_whitespace = !p.peek_next_including_whitespace().kind.could_begin_expression();
            if lhs_whitespace || !rhs_whitespace { return None; }
        }
        p.next();

        Some((op, range))
    }

    fn try_parse_term(&self, p: &mut Parser, b: &mut ast::Builder, parse_struct_lits: bool) -> ParseResult<ExprId> {
        let mut term = self.try_parse_restricted_term(p, b)?;
        let range = self.get_range(term);
        if parse_struct_lits
            && let TokenKind::OpenCurly = p.cur().kind {
                p.next();
                let mut fields = Vec::new();
                let field_list = self.begin_list(p, TokenKind::could_begin_struct_literal_field, [TokenKind::Comma], Some(TokenKind::CloseCurly));
                let close_curly_range = loop {
                    match p.cur().kind {
                        TokenKind::Eof => panic!("Unexpected eof while parsing struct literal"),
                        TokenKind::CloseCurly => {
                            let close_curly_range = p.cur().range;
                            p.next();
                            break close_curly_range;
                        },
                        _ => {
                            if let &TokenKind::Ident(name) = p.cur().kind {
                                self.start_next_list_item(p, field_list.id());
                                p.next();
                                self.eat_tok(p, TokenKind::Colon)?;
                                let expr = self.parse_expr(p, b).unwrap_or(ERROR_TYPE);
                                fields.push(
                                    FieldAssignment { name, expr }
                                );
                                self.eat_separators(p);
                            } else {
                                let range = p.cur().range;
                                self.diag.report_error("unexpected token", range, "expected field name");
                                p.next();
                            }
                        }
                    }
                };
                let lit_range = source_info::concat(range, close_curly_range);
                term = self.struct_lit(b, term, fields, lit_range);
            }
        while let TokenKind::As = p.cur().kind {
            let as_range = p.cur().range;
            p.next();
            let (ty, ty_range) = self.parse_type(p, b);
            let range = source_info::concat(as_range, ty_range);
            term = self.cast(b, term, ty, range);
        }
        Ok(term)
    }

    fn parse_decl_ref(&self, p: &mut Parser, b: &mut ast::Builder, base_expr: Option<ExprId>, name: Sym) -> ParseResult<ExprId> {
        let name_range = p.cur().range;
        let mut generic_args_maybe = None;
        p.next();
        if !self.has_implicit_separator(p) && matches!(p.cur().kind, TokenKind::OpenGenerics) {
            let open_square_bracket_range = p.cur().range;
            p.next();
            let generic_arg_list = self.begin_list(p, TokenKind::could_begin_expression, [TokenKind::Comma], Some(TokenKind::CloseGenerics));
            let mut generic_args = Vec::new();
            loop {
                let kind = p.cur().kind;
                match kind {
                    TokenKind::CloseGenerics => {
                        p.next();
                        break;
                    }
                    TokenKind::Eof => {
                        self.diag.push(
                            Error::new("unclosed generic argument list")
                                .adding_primary_range(open_square_bracket_range, "generic argument list began here")
                        );
                        return Err(ParseError::Eof);
                    }
                    _ => {
                        self.start_next_list_item(p, generic_arg_list.id());
                        if let Ok(arg) = self.parse_expr(p, b) {
                            generic_args.push(arg);
                            self.eat_separators(p);
                        }
                    }
                }
            }

            generic_args_maybe = Some(generic_args);
        }
        let generic_ctx = b.begin_decl_ref_generic_ctx(self);
        let mut args = SmallVec::new();
        let mut has_parens = false;
        if !self.has_implicit_separator(p) && matches!(p.cur().kind, TokenKind::LeftParen) {
            has_parens = true;
            p.next();
            let arg_list = self.begin_list(p, TokenKind::could_begin_expression, [TokenKind::Comma], Some(TokenKind::RightParen));
            loop {
                match p.cur().kind {
                    TokenKind::RightParen => {
                        p.next();
                        break;
                    }
                    TokenKind::Eof => {
                        panic!("Reached eof in middle of decl ref");
                    }
                    _ => {
                        self.start_next_list_item(p, arg_list.id());
                        if let Ok(arg) = self.parse_expr(p, b) {
                            args.push(arg);
                            self.eat_separators(p);
                        }
                    }
                }
            }
        }
        Ok(
            self.decl_ref(
                b,
                base_expr,
                name,
                generic_args_maybe,
                args,
                has_parens,
                name_range,
                generic_ctx,
            )
        )
    }

    fn parse_while(&self, p: &mut Parser, b: &mut ast::Builder, label: Option<Ident>) -> ParseResult<ExprId> {
        let while_range = self.eat_tok(p, TokenKind::While)?;
        let condition = self.parse_non_struct_lit_expr(p, b);
        let looop = b.begin_loop(self, label);
        let loop_id = looop.id();
        let (scope, scope_range) = self.parse_scope(p, b, &[])?;
        b.end_loop(self, looop);
        Ok(self.while_expr(b, loop_id, condition, scope, source_info::concat(while_range, scope_range)))
    }

    fn parse_for(&self, p: &mut Parser, b: &mut ast::Builder, label: Option<Ident>) -> ParseResult<ExprId> {
        let for_range = self.eat_tok(p, TokenKind::For)?;
        let is_mut = matches!(p.cur().kind, TokenKind::Mut);
        if is_mut {
            p.next();
        }
        let var_name = self.eat_ident(p)?;
        let var_ty = matches!(p.cur().kind, TokenKind::Colon).then(|| {
            p.next();
            self.parse_type(p, b).0
        });
        self.eat_tok(p, TokenKind::In)?;
        let lower_bound = self.parse_expr(p, b).unwrap_or_else(|err| err);
        self.eat_tok(p, TokenKind::DoubleDot)?;
        let upper_bound = self.parse_non_struct_lit_expr(p, b);
        let stored_decl_id = b.next_stored_decl();
        let binding_decl = self.add_decl(b, ast::Decl::LoopBinding { id: stored_decl_id, is_mut }, var_name.symbol, var_ty, var_name.range);
        let binding_decl = ImperScopedDecl {
            name: var_name.symbol,
            id: binding_decl,
        };
        let looop = b.begin_loop(self, label);
        let loop_id = looop.id();
        let (scope, _scope_range) = self.parse_scope(p, b, &[binding_decl])?;
        b.end_loop(self, looop);
        Ok(self.for_expr(b, loop_id, binding_decl.id, lower_bound, upper_bound, scope, for_range))
    }

    /// A restricted term doesn't include cast or struct literal expressions
    /// The `op` parameter grants the ability for the parser to special-case unary operators depending on what the term is.
    /// For example, the term `-128` is mapped in the AST as `IntLit(-128)` instead of `Negate(IntLit(128))`.
    /// If the `op` parameter is handled specially, it must be set to `None` before returning.
    fn try_parse_restricted_term_impl(&self, p: &mut Parser, b: &mut ast::Builder, op: &mut Option<(UnOp, SourceRange)>) -> ParseResult<ExprId> {
        if let Some(op) = self.parse_prefix_operator(p) {
            let mut op = Some(op);
            let term = self.try_parse_restricted_term_impl(p, b, &mut op)
                .unwrap_or_else(|tok| panic!("Expected expression after unary operator, found {:?}", tok));
            let term_range = self.get_range(term);

            return if let Some((op, op_range)) = op {
                Ok(self.un_op(b, op, term, source_info::concat(op_range, term_range)))
            } else {
                Ok(term)
            };
        }

        match p.cur().kind {
            TokenKind::LeftParen => {
                let open_paren_range = p.cur().range;
                p.next();
                let expr = self.parse_expr(p, b).unwrap_or_else(|err| err);
                if let TokenKind::RightParen = p.cur().kind {}
                else {
                    self.diag.push(
                        Error::new("unclosed parentheses")
                            .adding_primary_range(p.cur().range, "paren here")
                    );
                }
                let close_paren_range = p.cur().range;
                *ef!(&mut expr.range) = source_info::concat(open_paren_range, close_paren_range);
                p.next();
                Ok(expr)
            },
            TokenKind::DebugMark => {
                p.next();
                self.eat_tok(p, TokenKind::LeftParen)?;
                let expr = if let Ok(expr) = self.parse_expr(p, b) {
                    self.debug_mark_expr(expr);
                    expr
                } else {
                    ERROR_EXPR
                };
                self.eat_tok(p, TokenKind::RightParen)?;
                Ok(expr)
            },
            &TokenKind::IntLit(val) => {
                let mut val = BigInt::from(val);
                let mut range = p.cur().range;
                // Special-case negative integer literals (see more above)
                if let &mut Some((UnOp::Neg, op_range)) = op {
                    val = -val;
                    range = source_info::concat(range, op_range);
                    *op = None;
                };
                let lit = self.int_lit(b, val, range);
                p.next();
                Ok(lit)
            },
            &TokenKind::DecLit(val) => {
                let lit = self.dec_lit(b, val, p.cur().range);
                p.next();
                Ok(lit)
            },
            TokenKind::StrLit(val) => {
                let val = val.clone();
                let lit = self.str_lit(b, val, p.cur().range);
                p.next();
                Ok(lit)
            },
            &TokenKind::CharLit(val) => {
                let lit = self.char_lit(b, val, p.cur().range);
                p.next();
                Ok(lit)
            },
            TokenKind::True => {
                let lit = self.bool_lit(b, true, p.cur().range);
                p.next();
                Ok(lit)
            },
            TokenKind::False => {
                let lit = self.bool_lit(b, false, p.cur().range);
                p.next();
                Ok(lit)
            },
            &TokenKind::Ident(name) => Ok(self.parse_decl_ref(p, b, None, name)?),
            TokenKind::Do => {
                let do_range = self.eat_tok(p, TokenKind::Do)?;
                let (scope, scope_range) = self.parse_scope(p, b, &[])?;
                Ok(self.do_expr(b, scope, source_info::concat(do_range, scope_range)))
            },
            TokenKind::Module => self.parse_module(p, b),
            TokenKind::ExternModule => self.parse_extern_module(p, b),
            TokenKind::Struct => self.parse_struct(p, b),
            TokenKind::Enum => self.parse_enum(p, b),
            TokenKind::If => self.parse_if(p, b),
            TokenKind::While => self.parse_while(p, b, None),
            TokenKind::For => self.parse_for(p, b, None),
            TokenKind::Colon => {
                self.eat_tok(p, TokenKind::Colon)?;
                let label = self.eat_ident(p)?;
                match p.cur().kind {
                    TokenKind::While => self.parse_while(p, b, Some(label)),
                    TokenKind::For => self.parse_for(p, b, Some(label)),
                    unexpected_token => {
                        let unexpected_token = unexpected_token.clone();
                        let range = p.cur().range;
                        self.diag.push(
                            Error::new("unexpected token")
                                .adding_primary_range(range, "expected `while` or `for` instead")
                        );
                        Err(ParseError::unexpected_token(unexpected_token))
                    },
                }
            },
            TokenKind::Switch => self.parse_switch(p, b),
            TokenKind::Return => {
                let ret_range = p.cur().range;
                p.next();
                let ret_expr = self.try_parse_expr(p, b, true).unwrap_or(ast::VOID_EXPR);
                let expr_range = self.get_range(ret_expr);
                Ok(self.ret(b, ret_expr, source_info::concat(ret_range, expr_range)))
            },
            TokenKind::Break => {
                let range = p.cur().range;
                p.next();
                let label = matches!(p.cur().kind, TokenKind::Colon).then(|| {
                    p.next();
                    self.eat_ident(p).ok()
                }).flatten();
                Ok(self.break_expr(b, range, label))
            },
            TokenKind::Continue => {
                let range = p.cur().range;
                p.next();
                let label = matches!(p.cur().kind, TokenKind::Colon).then(|| {
                    p.next();
                    self.eat_ident(p).ok()
                }).flatten();
                Ok(self.continue_expr(b, range, label))
            },
            TokenKind::Fn => {
                // Parse function types
                let fn_range = p.cur().range;
                p.next();
                self.eat_tok(p, TokenKind::LeftParen)?;
                let mut param_tys = Vec::new();
                let param_ty_list = self.begin_list(p, TokenKind::could_begin_expression, [TokenKind::Comma], Some(TokenKind::RightParen));
                loop {
                    match p.cur().kind {
                        TokenKind::Eof => panic!("Unexpected eof while parsing function type"),
                        TokenKind::RightParen => break,
                        _ => {
                            self.start_next_list_item(p, param_ty_list.id());
                            param_tys.push(self.parse_type(p, b).0);
                            self.eat_separators(p);
                        },
                    }
                }
                self.eat_tok(p, TokenKind::RightParen)?;
                let ret_ty = if matches!(p.cur().kind, TokenKind::ReturnArrow) {
                    p.next();
                    self.parse_type(p, b).0
                } else {
                    VOID_TYPE
                };
                // TODO: parse C variadic parameter
                Ok(self.fn_type(b, param_tys, false, ret_ty, fn_range))
            },
            x => Err(ParseError::unexpected_token(x.clone())),
        }.and_then(|mut expr| {
            // Parse arbitrary sequence of postfix operators and member refs
            loop {
                let mut modified = false;
                while let Some((op, mut range)) = self.parse_postfix_operator(p) {
                    range = source_info::concat(range, self.get_range(expr));
                    expr = self.un_op(b, op, expr, range);

                    modified = true;
                }
                while p.cur().kind == &TokenKind::Dot && !self.has_implicit_separator(p) {
                    let dot_range = p.cur().range;
                    let name = match p.next().kind {
                        &TokenKind::Ident(name) => name,
                        TokenKind::CloseGenerics | TokenKind::CloseCurly | TokenKind::RightParen | TokenKind::Comma => {
                            let range = p.cur().range;
                            self.diag.report_error("expected identifier after '.'", dot_range, "'.' here")
                                .adding_secondary_range_with_msg(range, "note: found this instead");
                            return Ok(expr)
                        },
                        _ => {
                            self.diag.push(
                                Error::new("expected identifier after '.'")
                                    .adding_primary_range(dot_range, "'.' here")
                                    .adding_secondary_range(p.cur().range, "note: found this instead")
                            );
                            p.next();
                            return Ok(expr)
                        }
                    };
                    expr = self.parse_decl_ref(p, b, Some(expr), name)?;

                    modified = true;
                }
                if !modified { break; }
            }
            Ok(expr)
        })
    }

    /// A restricted term doesn't include cast or struct literal expressions
    fn try_parse_restricted_term(&self, p: &mut Parser, b: &mut ast::Builder) -> ParseResult<ExprId> {
        self.try_parse_restricted_term_impl(p, b, &mut None)
    }

    fn try_parse_expr(&self, p: &mut Parser, b: &mut ast::Builder, parse_struct_lits: bool) -> ParseResult<ExprId> {
        const INLINE: usize = 5;
        let mut expr_stack = SmallVec::<[ExprId; INLINE]>::new();
        let mut op_stack = SmallVec::<[BinOp; INLINE]>::new();
        expr_stack.push(self.try_parse_term(p, b, parse_struct_lits)?);

        // It's kind of silly that this is a macro, but I'm not aware of any other
        // way to do it without upsetting the borrow checker?
        macro_rules! pop_stacks {
            () => {
                let rhs = expr_stack.pop().unwrap();
                let lhs = expr_stack.pop().unwrap();
                let next_instr = op_stack.pop().unwrap();
                let range = source_info::concat(
                    self.get_range(lhs),
                    self.get_range(rhs),
                );
                expr_stack.push(self.bin_op(b, next_instr, lhs, rhs, range));
            }
        }

        while let Some(op) = self.parse_binary_operator(p) {
            while let Some(other_op) = op_stack.last() {
                if other_op.precedence() > op.precedence() {
                    break;
                }

                pop_stacks!();
            }
            op_stack.push(op);
            expr_stack.push(self.try_parse_term(p, b, parse_struct_lits)?);
        }
        while !op_stack.is_empty() { pop_stacks!(); }

        Ok(expr_stack.pop().unwrap())
    }

    fn parse_non_struct_lit_expr(&self, p: &mut Parser, b: &mut ast::Builder) -> ExprId {
        self.try_parse_expr(p, b, false)
            .unwrap_or_else(|tok| panic!("UNHANDLED TERM: {:#?}", tok))
    }
    // Difference between try_parse_expr and parse_expr:
    // It is possible for try_parse_expr to return Err, even in a perfectly legal program.
    // If parse_expr() return Err, it always signals an invalid program.
    fn parse_expr(&self, p: &mut Parser, b: &mut ast::Builder) -> Result<ExprId, ExprId> {
        match self.try_parse_expr(p, b, true) {
            Ok(expr) => Ok(expr),
            Err(_token) => {
                self.diag.push(
                    Error::new("unrecognized term")
                        .adding_primary_range(p.cur().range, "term here")
                );
                // try_parse_expr() does not advance on failure. So move to the next token in order to avoid an infinite loop
                let range = p.cur().range;
                p.next();
                Err(self.error_expr(b, range))
            }
        }
    }

    fn parse_if(&self, p: &mut Parser, b: &mut ast::Builder) -> ParseResult<ExprId> {
        let if_range = self.eat_tok(p, TokenKind::If)?;
        let condition = self.parse_non_struct_lit_expr(p, b);
        let (then_scope, then_range) = self.parse_scope(p, b, &[])?;
        let mut range = source_info::concat(if_range, then_range);
        let else_scope = match p.cur().kind {
            TokenKind::Else => match p.next().kind {
                TokenKind::If => {
                    let scope = self.begin_imper_scope(b);
                    let scope_id = scope.id();
                    let if_expr = self.parse_if(p, b)?;
                    let if_range = self.get_range(if_expr);
                    range = source_info::concat(range, if_range);
                    self.stmt(b, if_expr, false);
                    self.end_imper_scope(b, scope, true);
                    Some(scope_id)
                },
                TokenKind::OpenCurly => {
                    let (else_scope, else_range) = self.parse_scope(p, b, &[])?;
                    range = source_info::concat(range, else_range);
                    Some(else_scope)
                },
                _ => panic!("{}", "Expected '{' or 'if' after 'else'"),
            },
            _ => None,
        };
        Ok(self.if_expr(b, condition, then_scope, else_scope, range))
    }

    fn parse_switch(&self, p: &mut Parser, b: &mut ast::Builder) -> ParseResult<ExprId> {
        let switch_range = self.eat_tok(p, TokenKind::Switch)?;
        let scrutinee = self.parse_non_struct_lit_expr(p, b);
        self.eat_tok(p, TokenKind::OpenCurly)?;
        let case_list = self.begin_list(p, TokenKind::could_begin_pattern, [TokenKind::Comma, TokenKind::Semicolon], Some(TokenKind::CloseCurly));
        let mut cases = Vec::new();
        let pattern_matching_context = self.mutable_state.try_write().unwrap().ast.pattern_matching_contexts.push(PatternMatchingContext::new(scrutinee));
        let close_curly_range = loop {
            match p.cur().kind {
                TokenKind::Eof => {
                    self.diag.report_error("unexpected end of file while parsing `switch` body", switch_range, "`switch` started here");
                    return Err(ParseError::Eof);
                },
                TokenKind::CloseCurly => {
                    let close_curly_range = p.cur().range;
                    p.next();
                    break close_curly_range;
                },
                _ => {
                    self.start_next_list_item(p, case_list.id());
                    let pattern = self.parse_pattern(p, b, pattern_matching_context, ORIGINAL_SCRUTINEE_VALUE, scrutinee)?;
                    let bindings = self.get_pattern_bindings(&pattern);
                    self.eat_tok(p, TokenKind::Colon)?;
                    let (scope, scope_range) = match p.cur().kind {
                        TokenKind::OpenCurly => {
                            let scope = self.parse_scope(p, b, &bindings)?;
                            self.eat_separators(p);
                            scope
                        },
                        _ => {
                            let scope = self.begin_imper_scope(b);
                            let scope_id = scope.id();
                            for decl in bindings {
                                self.imper_scoped_decl(b, decl);
                            }
                            let case_expr = self.parse_expr(p, b).unwrap_or_else(|err| err);
                            let separators = self.eat_separators(p);
                            let has_semicolon = matches!(separators, SeparatorResult::Explicit(TokenKind::Semicolon));
                            self.stmt(b, case_expr, has_semicolon);
                            self.end_imper_scope(b, scope, !has_semicolon);
                            let scope_range = self.get_range(case_expr);
                            (scope_id, scope_range)
                        }
                    };
                    let switch_case = SwitchCase {
                        pattern,
                        scope,
                        scope_range,
                    };
                    cases.push(switch_case);
                }
            }
        };

        let range = source_info::concat(switch_range, close_curly_range);
        Ok(self.switch_expr(b, scrutinee, pattern_matching_context, cases, range))
    }

    fn parse_attribute(&self, b: &mut ast::Builder, p: &mut Parser, condition_ns: &mut Option<ConditionNsId>) -> ParseResult<GlobalAttrId> { // TODO: make this return local attr ID
        let at_range = self.eat_tok(p, TokenKind::AtSign)?;

        let attr_ident = self.eat_ident(p)?;
        let is_requires = attr_ident.symbol == self.ast.known_idents.requires;
        let is_guarantees = attr_ident.symbol == self.ast.known_idents.guarantees;
        let is_comptime = attr_ident.symbol == self.ast.known_idents.comptime;
        let is_compiler_test = attr_ident.symbol == self.ast.known_idents.compiler_test;
        let is_condition = is_requires || is_guarantees;

        let make_bare_attr = || if is_requires {
            Attribute::Requires(ERROR_EXPR)
        } else if is_guarantees {
            Attribute::Guarantees(ERROR_EXPR)
        } else if is_comptime {
            Attribute::Comptime
        } else {
            Attribute::Error(Some(attr_ident))
        };

        if !is_condition && !is_comptime && !is_compiler_test {
            self.diag.push(
                Error::new(format!("unrecognized attribute '{}'", self.interner.read().unwrap().resolve(attr_ident.symbol).unwrap()))
                    .adding_primary_range(attr_ident.range, "")
            );
        }
        let (attr, final_tok_range) = if matches!(p.cur().kind, TokenKind::LeftParen) {
            let left_paren_range = p.cur().range;
            p.next();
            let attr_arg_list = self.begin_list(p, TokenKind::could_begin_expression, [TokenKind::Comma], Some(TokenKind::RightParen));
            let mut num_items = 0usize;
            let mut compiler_test_condition = CompilerTestCondition::Success;
            let mut compiler_test_condition_range = None;
            let mut arguments = Vec::new();
            let mut condition_namespace = None;
            loop {
                match p.cur().kind {
                    TokenKind::RightParen => {
                        let right_paren_range = p.cur().range;
                        if num_items == 0 && !is_condition {
                            let paren_range = left_paren_range + p.cur().range;
                            self.diag.push(
                                Error::new("unexpected empty argument list on attribute")
                                    .adding_primary_range(paren_range, "try removing these parentheses")
                            );
                        }
                        p.next();

                        break if is_condition {
                            let attr_str = if is_requires {
                                "requires"
                            } else if is_guarantees {
                                "guarantees"
                            } else {
                                unreachable!()
                            };
                            if arguments.is_empty() {
                                self.diag.report_error_no_range_msg(format!("no condition provided to @{} attribute", attr_str), attr_ident.range);
                            } else if arguments.len() > 1 {
                                let mut err = Error::new("{} arguments provided to @{} attribute, expected exactly 1");
                                err.add_primary_range(attr_ident.range, "");
                                for &arg in &arguments[1..] {
                                    err.add_secondary_range(arg, "extra argument here");
                                }
                                self.diag.push(err);
                            }
                            let arg = arguments.first().copied().unwrap_or(ERROR_EXPR);
                            let kind = if is_requires {
                                Attribute::Requires(arg)
                            } else if is_guarantees {
                                Attribute::Guarantees(arg)
                            } else {
                                unreachable!();
                            };
                            (kind, right_paren_range)
                        } else if is_comptime {
                            let plural = if arguments.len() > 1 {
                                "s"
                            } else {
                                ""
                            };
                            if !arguments.is_empty() {
                                let mut err = Error::new(format!("argument{} passed to @comptime attribute", plural))
                                    .adding_primary_range(attr_ident.range, "");
                                for arg in arguments {
                                    err.add_secondary_range(arg, "argument here");
                                }
                                self.diag.push(
                                    err
                                );
                            }
                            (Attribute::Comptime, right_paren_range)
                        } else if is_compiler_test {
                            (Attribute::CompilerTest { condition: compiler_test_condition, condition_range: compiler_test_condition_range, arguments }, right_paren_range)
                        } else {
                            (Attribute::Error(Some(attr_ident)), right_paren_range)
                        }
                    },
                    TokenKind::Eof => {
                        panic!("reached eof in the middle of attribute")
                    },
                    _ => {
                        self.start_next_list_item(p, attr_arg_list.id());
                        if is_compiler_test && num_items == 0 {
                            let condition = self.eat_ident(p).ok();
                            (compiler_test_condition, compiler_test_condition_range) = if let Some(condition) = condition {
                                self.eat_separators(p);
                                if condition.symbol == self.ast.known_idents.failure {
                                    (CompilerTestCondition::Failure, Some(condition.range))
                                } else {
                                    if condition.symbol != self.ast.known_idents.success {
                                        self.diag.report_error(
                                            format!("unrecognized compiler test condition '{}'", self.interner.read().unwrap().resolve(condition.symbol).unwrap()),
                                            condition.range,
                                            "should be 'success' or 'failure'"
                                        );
                                    }
                                    (CompilerTestCondition::Success, Some(condition.range))
                                }
                            } else {
                                p.next();
                                (CompilerTestCondition::Success, None)
                            };
                        } else {
                            if is_condition && condition_namespace.is_none() {
                                condition_namespace = {
                                    let condition_kind = if is_requires {
                                        ConditionKind::Requirement
                                    } else if is_guarantees {
                                        ConditionKind::Guarantee
                                    } else {
                                        unreachable!();
                                    };
                                    // Lazily create condition namespace if necessary
                                    let ns = if let &mut Some(condition_ns) = condition_ns {
                                        condition_ns
                                    } else {
                                        let ns = self.create_condition_namespace(b);
                                        *condition_ns = Some(ns);
                                        ns
                                    };
                                    Some(self.enter_condition_namespace(b, ns, condition_kind))
                                };
                            }

                            let arg = self.parse_expr(p, b).unwrap_or_else(|err| err);
                            arguments.push(arg);
                            self.eat_separators(p);
                        }
                        num_items += 1;
                    }
                }
            }
        } else {
            (make_bare_attr(), attr_ident.range)
        };
        let range = source_info::concat(at_range, final_tok_range);
        if matches!(attr, Attribute::CompilerTest { .. }) && !matches!(self.mode, CompilerMode::TestCompiler | CompilerMode::Dls) {
            self.diag.report_error("unexpected 'compiler_test' attribute", attr_ident.range, "not supported outside of 'test-compiler' mode");
        }

        Ok(self.add_attr(b, attr, range))
    }

    fn parse_pattern(&self, p: &mut Parser, b: &mut ast::Builder, context: PatternMatchingContextId, scrutinee: SwitchScrutineeValueId, root_scrutinee: ExprId) -> ParseResult<Pattern> {
        let initial_tok = p.cur();
        let initial_range = initial_tok.range;
        match initial_tok.kind {
            TokenKind::Dot => {
                p.next();
                let name = self.eat_ident(p)?;
                let range = source_info::concat(initial_range, name.range);
                let mut payload = None;
                if self.try_eat_tok(p, TokenKind::LeftParen).is_some() {
                    let payload_list = self.begin_list(p, TokenKind::could_begin_pattern, [TokenKind::Comma], Some(TokenKind::RightParen));
                    let mut payload_patterns = Vec::new();
                    loop {
                        match p.cur().kind {
                            TokenKind::Eof => panic!("Unexpected eof while parsing scope"),
                            TokenKind::RightParen => {
                                p.next();
                                break;
                            },
                            _ => {
                                self.start_next_list_item(p, payload_list.id());
                                let payload_scrutinee = self.mutable_state.try_write().unwrap().ast.pattern_matching_contexts[context].add_scrutinee_value(SwitchScrutineeValue::EnumPayload { enum_value: scrutinee, variant_name: name.symbol });
                                let payload_pattern = self.parse_pattern(p, b, context, payload_scrutinee, root_scrutinee)?;
                                if !payload_patterns.is_empty() {
                                    todo!("implement tuple destructuring");
                                }
                                payload_patterns.push(payload_pattern);
                            },
                        }
                    }

                    assert!(payload_patterns.len() <= 1);
                    if payload_patterns.len() == 1 {
                        payload = Some(Box::new(payload_patterns.into_iter().next().unwrap()));
                    }
                }
                let payload = payload.unwrap_or_else(|| {
                    let payload_scrutinee = self.mutable_state.try_write().unwrap().ast.pattern_matching_contexts[context].add_scrutinee_value(SwitchScrutineeValue::EnumPayload { enum_value: scrutinee, variant_name: name.symbol });
                    Box::new(Pattern { kind: PatternKind::AnonymousCatchAll(SourceRange::default()), scrutinee: payload_scrutinee })
                });
                Ok(Pattern {
                    kind: PatternKind::ContextualMember { name, range, payload: Some(payload) },
                    scrutinee,
                })
            },
            &TokenKind::Ident(name) => {
                p.next();
                if name == self.ast.known_idents.underscore {
                    Ok(Pattern {
                        kind: PatternKind::AnonymousCatchAll(initial_range),
                        scrutinee,
                    })
                } else {
                    let name = Ident { symbol: name, range: initial_range };
                    let binding_decl = self.add_decl(b, ast::Decl::PatternBinding { context, scrutinee, root_scrutinee, is_mut: false }, name.symbol, None, name.range);
                    Ok(Pattern {
                        kind: PatternKind::NamedCatchAll { name, binding_decl },
                        scrutinee,
                    })
                }
            },
            &TokenKind::IntLit(value) => {
                p.next();
                Ok(Pattern {
                    kind: PatternKind::IntLit { value, range: initial_range },
                    scrutinee,
                })
            },
            tok => panic!("unexpected token {:?}", tok),
        }
    }

    fn eat_tok(&self, p: &mut Parser, kind: TokenKind) -> ParseResult<SourceRange> {
        let Token { kind: cur_kind, range } = p.cur();
        if cur_kind != &kind {
            let cur_kind = cur_kind.clone();
            self.diag.push(
                Error::new("unexpected token")
                    .adding_primary_range(range, format!("expected {:?} instead", kind)) // TODO: user-facing pretty-printing of token kinds
            );
            Err(ParseError::unexpected_token(cur_kind))
        } else {
            p.next();
            Ok(range)
        }
    }

    fn try_eat_tok(&self, p: &mut Parser, kind: TokenKind) -> Option<SourceRange> {
        let Token { kind: cur_kind, range } = p.cur();
        if cur_kind != &kind {
            None
        } else {
            p.next();
            Some(range)
        }
    }

    fn eat_ident(&self, p: &mut Parser) -> ParseResult<Ident> {
        let Token { kind, range } = p.cur();
        if let &TokenKind::Ident(symbol) = kind {
            p.next();
            Ok(Ident { symbol, range })
        } else {
            self.diag.push(
                Error::new("unexpected token")
                    .adding_primary_range(range, "expected identifier")
            );
            Err(ParseError::unexpected_token(ExpectedToken::Identifier))
        }
    }
}

#[derive(Debug)]
enum AmbiguousGenericListKind {
    Ambiguous(Vec<Ident>),
    Arguments(Vec<ExprId>),
}

/// This exists because when we see the following tokens:
/// ```dusk
///     ident[
/// ```
///
/// There's no way to tell if it is the start of a generic constant, like this:
/// ```dusk
///     Array<|Element|> :: struct { ... }
/// ```
///
/// Or the start of a generic decl ref with explicit arguments, like this:
/// ```dusk
///     Array<|u8|>
/// ```
///
/// Through the process of parsing the generic list, we may come across tokens
/// that make it clear it could only be one of the two possibilities, or we
/// may not. So, there needs to be a way to store elements of the generic list
/// without altering the AST state until we know for sure what kind of list we're
/// dealing with. Once we do, we need to convert the "ambiguous" elements into the
/// proper format (either generic parameters or generic arguments).
#[derive(Debug)]
struct AmbiguousGenericList {
    kind: AmbiguousGenericListKind,
    /// Range from the opening square bracket to the closing one (or the last included token,
    /// if there was a parse error)
    range: SourceRange,
}

impl Driver {
    fn convert_ambiguous_generic_list_to_arguments(&self, b: &ast::Builder, idents: &Vec<Ident>) -> Vec<ExprId> {
        let mut arguments = Vec::new();
        for ident in idents {
            let generic_ctx = b.begin_decl_ref_generic_ctx(self);
            let ty = self.decl_ref(b, None, ident.symbol, None, SmallVec::new(), false, ident.range, generic_ctx);
            arguments.push(ty);
        }
        arguments
    }

    fn convert_ambiguous_generic_list_to_params(&self, idents: &Vec<Ident>) -> GenericParamList {
        let mut generic_params = GenericParamList::default();
        generic_params.ids.start = self.mutable_state.try_read().unwrap().ast.generic_params.peek_next_idx();
        for ident in idents {
            // Claim a GenericParamId for yourself, then set the `end` value to be one past the end
            let generic_param = self.mutable_state.try_write().unwrap().ast.generic_params.next_idx();
            generic_params.ids.end = generic_param + 1;

            generic_params.names.push(ident.symbol);
            generic_params.ranges.push(ident.range);
        }

        generic_params
    }

    fn parse_ambiguous_generic_list(&self, p: &mut Parser, b: &mut ast::Builder) -> ParseResult<AmbiguousGenericList> {
        let open_square_bracket_range = self.eat_tok(p, TokenKind::OpenGenerics)?;
        let mut list = AmbiguousGenericList {
            kind: AmbiguousGenericListKind::Ambiguous(Vec::new()),
            range: open_square_bracket_range
        };

        loop {
            match &mut list.kind {
                AmbiguousGenericListKind::Ambiguous(idents) => {
                    if let &TokenKind::Ident(symbol) = p.cur().kind {
                        if matches!(p.peek_next().kind, TokenKind::Comma) || matches!(p.peek_next().kind, TokenKind::CloseGenerics) {
                            // Still ambiguous; just an identifier
                            let range = p.cur().range;
                            idents.push(Ident { symbol, range  });
                            list.range = source_info::concat(list.range, range);
                            p.next();
                            while let TokenKind::Comma = p.cur().kind {
                                list.range = source_info::concat(list.range, p.cur().range);
                                p.next();
                            }
                            if let TokenKind::CloseGenerics = p.cur().kind {
                                break;
                            }
                        } else {
                            // Convert all previous items into expressions and let the next iteration loop handle the current item
                            let args = self.convert_ambiguous_generic_list_to_arguments(b, idents);
                            list.kind = AmbiguousGenericListKind::Arguments(args);
                        }
                    } else {
                        // Convert all previous items into expressions and let the next iteration loop handle the current item
                        let args = self.convert_ambiguous_generic_list_to_arguments(b, idents);
                        list.kind = AmbiguousGenericListKind::Arguments(args);
                    }
                },
                AmbiguousGenericListKind::Arguments(args) => {
                    let arg = self.parse_expr(p, b).unwrap_or_else(|err| err);
                    args.push(arg);
                    while let TokenKind::Comma = p.cur().kind {
                        list.range = source_info::concat(list.range, p.cur().range);
                        p.next();
                    }
                    if let TokenKind::CloseGenerics = p.cur().kind {
                        break;
                    }
                }
            }
        }

        let bracket_range = self.eat_tok(p, TokenKind::CloseGenerics)?;
        list.range = source_info::concat(list.range, bracket_range);

        Ok(list)
    }

    /// Parses any item. Used at the top-level, in modules, and within function declaration scopes.
    fn parse_item(&self, p: &mut Parser, b: &mut ast::Builder) -> ParseResult<Item> {
        match p.cur().kind {
            &TokenKind::Ident(name) => {
                let name = Ident { symbol: name, range: p.cur().range };
                if self.next_tok_has_implicit_separator(p) {
                    let expr = self.parse_expr(p, b).unwrap_or_else(|err| err);
                    Ok(Item::Expr(expr))
                } else if let TokenKind::OpenGenerics = p.peek_next().kind {
                    p.next();
                    let list = self.parse_ambiguous_generic_list(p, b)?;
                    if self.next_tok_has_implicit_separator(p) {
                        // THIS TODO IS DUPLICATED BELOW
                        todo!("explicit generic arguments at the top-level scope are not yet supported");
                    } else if let TokenKind::Colon = p.peek_next().kind {
                        let params = match list.kind {
                            AmbiguousGenericListKind::Ambiguous(idents) =>
                                self.convert_ambiguous_generic_list_to_params(&idents),
                            AmbiguousGenericListKind::Arguments(_args) => {
                                self.diag.push(
                                    Error::new("invalid syntax in generic parameter list")
                                        .adding_primary_range(list.range, "expected comma-separated list of identifiers")
                                );
                                GenericParamList::default()
                            }
                        };
                        let decl = self.parse_decl(name, params, p, b)?;
                        Ok(Item::Decl(decl))
                    } else {
                        // THIS TODO IS DUPLICATED ABOVE
                        todo!("explicit generic arguments at the top-level scope are not yet supported");
                    }
                } else if let TokenKind::Colon = p.peek_next().kind {
                    p.next();
                    let decl = self.parse_decl(name, GenericParamList::default(), p, b)?;
                    Ok(Item::Decl(decl))
                } else {
                    let expr = self.parse_expr(p, b).unwrap_or_else(|err| err);
                    Ok(Item::Expr(expr))
                }
            },
            TokenKind::Extend => {
                let expr = self.parse_extend_block(p, b)?;
                Ok(Item::Expr(expr))
            },
            TokenKind::Fn => {
                let decl = self.parse_fn(p, b)?;
                Ok(Item::Decl(decl))
            },
            TokenKind::AtSign => {
                let mut attributes = Vec::new();

                let mut condition_ns = None;
                let decl = loop {
                    let attr = self.parse_attribute(b, p, &mut condition_ns)?;
                    attributes.push(attr);
                    if p.cur().kind != &TokenKind::AtSign {
                        match self.parse_item(p, b)? {
                            Item::Decl(decl) => break decl,
                            Item::Expr(_) => unimplemented!("Attributes on expressions"),
                            Item::Attr(_) => unimplemented!("Attributes on attributes"),
                        }
                    }
                };
                if let Some(condition_ns) = condition_ns {
                    self.mutable_state.try_write().unwrap().ast.condition_ns[condition_ns].func = decl;
                }
                match df!(decl.ast) {
                    ast::Decl::Function { ref param_tys, .. } => {
                        for &attr in &attributes {
                            if let Attribute::CompilerTest { ref arguments, .. } = *b.get_ast(attr) && param_tys.len() != arguments.len() {
                                self.diag.report_error_no_range_msg(format!("number of arguments to @compiler_test attribute ({}) does not match number of function parameters ({})", arguments.len(), param_tys.len()), af!(attr.range));
                            }
                        }
                    },
                    _ => {
                        for &attr in &attributes {
                            match b.get_ast(attr) {
                                Attribute::Comptime => self.diag.push(
                                    Error::new("unexpected @comptime attribute")
                                        .adding_primary_range(af!(attr.range), "can only be applied to function declarations")
                                ),
                                Attribute::CompilerTest { .. } => self.diag.push(
                                    Error::new("unexpected @compiler_test attribute")
                                        .adding_primary_range(af!(attr.range), "can only be applied to function declarations")
                                ),
                                _ => {},
                            }
                        }
                    }
                }
                if let Some(&attr) = attributes.iter().find(|&&attr| matches!(b.get_ast(attr), Attribute::Comptime))
                    && !matches!(df!(decl.ast), ast::Decl::Function { .. }) {
                        self.diag.push(
                            Error::new("unexpected @comptime attribute")
                                .adding_primary_range(af!(attr.range), "can only be applied to function declarations")
                        );
                    }
                for &attr in &attributes {
                    self.mutable_state.try_write().unwrap().ast.attr_targets.insert(attr, decl);
                }
                self.mutable_state.try_write().unwrap().ast.decl_attributes.entry(decl).or_default()
                    .extend(attributes);
                Ok(Item::Decl(decl))
            },
            _ => {
                let expr = self.parse_expr(p, b).unwrap_or_else(|err| err);
                Ok(Item::Expr(expr))
            },
        }
    }

    fn parse_decl(&self, name: Ident, generic_param_list: GenericParamList, p: &mut Parser, b: &mut ast::Builder) -> ParseResult<DeclId> {
        let colon_range = self.eat_tok(p, TokenKind::Colon)?;
        let mut found_separator = true;
        let explicit_ty = match p.cur().kind {
            TokenKind::Ident(_) => Some(self.parse_type(p, b).0),
            _ => None,
        };

        let is_mut = match p.cur().kind {
            TokenKind::Assign => true,
            TokenKind::Colon => false,
            _ => {
                self.diag.push(
                    Error::new("expected '=' or ':' after ':' when parsing declaration")
                        .adding_primary_range(colon_range, "':' here")
                );
                found_separator = false;

                true
            }
        };

        if found_separator {
            p.next();
        }

        let generic_params = self.create_decls_for_generic_param_list(b, &generic_param_list);
        let generic_ctx = b.begin_decl_generic_ctx(self, generic_param_list.clone());
        let ns = self.begin_generic_context(b, generic_params);


        // If this is a module-scoped decl, we should add an imperative scope to the assigned expression, in order to
        // support manipulation of `ImperRoot` state.
        let imper_scope = b.is_in_mod_scope().then(|| {
            self.begin_imper_scope(b)
        });
        let root = self.parse_expr(p, b).unwrap_or_else(|err| err);
        drop(imper_scope);
        drop(ns);
        drop(generic_ctx);
        Ok(self.stored_decl(b, name.symbol, generic_param_list, explicit_ty, is_mut, root, name.range))
    }

    fn parse_module(&self, p: &mut Parser, b: &mut ast::Builder) -> ParseResult<ExprId> {
        let mod_range = self.eat_tok(p, TokenKind::Module)?;

        let (_mod_entry, module) = self.begin_module(b, None, mod_range);
        self.eat_tok(p, TokenKind::OpenCurly)?;
        let item_list = self.begin_list(p, TokenKind::could_begin_statement, [TokenKind::Semicolon], Some(TokenKind::CloseCurly));
        loop {
            match p.cur().kind {
                TokenKind::Eof => panic!("Unexpected eof while parsing scope"),
                TokenKind::CloseCurly => {
                    p.next();
                    break;
                },
                _ => {
                    self.start_next_list_item(p, item_list.id());
                    let item = self.parse_item(p, b)?;
                    if let Item::Expr(expr) = item {
                        self.diag.report_error("expressions are not allowed in the top-level of a module", expr, "delete this");
                    }
                    self.eat_separators(p);
                }
            }
        }
        Ok(module)
    }

    fn parse_extern_module(&self, p: &mut Parser, b: &mut ast::Builder) -> ParseResult<ExprId> {
        let mod_range = self.eat_tok(p, TokenKind::ExternModule)?;
        self.eat_tok(p, TokenKind::LeftParen)?;
        let library_path = self.parse_expr(p, b).unwrap_or_else(|err| err);
        self.eat_tok(p, TokenKind::RightParen)?;

        let extern_mod = self.mutable_state.try_write().unwrap().ast.extern_mods.push(ExternMod::new(library_path));

        let (_module_entry, module) = self.begin_module(b, Some(extern_mod), mod_range);
        self.eat_tok(p, TokenKind::OpenCurly)?;
        let item_list = self.begin_list(p, TokenKind::could_begin_statement, [TokenKind::Semicolon], Some(TokenKind::CloseCurly));
        loop {
            match p.cur().kind {
                TokenKind::Eof => panic!("Unexpected eof while parsing scope"),
                TokenKind::CloseCurly => {
                    p.next();
                    break;
                },
                _ => {
                    self.start_next_list_item(p, item_list.id());
                    let item = self.parse_item(p, b)?;
                    if let Item::Expr(expr) = item {
                        self.diag.report_error("expressions are not allowed in the top-level of a module", expr, "delete this");
                    }
                    self.eat_separators(p);
                }
            }
        }
        Ok(module)
    }

    // From open curly to close curly
    fn parse_struct_body(&self, p: &mut Parser, b: &mut ast::Builder, additional_range: Option<SourceRange>) -> ParseResult<ExprId> {
        let open_curly_range = self.eat_tok(p, TokenKind::OpenCurly)?;

        let mut fields = Vec::new();
        let (expr, strukt) = self.reserve_struct(b);
        let mut used_names = HashMap::new();
        let field_list = self.begin_list(p, TokenKind::could_begin_struct_field, [TokenKind::Comma], Some(TokenKind::CloseCurly));
        let close_curly_range = loop {
            match p.cur().kind {
                TokenKind::Eof => panic!("Unexpected eof while parsing struct expression"),
                TokenKind::CloseCurly => {
                    let close_curly_range = p.cur().range;
                    p.next();
                    break close_curly_range;
                },
                _ => {
                    self.start_next_list_item(p, field_list.id());
                    if let Token { kind: &TokenKind::Ident(name), range: ident_range } = p.cur() {
                        p.next();
                        self.eat_tok(p, TokenKind::Colon)?;
                        let (ty, ty_range) = self.parse_type(p, b);
                        let index = fields.len();
                        let range = source_info::concat(ident_range, ty_range);
                        fields.push(self.field_decl(b, name, strukt, ty, index, range));
                        if let Some(first_range) = used_names.get(&name).copied() {
                            let interner = self.interner.read().unwrap();
                            let name_str = interner.resolve(name).unwrap();
                            self.diag.report_error_no_range_msg(format!("field with name '{}' already exists", name_str), ident_range)
                                .adding_secondary_range_with_msg(first_range, "first field with that name here");
                        } else {
                            used_names.insert(name, ident_range);
                        }
                        self.eat_separators(p);
                    } else {
                        let range = p.cur().range;
                        self.diag.report_error("unexpected token", range, "expected field name");
                        p.next();
                    }
                }
            }
        };
        let mut range = source_info::concat(open_curly_range, close_curly_range);
        if let Some(additional_range) = additional_range {
            range = source_info::concat(range, additional_range);
        }
        self.finish_struct(fields, range, expr, strukt);

        Ok(expr)
    }

    fn parse_struct(&self, p: &mut Parser, b: &mut ast::Builder) -> ParseResult<ExprId> {
        let struct_range = self.eat_tok(p, TokenKind::Struct)?;
        self.parse_struct_body(p, b, Some(struct_range))
    }

    fn parse_enum(&self, p: &mut Parser, b: &mut ast::Builder) -> ParseResult<ExprId> {
        let enum_range = self.eat_tok(p, TokenKind::Enum)?;
        self.eat_tok(p, TokenKind::OpenCurly)?;

        let (expr, enuum) = self.reserve_enum(b);

        let mut variants = Vec::new();
        let variant_list = self.begin_list(p, TokenKind::could_begin_variant_decl, [TokenKind::Comma], Some(TokenKind::CloseCurly));
        let close_curly_range = loop {
            match p.cur().kind {
                TokenKind::Eof => panic!("Unexpected eof while parsing struct expression"),
                TokenKind::CloseCurly => {
                    let close_curly_range = p.cur().range;
                    p.next();
                    break close_curly_range;
                },
                _ => {
                    self.start_next_list_item(p, variant_list.id());
                    if let Token { kind: &TokenKind::Ident(name), range: ident_range } = p.cur() {
                        p.next();
                        let index = variants.len();
                        let payload_ty = match p.cur().kind {
                            TokenKind::LeftParen => {
                                p.next();
                                let (payload_ty, _) = self.parse_type(p, b);
                                self.eat_tok(p, TokenKind::RightParen)?;
                                Some(payload_ty)
                            },
                            TokenKind::OpenCurly => {
                                Some(self.parse_struct_body(p, b, None)?)
                            }
                            _ => None,
                        };
                        variants.push(self.variant_decl(b, name, expr, enuum, index, payload_ty, ident_range));
                        self.eat_separators(p);
                    } else {
                        let range = p.cur().range;
                        self.diag.report_error("unexpected token", range, "expected variant name");
                        p.next();
                    }
                }
            }
        };
        self.finish_enum(variants, source_info::concat(enum_range, close_curly_range), expr, enuum);

        // Add intrinsics for comparison of enums
        let boool = self.add_const_ty(b, Type::Bool);
        self.add_intrinsic(b, LegacyIntrinsic::Eq, smallvec![expr, expr], boool, true);
        self.add_intrinsic(b, LegacyIntrinsic::NotEq, smallvec![expr, expr], boool, true);
        Ok(expr)
    }

    // Parses an open curly brace, then a list of Items, then a closing curly brace.
    fn parse_scope(&self, p: &mut Parser, b: &mut ast::Builder, additional_imper_decls: &[ImperScopedDecl]) -> ParseResult<(ImperScopeId, SourceRange)> {
        let scope = self.begin_imper_scope(b);
        let scope_id = scope.id();
        for &decl in additional_imper_decls {
            self.imper_scoped_decl(b, decl);
        }
        let mut last_was_expr = false;
        let open_curly_range = self.eat_tok(p, TokenKind::OpenCurly)?;
        let statement_list = self.begin_list(p, TokenKind::could_begin_statement, [TokenKind::Semicolon], Some(TokenKind::CloseCurly));
        let close_curly_range = loop {
            match p.cur().kind {
                TokenKind::Eof => {
                    self.diag.report_error("unclosed brace", open_curly_range, "opening brace was here");
                    return Err(ParseError::Eof)
                },
                TokenKind::CloseCurly => {
                    let close_curly_range = p.cur().range;
                    p.next();
                    break close_curly_range;
                },
                _ => {
                    self.start_next_list_item(p, statement_list.id());
                    let item = self.parse_item(p, b)?;

                    // If the item was a standalone expression, make it a statement
                    if let Item::Expr(expr) = item {
                        let separators = self.eat_separators(p);
                        let has_semicolon = matches!(separators, SeparatorResult::Explicit(TokenKind::Semicolon));
                        last_was_expr = !has_semicolon;
                        self.stmt(b, expr, has_semicolon);
                    } else {
                        last_was_expr = false;
                        self.eat_separators(p);
                    }
                }
            }
        };
        self.end_imper_scope(b, scope, last_was_expr);
        Ok((scope_id, source_info::concat(open_curly_range, close_curly_range)))
    }

    fn check_for_fn_equal(&self, p: &mut Parser, b: &mut ast::Builder) -> ParseResult<bool> {
        if matches!(p.cur().kind, TokenKind::Assign) {
            self.diag.push(
                Error::new("assigned functions are not yet supported")
                    .adding_primary_range(p.cur().range, "")
            );
            p.next();
            self.parse_expr(p, b).unwrap();
            Ok(true)
        } else {
            Ok(false)
        }
    }

    fn parse_fn(&self, p: &mut Parser, b: &mut ast::Builder) -> ParseResult<DeclId> {
        // Parse fn {name}
        let mut proto_range = self.eat_tok(p, TokenKind::Fn)?;
        let TokenKind::Ident(name) = *p.cur().kind else {
            self.diag.push(
                Error::new("expected function name after 'fn'")
                    .adding_primary_range(proto_range, "'fn' here")
                    .adding_secondary_range(p.cur().range, "note: found this instead")
            );
            return Err(ParseError::unexpected_token(p.cur().kind.clone()));
        };
        let name_range = p.cur().range;
        proto_range = source_info::concat(proto_range, name_range);

        // Parse optional <|T, U, V, ...|>
        let mut generic_param_list = GenericParamList::default();
        if let TokenKind::OpenGenerics = p.next().kind {
            let open_square_bracket_range = p.cur().range;
            p.next();
            let generic_param_syntax_list = self.begin_list(p, TokenKind::could_begin_generic_parameter, [TokenKind::Comma], Some(TokenKind::CloseGenerics));
            if matches!(p.cur().kind, TokenKind::Ident(_)) {
                generic_param_list.ids.start = self.mutable_state.try_read().unwrap().ast.generic_params.peek_next_idx();
                generic_param_list.ids.end = generic_param_list.ids.start;
                while let TokenKind::Ident(name) = *p.cur().kind {
                    self.start_next_list_item(p, generic_param_syntax_list.id());
                    // Claim a GenericParamId for yourself, then set the `end` value to be one past the end
                    let generic_param = self.mutable_state.try_write().unwrap().ast.generic_params.next_idx();
                    // Make sure nobody interrupts this loop and creates an unrelated generic param
                    debug_assert_eq!(generic_param_list.ids.end, generic_param);
                    generic_param_list.ids.end = generic_param + 1;

                    let param_range = p.cur().range;
                    generic_param_list.names.push(name);
                    p.next();
                    generic_param_list.ranges.push(param_range);
                    self.eat_separators(p);
                }
            } else {
                self.diag.report_error("expected at least one parameter in generic parameter list", open_square_bracket_range, "list starts here");
            }
            let bracket_range = self.eat_tok(p, TokenKind::CloseGenerics)?;
            proto_range = source_info::concat(proto_range, bracket_range);
        }

        let generic_params = self.create_decls_for_generic_param_list(b, &generic_param_list);
        let generic_ctx = b.begin_decl_generic_ctx(self, generic_param_list.clone());
        let ns = self.begin_generic_context(b, generic_params.clone());

        // Parse ([self [*[mut]],] param_name: param_ty, param2_name: param2_ty, ...)
        let mut param_names = SmallVec::new();
        let mut param_name_occurrences = HashMap::<Sym, Vec<SourceRange>>::new();
        let mut param_tys = SmallVec::new();
        let mut param_ranges = SmallVec::new();
        let mut self_parameter = None;
        if let TokenKind::LeftParen = p.cur().kind {
            p.next();
            let parameter_list = self.begin_list(p, TokenKind::could_begin_parameter, [TokenKind::Comma], Some(TokenKind::RightParen));
            while let TokenKind::Ident(name) = *p.cur().kind {
                self.start_next_list_item(p, parameter_list.id());
                let param_range = p.cur().range;
                param_names.push(name);
                if name != self.ast.known_idents.underscore {
                    let name_occurrences = param_name_occurrences.entry(name).or_default();
                    name_occurrences.push(param_range);
                }

                p.next();

                let ty = 'blk: {
                    // Handle `self` parameters.
                    if name == self.ast.known_idents.salf {
                        if *p.cur().kind == TokenKind::Colon {
                            self.diag.report_error_no_range_msg("`self` is not allowed as the name of an ordinary parameter", param_range);
                            // continue with normal handling of the parameter
                        } else {
                            let self_param = self.parse_self_parameter(p, b, param_range);
                            if param_names.len() > 1 {
                                // `parse_self_parameter` will return ERROR_TYPE as the self type in the case where this self parameter is inside a free function's parameter list.
                                // In that case, we shouldn't diagnose the fact that it doesn't come first in the parameter list, because it shouldn't be there at all.
                                // Hence the check for `ty != ERROR_TYPE` below.
                                if self_param.self_ty != ERROR_TYPE {
                                    self.diag.report_error_no_range_msg("`self` must come first in parameter list", param_range);
                                }
                            } else {
                                self_parameter = Some(self_param);
                            }
                            let ty = match self_param.kind {
                                SelfParameterKind::Owned => self_param.self_ty,
                                SelfParameterKind::Ptr => self.un_op(b, UnOp::Pointer, self_param.self_ty, param_range),
                                SelfParameterKind::MutPtr => self.un_op(b, UnOp::PointerMut, self_param.self_ty, param_range),
                            };
                            break 'blk ty;
                        }
                    }

                    self.eat_tok(p, TokenKind::Colon)?;
                    let (ty, _ty_range) = self.parse_type(p, b);
                    break 'blk ty;
                };

                param_ranges.push(param_range);
                param_tys.push(ty);
                self.eat_separators(p);
            }
            let mut param_name_occurrences: Vec<_> = param_name_occurrences.into_iter()
                .filter(|(_, occurrences)| occurrences.len() > 1)
                .collect();
            param_name_occurrences.sort_by_key(|(_, occurrences)| occurrences[0].start);
            for (name, occurrences) in param_name_occurrences {
                fn appearance_message(index: usize) -> String {
                    let occurrence_num = index + 1;
                    let ones_digit = occurrence_num % 10;
                    let tens_digit = (occurrence_num % 100) / 10;
                    let suffix = match (tens_digit, ones_digit) {
                        (1, _) => "th",
                        (_, 1) => "st",
                        (_, 2) => "nd",
                        (_, 3) => "rd",
                        (_, _) => "th",
                    };
                    format!("{}{} appearance here", occurrence_num, suffix)
                }
                let mut error = self.diag.report_error(format!("parameter name `{}` appears more than once", self.interner.read().unwrap().resolve(name).unwrap()), occurrences[0], appearance_message(0));
                for (index, &occurrence) in occurrences.iter().enumerate().skip(1) {
                    error.add_secondary_range_with_msg(occurrence, appearance_message(index));
                }
            }
            let paren_range = self.eat_tok(p, TokenKind::RightParen)?;
            proto_range = source_info::concat(proto_range, paren_range);
        } else {
            self.diag.push(
                Error::new("function declaration must have parentheses")
                    .adding_primary_range(name_range, "")
                    .adding_secondary_range(
                        SourceRange::from_single_char(name_range.end),
                        "add '()' here"
                    )
            );
        }

        let param_list = ParamList { param_tys, has_c_variadic_param: false };

        // Parse ": ty" or "{"
        let ty = match p.cur().kind {
            TokenKind::Colon => {
                p.next();
                let (ty, range) = self.parse_type(p, b);
                proto_range = source_info::concat(proto_range, range);
                ty
            },
            TokenKind::OpenCurly => ast::VOID_TYPE,
            _ => {
                self.check_for_fn_equal(p, b)?;
                assert_eq!(generic_param_list.names.len(), 0, "generic parameters on a function prototype are not allowed");
                drop(ns);
                return Ok(self.fn_prototype(b, name, name_range, param_list, param_ranges, ast::VOID_TYPE, proto_range));
            },
        };

        // TODO: end this later, after the ImperScope, so that generic parameters can be referred to from
        // inside the function as well.
        drop(ns);

        let decl_id = match p.cur().kind {
            TokenKind::OpenCurly => {
                let decl_id = self.begin_fn_decl(b, name, param_names, param_list.param_tys, param_ranges, self_parameter, generic_param_list.ids.clone(), generic_params, ty, proto_range);
                self.parse_scope(p, b, &[])?;
                self.end_fn_decl(b);
                decl_id
            },
            _ => {
                self.check_for_fn_equal(p, b)?;
                assert_eq!(generic_param_list.names.len(), 0, "generic parameters on a function prototype are not allowed");
                self.fn_prototype(b, name, name_range, param_list, param_ranges, ty, proto_range)
            }
        };
        drop(generic_ctx); // explicitly pop generic ctx id from the stack

        Ok(decl_id)
    }

    fn parse_self_parameter(&self, p: &mut Parser, b: &ast::Builder, range: SourceRange) -> SelfParameter {
        let kind = if self.try_eat_tok(p, TokenKind::Asterisk).is_some() {
            if self.try_eat_tok(p, TokenKind::Mut).is_some() {
                SelfParameterKind::MutPtr
            } else {
                SelfParameterKind::Ptr
            }
        } else {
            SelfParameterKind::Owned
        };

        let self_ty = if let Some(extendee) = b.is_in_extend_block_scope() {
            extendee
        } else {
            self.diag.report_error_no_range_msg("free functions cannot have self parameters", range);
            ERROR_TYPE
        };

        SelfParameter { kind, self_ty }
    }

    fn parse_extend_block(&self, p: &mut Parser, b: &mut ast::Builder) -> ParseResult<ExprId> {
        let extend_range = self.eat_tok(p, TokenKind::Extend)?;

        let (extendee, _extendee_range) = self.parse_type(p,b );

        let (entry, expr) = self.begin_extend_block(b, extendee, extend_range);

        self.eat_tok(p, TokenKind::OpenCurly)?;
        let decl_list = self.begin_list(p, TokenKind::could_begin_statement, [TokenKind::Semicolon], Some(TokenKind::CloseCurly));

        let mut methods = Vec::new();
        let _close_curly_range = loop {
            match p.cur().kind {
                TokenKind::Eof => {
                    self.diag.report_error("unexpected end of file while parsing `extend` body", extend_range, "`extend` started here");
                    return Err(ParseError::Eof);
                },
                TokenKind::CloseCurly => {
                    let close_curly_range = p.cur().range;
                    p.next();
                    break close_curly_range;
                },
                _ => {
                    self.start_next_list_item(p, decl_list.id());
                    match self.parse_item(p, b) {
                        Ok(Item::Decl(decl)) => {
                            let range = self.get_range(decl);
                            let ast::Decl::Function { .. } = &df!(decl.ast) else {
                                self.diag.report_error("unexpected type of declaration", range, "expected a method declaration");
                                self.eat_separators(p);
                                continue;
                            };

                            methods.push(decl);
                        },
                        Ok(Item::Expr(expr)) => {
                            let range = self.get_range(expr);
                            self.diag.report_error("unexpected expression", range, "expected a method declaration");
                        },
                        Ok(Item::Attr(_id)) => {
                            unimplemented!("bare attributes in an extend block")
                        },
                        Err(_) => {},
                    }
                }
            }
        };

        drop(entry);

        Ok(expr)
    }

    fn try_parse_type(&self, p: &mut Parser, b: &mut ast::Builder) -> Option<(ExprId, SourceRange)> {
        // This is a term and not an expression because assignments are valid expressions.
        //     For example: `foo: SomeType = ...` <- the parser would think you were assigning `...` to `SomeType` and
        //     taking the `void` result of that assignment as the type of variable declaration `foo`
        // TODO: add statements as a slight superset of expressions which includes assignments.
        self.try_parse_restricted_term(p, b)
            .ok()
            .map(|ty| (ty, self.get_range(ty)))
    }

    fn parse_type(&self, p: &mut Parser, b: &mut ast::Builder) -> (ExprId, SourceRange) {
        // TODO: report errors
        self.try_parse_type(p, b).unwrap()
    }
}

impl Parser {
    fn find_first_nonwhitespace(&self, token_range: impl Iterator<Item=usize>) -> Option<Token<'_>> {
        for i in token_range {
            let cur = self.toks.at(i);
            if !cur.kind.is_whitespace() {
                return Some(cur)
            }
        }
        None
    }

    fn peek_prev(&self) -> Token<'_> {
        self.find_first_nonwhitespace((0..self.cur).rev()).unwrap()
    }

    fn peek_next(&self) -> Token<'_> {
        self.find_first_nonwhitespace((self.cur+1)..self.toks.len()).unwrap()
    }

    fn peek_prev_including_whitespace(&self) -> Token<'_> {
        self.toks.at(self.cur - 1)
    }

    fn peek_next_including_whitespace(&self) -> Token<'_> {
        self.toks.at(self.cur+1)
    }

    fn cur(&self) -> Token<'_> {
        self.toks.at(self.cur)
    }

    /// Skips whitespace and comments
    fn skip_whitespace(&mut self) {
        while self.cur().kind.is_whitespace() {
            self.next_including_whitespace();
        }
    }

    fn next_including_whitespace(&mut self) -> Token<'_> {
        self.cur += 1;
        self.cur()
    }

    fn next(&mut self) -> Token<'_> {
        self.next_including_whitespace();
        self.skip_whitespace();
        self.cur()
    }
}