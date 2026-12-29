use crate::ast::{
    ChooseArm, Contract, Expression, Identifier, ModulePath, OldValue, OptionArm, Program,
    Statement, StringInterpPart, TypeAnnotation, TypedParam,
};
use crate::lexer::Lexer;
use crate::token::{Span, Token, TokenType};
use std::collections::HashMap;
use std::collections::VecDeque;

#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord)]
enum Precedence {
    Lowest,
    Conditional,
    Recovery,
    LogicalOr,
    LogicalAnd,
    BitOr,
    BitXor,
    BitAnd,
    Equals,
    LessGreater,
    Shift,
    Sum,
    Product,
    Prefix,
    Postfix,
    Call,
    Index,
}

fn precedence_of(tt: &TokenType) -> Precedence {
    use Precedence::*;
    use TokenType::*;

    match tt {
        Unless => Conditional,
        Guard => Recovery,
        Or => LogicalOr,
        And => LogicalAnd,
        Pipe => BitOr,
        Caret => BitXor,
        Ampersand => BitAnd,
        Eq | NotEq => Equals,
        Lt | Lte | Gt | Gte => LessGreater,
        LShift | RShift => Shift,
        Plus | Minus => Sum,
        Asterisk | FSlash | Mod => Product,
        Increment | Decrement => Postfix,
        LParen => Call,
        LBracket => Index,
        FullStop => Index,
        _ => Lowest,
    }
}

type PrefixParseFn = fn(&mut Parser) -> Option<Expression>;
type InfixParseFn = fn(&mut Parser, Expression) -> Option<Expression>;

use crate::diagnostics::registry as codes;
use crate::diagnostics::{Applicability, Code, Edit, SourceFile, render};
pub use crate::diagnostics::{Diagnostic, Severity};

/// Builds a parser diagnostic. Every call site names a code.
fn diag(code: Code, span: Span, message: impl Into<String>) -> Diagnostic {
    Diagnostic::error(code, span, message)
}

fn diag_hint(
    code: Code,
    span: Span,
    message: impl Into<String>,
    hint: impl Into<String>,
) -> Diagnostic {
    Diagnostic::error(code, span, message).help(hint)
}

pub struct Parser {
    lexer: Lexer,
    curr_token: Token,
    peek_token: Token,
    errors: Vec<Diagnostic>,
    source: String,
    file_name: Option<String>,
    prefix_fns: HashMap<TokenType, PrefixParseFn>,
    infix_fns: HashMap<TokenType, InfixParseFn>,
    lookahead_buffer: VecDeque<Token>,
    /// Open `parse_statement`/`parse_block`/`parse_expression` frames, bounded by `MAX_NESTING`.
    depth: usize,
    /// Set once the nesting limit is hit; the rest of the file is not parsed.
    too_deep: bool,
    /// Set when `Error<tag>>` consumed the `>` closing the whole annotation.
    type_outer_closed: bool,
    /// Set when the annotation ended in `>>`, which also consumed the `>` of
    /// an enclosing `<type<...>>`.
    type_close_extra: bool,
    /// Set while parsing the expression in front of a block (`each x in items`,
    /// `repeat when ok`), where `items {}` is the name and an empty body.
    in_block_header: bool,
    old_scope: OldScope,
    /// The `id` the next `old(...)` gets.
    next_old_id: usize,
}

/// What `old(...)` means at the current position.
enum OldScope {
    /// An ordinary call.
    Outside,
    /// An entry value of the `ensures` condition being parsed.
    Condition(Vec<OldValue>),
    /// An error: the position is already inside an `old(...)`.
    Value,
}

/// How deeply statements, blocks and expressions may nest.
const MAX_NESTING: usize = 512;

impl Parser {
    /// Parser that knows the file it is reading, so diagnostics can name it.
    pub fn with_file(lexer: Lexer, source: &str, file_name: impl Into<String>) -> Self {
        let mut p = Self::new(lexer, source);
        p.file_name = Some(file_name.into());
        p
    }

    /// The source these diagnostics refer to, for the renderer.
    pub fn source_file(&self) -> SourceFile {
        match &self.file_name {
            Some(name) => SourceFile::named(name.clone(), self.source.clone()),
            None => SourceFile::new(self.source.clone()),
        }
    }

    pub fn new(lexer: Lexer, source: &str) -> Self {
        let dummy = Token {
            token_type: TokenType::Illegal,
            literal: "".into(),
            span: Span::default(),
        };

        let mut p = Parser {
            lexer,
            curr_token: dummy.clone(),
            peek_token: dummy,
            errors: Vec::new(),
            source: source.to_string(),
            file_name: None,
            prefix_fns: HashMap::new(),
            infix_fns: HashMap::new(),
            lookahead_buffer: VecDeque::new(),
            depth: 0,
            too_deep: false,
            type_outer_closed: false,
            type_close_extra: false,
            in_block_header: false,
            old_scope: OldScope::Outside,
            next_old_id: 0,
        };

        p.register_prefix(TokenType::Ident, Parser::parse_identifier);
        p.register_prefix(TokenType::Integer, Parser::parse_integer);
        p.register_prefix(TokenType::Float, Parser::parse_float);
        p.register_prefix(TokenType::String, Parser::parse_string);
        p.register_prefix(TokenType::MultilineString, Parser::parse_string);
        p.register_prefix(TokenType::Char, Parser::parse_char);
        p.register_prefix(TokenType::LParen, Parser::parse_grouped_expression);
        p.register_prefix(TokenType::True, Parser::parse_boolean);
        p.register_prefix(TokenType::False, Parser::parse_boolean);
        p.register_prefix(TokenType::None, Parser::parse_none);
        p.register_prefix(TokenType::LBracket, Parser::parse_array);
        p.register_prefix(TokenType::Lt, Parser::parse_angle_effect_expression);
        p.register_prefix(TokenType::Minus, Parser::parse_prefix_expression);
        p.register_prefix(TokenType::Shebang, Parser::parse_prefix_expression);
        p.register_prefix(TokenType::Not, Parser::parse_prefix_expression);
        p.register_prefix(TokenType::Tilde, Parser::parse_prefix_expression);
        p.register_prefix(TokenType::Fail, Parser::parse_fail_expression);
        p.register_prefix(TokenType::Function, Parser::parse_function_expression);
        p.register_prefix(TokenType::Diverge, Parser::parse_diverge_expression);
        p.register_prefix(TokenType::Converge, Parser::parse_converge_expression);
        p.register_prefix(TokenType::LBrace, Parser::parse_map_literal);
        p.register_prefix(TokenType::OptionKw, Parser::parse_option_expression);
        p.register_prefix(TokenType::SelfKw, Parser::parse_self_expression);
        p.register_prefix(TokenType::InterpStart, Parser::parse_string_interp);
        p.register_prefix(TokenType::MultilineInterpStart, Parser::parse_string_interp);

        for tt in [TokenType::Plus, TokenType::Minus] {
            p.register_infix(tt, Parser::parse_infix_expression);
        }

        p.register_infix(TokenType::And, Parser::parse_infix_expression);
        p.register_infix(TokenType::Or, Parser::parse_infix_expression);
        p.register_infix(TokenType::Unless, Parser::parse_unless_expression);
        p.register_infix(TokenType::Guard, Parser::parse_guard_expression);

        p.register_infix(TokenType::Eq, Parser::parse_infix_expression);
        p.register_infix(TokenType::NotEq, Parser::parse_infix_expression);
        p.register_infix(TokenType::Lt, Parser::parse_lt_expression);
        p.register_infix(TokenType::Lte, Parser::parse_infix_expression);
        p.register_infix(TokenType::Gt, Parser::parse_infix_expression);
        p.register_infix(TokenType::Gte, Parser::parse_infix_expression);

        p.register_infix(TokenType::Asterisk, Parser::parse_infix_expression);
        p.register_infix(TokenType::FSlash, Parser::parse_infix_expression);
        p.register_infix(TokenType::Mod, Parser::parse_infix_expression);

        p.register_infix(TokenType::Pipe, Parser::parse_infix_expression);
        p.register_infix(TokenType::Caret, Parser::parse_infix_expression);
        p.register_infix(TokenType::Ampersand, Parser::parse_infix_expression);
        p.register_infix(TokenType::LShift, Parser::parse_infix_expression);
        p.register_infix(TokenType::RShift, Parser::parse_infix_expression);

        p.register_infix(TokenType::Increment, Parser::parse_postfix_expression);
        p.register_infix(TokenType::Decrement, Parser::parse_postfix_expression);

        p.register_infix(TokenType::LParen, Parser::parse_call_expression);

        p.register_infix(TokenType::LBracket, Parser::parse_index_expression);

        p.register_infix(TokenType::FullStop, Parser::parse_dot_expression);

        p.next_token();
        p.next_token();
        p
    }

    pub fn errors(&self) -> &[Diagnostic] {
        &self.errors
    }

    /// Comments stripped during lexing. Valid after `parse_program`.
    pub fn comments(&self) -> &[crate::lexer::Comment] {
        self.lexer.comments()
    }

    /// Renders every diagnostic, most important first. Same-line repeats are deduplicated.
    pub fn format_errors(&self) -> String {
        let src = self.source_file();
        let mut sink = crate::diagnostics::DiagnosticSink::new();
        sink.extend(self.errors.iter().cloned());
        sink.deduplicate();
        sink.diagnostics()
            .iter()
            .map(|d| render::render_human(d, &src))
            .collect::<Vec<_>>()
            .join("\n")
    }

    #[allow(dead_code)]
    fn format_diagnostic(&self, diag: &Diagnostic) -> String {
        render::render_human(diag, &self.source_file())
    }

    fn negate_expression(expr: Expression) -> Expression {
        Expression::Prefix {
            token: Token {
                token_type: TokenType::Not,
                literal: "not".to_string(),
                span: Span::default(),
            },
            operator: "not".to_string(),
            right: Box::new(expr),
        }
    }

    /// `repeat unless c` runs while `not c`.
    fn negate_loop_condition(expr: Expression) -> Expression {
        Self::negate_expression(expr)
    }

    fn is_type_name_token(tt: &TokenType) -> bool {
        matches!(tt, TokenType::Ident | TokenType::None)
    }

    fn parse_type_name_from_current(&mut self) -> Option<TypeAnnotation> {
        if self.curr_token.token_type == TokenType::Ident && self.curr_token.literal == "Error" {
            if self.peek_token.token_type == TokenType::Lt {
                self.next_token();
                if self.peek_token.token_type != TokenType::Ident {
                    self.errors.push(diag_hint(
                        codes::EXPECTED_IDENTIFIER,
                        self.peek_token.span,
                        format!("expected error tag name, got {:?}", self.peek_token.literal),
                        "provide a tag name like Error<MyTag>",
                    ));
                    return None;
                }
                self.next_token();
                let tag = self.curr_token.literal.clone();
                if self.peek_token.token_type == TokenType::RShift {
                    self.next_token();
                    self.type_outer_closed = true;
                    return Some(TypeAnnotation::ErrorType(Some(tag)));
                }
                self.expect_peek(TokenType::Gt)?;
                return Some(TypeAnnotation::ErrorType(Some(tag)));
            }
            return Some(TypeAnnotation::ErrorType(None));
        }

        if self.curr_token.token_type == TokenType::Ident && self.curr_token.literal == "Value" {
            return Some(TypeAnnotation::ValueType);
        }

        if self.curr_token.token_type == TokenType::Ident
            && self.peek_token.token_type == TokenType::FullStop
        {
            let module = self.curr_token.literal.clone();
            self.next_token();
            if self.peek_token.token_type != TokenType::Ident {
                self.errors.push(diag_hint(
                    codes::EXPECTED_TYPE_NAME,
                    self.peek_token.span,
                    format!(
                        "expected a type name after `{module}.`, got {:?}",
                        self.peek_token.literal
                    ),
                    "name a struct or enum the module defines, e.g. `<shapes.Point>`",
                ));
                return None;
            }
            self.next_token();
            let name = self.curr_token.literal.clone();
            if TypeAnnotation::from_str(&name).is_some() {
                self.errors.push(diag_hint(
                    codes::EXPECTED_TYPE_NAME,
                    self.curr_token.span,
                    format!("`{name}` is a built-in type, not part of module `{module}`"),
                    format!("write `<{name}>`"),
                ));
                return None;
            }
            return Some(TypeAnnotation::Qualified { module, name });
        }

        Some(TypeAnnotation::from_str_or_struct(&self.curr_token.literal))
    }

    fn parse_type_union_member(&mut self) -> Option<TypeAnnotation> {
        if !Self::is_type_name_token(&self.curr_token.token_type) {
            self.errors.push(diag_hint(
                codes::EXPECTED_TYPE_NAME,
                self.curr_token.span,
                format!("expected type name, got {:?}", self.curr_token.literal),
                "valid types: int, str, float, char, bool, array, byte, uint, tuple, map, set",
            ));
            return None;
        }
        self.parse_type_name_from_current()
    }

    /// Parses a type annotation after `<` has already been consumed.
    /// Supports both `<A || B>` and legacy `<A> || <B>` unions.
    fn parse_type_annotation(&mut self) -> Option<TypeAnnotation> {
        if !Self::is_type_name_token(&self.peek_token.token_type) {
            self.errors.push(diag_hint(
                codes::EXPECTED_TYPE_NAME,
                self.peek_token.span,
                format!(
                    "expected type name after `<`, got {:?}",
                    self.peek_token.literal
                ),
                "valid types: int, str, float, char, bool, array, byte, uint, tuple, map, set",
            ));
            return None;
        }
        self.next_token();
        self.type_outer_closed = false;
        self.type_close_extra = false;
        let mut types = vec![self.parse_type_union_member()?];

        loop {
            if std::mem::take(&mut self.type_outer_closed)
                && self.peek_token.token_type != TokenType::DoublePipe
            {
                break;
            }
            let peek_type = self.peek_token.token_type.clone();
            let next_type = self.peek_nth(1).token_type.clone();
            match peek_type {
                TokenType::Gt if next_type == TokenType::DoublePipe => {
                    self.next_token();
                }
                TokenType::DoublePipe => {
                    self.next_token();
                    if self.peek_token.token_type == TokenType::Lt {
                        self.next_token();
                    }
                    if !Self::is_type_name_token(&self.peek_token.token_type) {
                        self.errors.push(diag_hint(
                            codes::EXPECTED_TYPE_NAME,
                            self.peek_token.span,
                            format!(
                                "expected type name in union, got {:?}",
                                self.peek_token.literal
                            ),
                            "use `<TypeA || TypeB>` for union types",
                        ));
                        return None;
                    }
                    self.next_token();
                    types.push(self.parse_type_union_member()?);
                }
                TokenType::Gt | TokenType::RShift => {
                    self.next_token();
                    self.type_close_extra = peek_type == TokenType::RShift;
                    break;
                }
                _ => {
                    self.errors.push(diag_hint(
                        codes::EXPECTED_TYPE_NAME,
                        self.peek_token.span,
                        format!(
                            "expected `>` or `||` in type annotation, got {:?}",
                            self.peek_token.literal
                        ),
                        "close the type annotation with `>` or add `||` for a union type",
                    ));
                    return None;
                }
            }
        }

        if types.len() == 1 {
            Some(types.remove(0))
        } else {
            Some(TypeAnnotation::Union(types))
        }
    }

    pub fn parse_program(&mut self) -> Program {
        let mut program = Program {
            statements: Vec::new(),
            hidden: Vec::new(),
        };
        let mut dropped: Vec<Span> = Vec::new();
        while self.curr_token.token_type != TokenType::Eof && !self.too_deep {
            if self.curr_token.token_type == TokenType::Newline {
                self.next_token();
                continue;
            }

            let stmt_span = self.curr_token.span;
            let errors_before = self.errors.len();

            let hidden_decl = if self.curr_token.token_type == TokenType::Hide {
                if self.peek_token.token_type != TokenType::Function {
                    self.errors.push(diag_hint(
                        codes::UNEXPECTED_TOKEN,
                        self.peek_token.span,
                        "`hide` must be followed by a top-level `fun`".to_string(),
                        "only functions can be hidden at module level; struct fields take `hide` inside the struct body",
                    ));
                    self.synchronize();
                    continue;
                }
                self.next_token();
                true
            } else {
                false
            };

            if let Some(stmt) = self.parse_statement() {
                self.expect_statement_end(false);
                if hidden_decl && let Statement::Let { name, .. } = &stmt {
                    program.hidden.push(name.value.clone());
                }
                program.statements.push(stmt);
            } else {
                if self.errors.len() == errors_before {
                    dropped.push(stmt_span.to(self.peek_token.span));
                }
                let before = self.curr_token.span;
                self.synchronize();
                if self.curr_token.span == before && self.curr_token.token_type != TokenType::Eof {
                    self.next_token();
                }
                continue;
            }
            self.next_token();
        }
        self.absorb_lexer_diagnostics();
        self.assert_nothing_dropped_silently(dropped);
        program
    }

    /// Guarantees a dropped statement is never silent.
    ///
    /// For each dropped statement, either the parser's error count rose while parsing it, or some diagnostic lands inside its extent; otherwise a generic diagnostic is reported. Only the first such statement is reported.
    fn assert_nothing_dropped_silently(&mut self, dropped: Vec<Span>) {
        let Some(span) = dropped.into_iter().find(|extent| {
            let (lo, hi) = (
                (extent.start.line, extent.start.column),
                (extent.end.line, extent.end.column),
            );
            !self.errors.iter().any(|d| {
                let at = (d.span().line(), d.span().column());
                at >= lo && at <= hi
            })
        }) else {
            return;
        };
        self.errors.push(
            diag(
                codes::PARSER_GAVE_UP,
                span,
                "the parser stopped here without reporting why",
            )
            .label("could not parse this statement")
            .note("this is a bug in Oxigen — the statement would otherwise be dropped silently")
            .help("please report this with the source that triggered it"),
        );
    }

    /// Folds the lexer's diagnostics in, ordered with the parser's by position.
    fn absorb_lexer_diagnostics(&mut self) {
        let lexical: Vec<Diagnostic> = self.lexer.diagnostics().to_vec();
        if lexical.is_empty() {
            return;
        }
        self.errors.extend(lexical);
        self.errors
            .sort_by_key(|d| (d.span().line(), d.span().column()));
    }

    pub fn parse_statement(&mut self) -> Option<Statement> {
        if !self.enter_nesting() {
            return None;
        }
        let stmt = self
            .parse_statement_inner()
            .and_then(|stmt| self.try_postfix_guard(stmt));
        self.depth -= 1;
        stmt
    }

    /// Counts one more level of nesting; false (with one diagnostic for the
    /// whole file) past `MAX_NESTING`. Every caller that gets true must
    /// decrement `depth` on the way out.
    fn enter_nesting(&mut self) -> bool {
        if self.too_deep {
            return false;
        }
        if self.depth >= MAX_NESTING {
            self.too_deep = true;
            self.errors.push(
                diag(
                    codes::UNEXPECTED_TOKEN,
                    self.curr_token.span,
                    format!("code is nested too deeply (more than {MAX_NESTING} levels)"),
                )
                .note("the rest of the file was not parsed")
                .help("split the expression or block into smaller pieces"),
            );
            return false;
        }
        self.depth += 1;
        true
    }

    /// A statement must end its line (or its one-line block).
    fn expect_statement_end(&mut self, in_block: bool) {
        let ok = match self.peek_token.token_type {
            TokenType::Newline | TokenType::Eof | TokenType::Illegal => true,
            TokenType::RBrace => in_block,
            _ => false,
        };
        if ok || self.too_deep || self.curr_token.token_type == TokenType::RBrace {
            return;
        }
        if self.curr_token.token_type == TokenType::Ident
            && let Some(instead) = foreign_keyword(&self.curr_token.literal)
        {
            let word = self.curr_token.literal.clone();
            let span = self.curr_token.span;
            let mut d = diag(
                codes::UNEXPECTED_TOKEN,
                span,
                format!("`{word}` is not an Oxigen keyword"),
            )
            .label("read as a variable name, so the next word starts a second statement")
            .help(instead);
            if word == "return" {
                d = d.suggest(
                    "write `give`",
                    vec![Edit {
                        span,
                        replacement: "give".to_string(),
                    }],
                    Applicability::MachineApplicable,
                );
            }
            self.errors.push(d);
            return;
        }
        self.errors.push(
            diag(
                codes::UNEXPECTED_TOKEN,
                self.peek_token.span,
                format!("expected a new line before {:?}", self.peek_token.literal),
            )
            .label("a second statement starts here")
            .help("put each statement on its own line"),
        );
    }

    /// The current token as a name being declared: a loop variable, a pattern or a pattern parameter.
    fn expect_name(&mut self, what: &str) -> Option<Identifier> {
        if self.curr_token.token_type != TokenType::Ident {
            self.errors.push(diag(
                codes::EXPECTED_IDENTIFIER,
                self.curr_token.span,
                format!("expected {what}, got {:?}", self.curr_token.literal),
            ));
            return None;
        }
        Some(Identifier {
            token: self.curr_token.clone(),
            value: self.curr_token.literal.clone(),
        })
    }

    fn parse_statement_inner(&mut self) -> Option<Statement> {
        if self.curr_token.token_type == TokenType::Ident {
            if self.peek_token.token_type == TokenType::Comma && self.is_unpack_statement() {
                return self.parse_unpack_statement();
            }
            if self.peek_token.token_type == TokenType::Comma && self.is_unpack_reassign_statement()
            {
                return self.parse_unpack_reassign_statement();
            }
            if self.peek_token.token_type == TokenType::Walrus {
                return self.parse_let_statement();
            }
            if self.peek_token.token_type == TokenType::Lt && self.is_typed_declaration() {
                return self.parse_typed_let_statement();
            }
            if self.peek_token.token_type == TokenType::Lt && self.is_typed_declare_shorthand() {
                return self.parse_typed_declare_shorthand();
            }
            if self.peek_token.token_type == TokenType::As && self.is_as_typed_declare() {
                return self.parse_typed_declare_statement();
            }
            if self.peek_token.token_type == TokenType::Assign {
                return self.parse_assign_statement();
            }
            if self.curr_token.literal == "lock"
                && self.peek_token.token_type == TokenType::Ident
                && matches!(
                    self.peek_nth(1).token_type,
                    TokenType::Assign | TokenType::Lt | TokenType::Walrus
                )
            {
                return self.parse_lock_statement();
            }
            if self.peek_token.token_type == TokenType::Ident
                && self.peek_token.literal == "includes"
                && self.peek_nth(1).token_type == TokenType::LBrace
            {
                return self.parse_includes_statement();
            }
        }
        if self.curr_token.token_type == TokenType::Ident
            && self.curr_token.literal == "main"
            && self.peek_token.token_type == TokenType::LBrace
        {
            return self.parse_main_block();
        }

        if self.curr_token.token_type == TokenType::Lt
            && self.peek_token.token_type == TokenType::Ident
            && self.peek_token.literal == "test"
        {
            return self.parse_test_statement();
        }

        match self.curr_token.token_type {
            TokenType::Struct => self.parse_struct_definition(),
            TokenType::Enum => self.parse_enum_definition(),
            TokenType::Each => self.parse_each_statement(),
            TokenType::Repeat => self.parse_repeat_statement(),
            TokenType::Pattern => self.parse_pattern_statement(),
            TokenType::Choose => self.parse_choose_statement(),
            TokenType::Unless => self.parse_unless_statement(),
            TokenType::OptionKw => self.parse_expression_statement(),
            TokenType::Skip => Some(Statement::Skip {
                token: self.curr_token.clone(),
            }),
            TokenType::Stop => Some(Statement::Stop {
                token: self.curr_token.clone(),
            }),
            TokenType::Function => {
                if self.peek_token.token_type == TokenType::Ident {
                    self.parse_named_function_statement()
                } else {
                    self.parse_expression_statement()
                }
            }
            TokenType::Give => self.parse_give_statement(),
            TokenType::Introduce => self.parse_introduce_statement(),
            _ => self.parse_expression_statement(),
        }
    }

    fn parse_let_statement(&mut self) -> Option<Statement> {
        let name_token = self.curr_token.clone();
        let name = Identifier {
            token: name_token.clone(),
            value: name_token.literal.clone(),
        };

        self.expect_peek(TokenType::Walrus)?;

        self.next_token();

        let value = self.parse_expression(Precedence::Lowest)?;

        Some(Statement::Let { name, value })
    }

    /// Lookahead to check if this is an unpack: ident, ident, ... :=
    fn is_unpack_statement(&mut self) -> bool {
        let mut idx = 0;
        loop {
            let tt = self.peek_nth(idx).token_type.clone();
            match tt {
                TokenType::Comma => {
                    let next = self.peek_nth(idx + 1).token_type.clone();
                    if next != TokenType::Ident {
                        return false;
                    }
                    idx += 2;
                }
                TokenType::Walrus => return true,
                _ => return false,
            }
        }
    }

    fn parse_unpack_statement(&mut self) -> Option<Statement> {
        let mut names = Vec::new();

        names.push(Identifier {
            token: self.curr_token.clone(),
            value: self.curr_token.literal.clone(),
        });

        while self.peek_token.token_type == TokenType::Comma {
            self.next_token();
            self.next_token();
            if self.curr_token.token_type != TokenType::Ident {
                self.errors.push(diag_hint(
                    codes::EXPECTED_IDENTIFIER,
                    self.curr_token.span,
                    format!(
                        "expected identifier in unpack, got {:?}",
                        self.curr_token.literal
                    ),
                    "unpack syntax: x, y := [1, 2]",
                ));
                return None;
            }
            names.push(Identifier {
                token: self.curr_token.clone(),
                value: self.curr_token.literal.clone(),
            });
        }

        self.expect_peek(TokenType::Walrus)?;

        self.next_token();
        let first_value = self.parse_expression(Precedence::Lowest)?;

        if self.peek_token.token_type == TokenType::Comma {
            let mut values = vec![first_value.clone()];
            while self.peek_token.token_type == TokenType::Comma {
                self.next_token();
                self.next_token();
                values.push(self.parse_expression(Precedence::Lowest)?);
            }
            Some(Statement::Unpack {
                names,
                value: first_value,
                values: Some(values),
                reassign: false,
            })
        } else {
            Some(Statement::Unpack {
                names,
                value: first_value,
                values: None,
                reassign: false,
            })
        }
    }

    /// Lookahead to check if this is an unpack reassignment: ident, ident, ... =
    fn is_unpack_reassign_statement(&mut self) -> bool {
        let mut idx = 0;
        loop {
            let tt = self.peek_nth(idx).token_type.clone();
            match tt {
                TokenType::Comma => {
                    let next = self.peek_nth(idx + 1).token_type.clone();
                    if next != TokenType::Ident {
                        return false;
                    }
                    idx += 2;
                }
                TokenType::Assign => return true,
                _ => return false,
            }
        }
    }

    fn parse_unpack_reassign_statement(&mut self) -> Option<Statement> {
        let mut names = Vec::new();

        names.push(Identifier {
            token: self.curr_token.clone(),
            value: self.curr_token.literal.clone(),
        });

        while self.peek_token.token_type == TokenType::Comma {
            self.next_token();
            self.next_token();
            if self.curr_token.token_type != TokenType::Ident {
                self.errors.push(diag_hint(
                    codes::EXPECTED_IDENTIFIER,
                    self.curr_token.span,
                    format!(
                        "expected identifier in unpack, got {:?}",
                        self.curr_token.literal
                    ),
                    "unpack reassign syntax: x, y = expr",
                ));
                return None;
            }
            names.push(Identifier {
                token: self.curr_token.clone(),
                value: self.curr_token.literal.clone(),
            });
        }

        self.expect_peek(TokenType::Assign)?;

        self.next_token();
        let first_value = self.parse_expression(Precedence::Lowest)?;

        if self.peek_token.token_type == TokenType::Comma {
            let mut values = vec![first_value.clone()];
            while self.peek_token.token_type == TokenType::Comma {
                self.next_token();
                self.next_token();
                values.push(self.parse_expression(Precedence::Lowest)?);
            }
            Some(Statement::Unpack {
                names,
                value: first_value,
                values: Some(values),
                reassign: true,
            })
        } else {
            Some(Statement::Unpack {
                names,
                value: first_value,
                values: None,
                reassign: true,
            })
        }
    }

    fn parse_typed_let_statement(&mut self) -> Option<Statement> {
        let name_token = self.curr_token.clone();
        let name = Identifier {
            token: name_token.clone(),
            value: name_token.literal.clone(),
        };

        self.expect_peek(TokenType::Lt)?;
        let type_ann = self.parse_type_annotation()?;

        let walrus = self.peek_token.token_type == TokenType::Walrus;
        if walrus {
            self.expect_peek(TokenType::Walrus)?;
        } else {
            self.expect_peek(TokenType::Assign)?;
        }

        self.next_token();
        let value = self.parse_expression(Precedence::Lowest)?;

        Some(Statement::TypedLet {
            name,
            type_ann,
            value,
            walrus,
        })
    }

    fn parse_lock_statement(&mut self) -> Option<Statement> {
        let token = self.curr_token.clone();
        self.next_token();
        let name = Identifier {
            token: self.curr_token.clone(),
            value: self.curr_token.literal.clone(),
        };

        let type_ann = if self.peek_token.token_type == TokenType::Lt {
            self.next_token();
            Some(self.parse_type_annotation()?)
        } else {
            None
        };

        if self.peek_token.token_type == TokenType::Walrus {
            self.errors.push(
                diag(
                    codes::UNEXPECTED_TOKEN,
                    self.peek_token.span,
                    format!(
                        "`lock` binds with `=`, not `:=`: `lock {} = ...`",
                        name.value
                    ),
                )
                .help("a locked variable can never change, so it has no mutable `:=` form"),
            );
            return None;
        }
        self.expect_peek(TokenType::Assign)?;
        self.next_token();
        let value = self.parse_expression(Precedence::Lowest)?;

        Some(Statement::Lock {
            token,
            name,
            type_ann,
            value,
        })
    }

    fn parse_typed_declare_statement(&mut self) -> Option<Statement> {
        let name_token = self.curr_token.clone();
        let name = Identifier {
            token: name_token.clone(),
            value: name_token.literal.clone(),
        };

        self.expect_peek(TokenType::As)?;

        self.expect_peek(TokenType::Lt)?;
        let type_ann = self.parse_type_annotation()?;

        Some(Statement::TypedDeclare { name, type_ann })
    }

    /// Parses `x <Type>` — shorthand for `x as <Type>`
    fn parse_typed_declare_shorthand(&mut self) -> Option<Statement> {
        let name_token = self.curr_token.clone();
        let name = Identifier {
            token: name_token.clone(),
            value: name_token.literal.clone(),
        };

        self.expect_peek(TokenType::Lt)?;
        let type_ann = self.parse_type_annotation()?;

        Some(Statement::TypedDeclare { name, type_ann })
    }

    fn parse_assign_statement(&mut self) -> Option<Statement> {
        let name_token = self.curr_token.clone();
        let name = Identifier {
            token: name_token.clone(),
            value: name_token.literal.clone(),
        };

        self.expect_peek(TokenType::Assign)?;

        self.next_token();
        let value = self.parse_expression(Precedence::Lowest)?;

        Some(Statement::Assign { name, value })
    }

    fn parse_expression_statement(&mut self) -> Option<Statement> {
        let expr = self.parse_expression(Precedence::Conditional)?;

        if let Expression::DotAccess { token, left, field } = &expr
            && self.peek_token.token_type == TokenType::Assign
        {
            let tok = token.clone();
            let obj = *left.clone();
            let fld = field.clone();
            self.next_token();
            self.next_token();
            let value = self.parse_expression(Precedence::Lowest)?;
            return Some(Statement::DotAssign {
                token: tok,
                object: obj,
                field: fld,
                value,
            });
        }

        if let Expression::Index { token, left, index } = &expr
            && (self.peek_token.token_type == TokenType::Assign
                || self.peek_token.token_type == TokenType::Walrus)
        {
            let tok = token.clone();
            let obj = *left.clone();
            let idx = *index.clone();
            self.next_token();
            self.next_token();
            let value = self.parse_expression(Precedence::Lowest)?;
            return Some(Statement::IndexAssign {
                token: tok,
                object: obj,
                index: idx,
                value,
            });
        }

        if let Some(operator) = compound_operator(&self.peek_token.token_type) {
            if !matches!(
                expr,
                Expression::Ident(_) | Expression::Index { .. } | Expression::DotAccess { .. }
            ) {
                self.errors.push(diag(
                    codes::EXPECTED_IDENTIFIER,
                    self.peek_token.span,
                    format!(
                        "`{}` needs a variable, index or field on its left",
                        self.peek_token.literal
                    ),
                ));
                return None;
            }
            self.next_token();
            let token = self.curr_token.clone();
            self.next_token();
            let value = self.parse_expression(Precedence::Lowest)?;
            return Some(Statement::CompoundAssign {
                token,
                target: expr,
                operator: operator.to_string(),
                value,
            });
        }

        Some(Statement::Expr(expr))
    }

    fn parse_expression(&mut self, precedence: Precedence) -> Option<Expression> {
        if !self.enter_nesting() {
            return None;
        }
        let expr = self.parse_expression_at_depth(precedence);
        self.depth -= 1;
        expr
    }

    fn parse_expression_at_depth(&mut self, precedence: Precedence) -> Option<Expression> {
        let prefix = self.prefix_fns.get(&self.curr_token.token_type).copied();

        let mut left = match prefix {
            Some(f) => f(self)?,
            None => {
                if self.curr_token.token_type == TokenType::Illegal
                    && self.curr_token.literal != "?"
                {
                    return None;
                }
                self.errors.push(diag(
                    codes::UNEXPECTED_TOKEN,
                    self.curr_token.span,
                    format!("unexpected token {:?}", self.curr_token.literal),
                ));
                return None;
            }
        };

        while self.peek_token.token_type != TokenType::Eof
            && self.peek_token.token_type != TokenType::Newline
        {
            if self.peek_token.token_type == TokenType::Unless && !self.peek_unless_has_then() {
                break;
            }
            if precedence >= self.peek_precedence() {
                break;
            }
            let infix = self.infix_fns.get(&self.peek_token.token_type).copied();
            let Some(infix_fn) = infix else { break };

            self.next_token();
            left = infix_fn(self, left)?;
        }

        Some(left)
    }

    fn parse_identifier(&mut self) -> Option<Expression> {
        let tok = self.curr_token.clone();
        if tok.literal == "old"
            && self.peek_token.token_type == TokenType::LParen
            && !matches!(self.old_scope, OldScope::Outside)
        {
            return self.parse_old(tok);
        }
        let ident = Identifier {
            token: tok.clone(),
            value: tok.literal,
        };

        if self.peek_token.token_type == TokenType::LBrace {
            let mut lookahead_idx = 1;
            loop {
                let t = self.peek_nth(lookahead_idx).token_type.clone();
                if t == TokenType::Newline {
                    lookahead_idx += 1;
                    continue;
                }
                if t == TokenType::RBrace {
                    if self.empty_braces_are_body(lookahead_idx) {
                        break;
                    }
                    self.next_token();
                    self.next_token();
                    return Some(Expression::StructLiteral {
                        token: self.curr_token.clone(),
                        struct_name: ident.value,
                        field_values: Vec::new(),
                    });
                }
                if t == TokenType::Ident {
                    let t2 = self.peek_nth(lookahead_idx + 1).token_type.clone();
                    if t2 == TokenType::Colon {
                        self.next_token();
                        return self.parse_struct_literal_from_ident(ident);
                    }
                }
                break;
            }
        }

        Some(Expression::Ident(ident))
    }

    fn parse_self_expression(&mut self) -> Option<Expression> {
        let tok = self.curr_token.clone();
        Some(Expression::Ident(Identifier {
            token: tok,
            value: "self".to_string(),
        }))
    }

    fn parse_integer(&mut self) -> Option<Expression> {
        let tok = self.curr_token.clone();
        let value = match tok.literal.parse::<i64>() {
            Ok(v) => v,
            Err(_) => {
                self.errors.push(
                    diag(
                        codes::INTEGER_OUT_OF_RANGE,
                        tok.span,
                        "integer literal out of range",
                    )
                    .label("does not fit in a 64-bit signed integer")
                    .note(
                        "integers range from -9223372036854775808 to \
                         9223372036854775807",
                    )
                    .help("use a float if you need a larger magnitude"),
                );
                return None;
            }
        };
        Some(Expression::Int { token: tok, value })
    }

    fn parse_float(&mut self) -> Option<Expression> {
        let tok = self.curr_token.clone();
        let value = tok.literal.parse::<f64>().ok().filter(|v| v.is_finite());
        let Some(value) = value else {
            self.errors.push(
                diag(
                    codes::MALFORMED_NUMBER,
                    tok.span,
                    "float literal out of range",
                )
                .label("too large for a 64-bit float"),
            );
            return None;
        };
        Some(Expression::Float { token: tok, value })
    }

    fn parse_string(&mut self) -> Option<Expression> {
        let tok = self.curr_token.clone();
        Some(Expression::Str {
            token: tok.clone(),
            value: tok.literal,
        })
    }

    fn parse_string_interp(&mut self) -> Option<Expression> {
        let token = self.curr_token.clone();
        let mut parts: Vec<StringInterpPart> = Vec::new();

        self.next_token();

        loop {
            match self.curr_token.token_type {
                TokenType::InterpEnd => break,
                TokenType::String => {
                    parts.push(StringInterpPart::Literal(self.curr_token.literal.clone()));
                    self.next_token();
                }
                TokenType::InterpExprStart => {
                    self.next_token();
                    if let Some(expr) = self.parse_expression(Precedence::Lowest) {
                        parts.push(StringInterpPart::Expr(expr));
                    }
                    if self.peek_token.token_type == TokenType::InterpExprEnd {
                        self.next_token();
                    }
                    self.next_token();
                }
                TokenType::Eof => {
                    self.errors.push(diag_hint(
                        codes::BAD_STRING_INTERPOLATION,
                        self.curr_token.span,
                        "unterminated string interpolation",
                        "make sure the string is properly closed with a matching quote",
                    ));
                    break;
                }
                _ => {
                    self.errors.push(diag(
                        codes::BAD_STRING_INTERPOLATION,
                        self.curr_token.span,
                        format!(
                            "unexpected token in string interpolation: {:?}",
                            self.curr_token.literal
                        ),
                    ));
                    self.next_token();
                }
            }
        }

        Some(Expression::StringInterp { token, parts })
    }

    fn parse_char(&mut self) -> Option<Expression> {
        let tok = self.curr_token.clone();
        let value = tok.literal.chars().next()?;
        Some(Expression::Char { token: tok, value })
    }

    fn parse_boolean(&mut self) -> Option<Expression> {
        let tok = self.curr_token.clone();
        let value = tok.token_type == TokenType::True;
        Some(Expression::Boolean { token: tok, value })
    }

    fn parse_none(&mut self) -> Option<Expression> {
        let tok = self.curr_token.clone();
        Some(Expression::NoneExpr { token: tok })
    }

    fn parse_array(&mut self) -> Option<Expression> {
        let tok = self.curr_token.clone();
        let elements = self.parse_expression_list(TokenType::RBracket)?;
        Some(Expression::Array {
            token: tok,
            elements,
        })
    }

    fn is_angle_effect_name_token(tok: &Token) -> bool {
        matches!(tok.token_type, TokenType::Guard | TokenType::Fail)
            || (tok.token_type == TokenType::Ident
                && matches!(tok.literal.as_str(), "log" | "type" | "Error" | "Value"))
    }

    fn parse_effect_header(&mut self) -> Option<(Token, String, Option<String>)> {
        self.next_token();
        if !Self::is_angle_effect_name_token(&self.curr_token) {
            self.errors.push(diag_hint(
                codes::EXPECTED_IDENTIFIER,
                self.curr_token.span,
                format!(
                    "expected effect name after `<`, got {:?}",
                    self.curr_token.literal
                ),
                "valid effects: guard, fail, log, type, Error, Value",
            ));
            return None;
        }

        let effect_token = self.curr_token.clone();
        let effect_name = self.curr_token.literal.clone();
        let mut filter = None;

        if self.peek_token.token_type == TokenType::Lt {
            self.next_token();
            self.next_token();
            if self.curr_token.token_type != TokenType::Ident
                && self.curr_token.token_type != TokenType::None
            {
                self.errors.push(diag(
                    codes::UNSUPPORTED_EFFECT_FILTER,
                    self.curr_token.span,
                    format!(
                        "expected effect filter name, got {:?}",
                        self.curr_token.literal
                    ),
                ));
                return None;
            }
            if self.curr_token.literal == "Error" && self.peek_token.token_type == TokenType::Lt {
                self.next_token();
                if self.peek_token.token_type != TokenType::Ident {
                    self.errors.push(diag_hint(
                        codes::EXPECTED_IDENTIFIER,
                        self.peek_token.span,
                        format!("expected error tag name, got {:?}", self.peek_token.literal),
                        "provide a tag name like Error<MyTag>",
                    ));
                    return None;
                }
                self.next_token();
                let tag = self.curr_token.literal.clone();
                filter = Some(tag);
                if self.peek_token.token_type == TokenType::RShift {
                    self.next_token();
                    if self.peek_token.token_type == TokenType::Gt {
                        self.next_token();
                    }
                    return Some((effect_token, effect_name, filter));
                }
                self.expect_peek(TokenType::Gt)?;
            } else {
                if self.curr_token.literal != "Error" {
                    self.errors.push(diag_hint(
                        codes::UNSUPPORTED_EFFECT_FILTER,
                        self.curr_token.span,
                        format!("unsupported effect filter '{}'", self.curr_token.literal),
                        "only `Error` is supported as a filter for guard/fail",
                    ));
                    return None;
                }
                filter = None;
            }
            if self.peek_token.token_type == TokenType::RShift {
                self.next_token();
                return Some((effect_token, effect_name, filter));
            }
            self.expect_peek(TokenType::Gt)?;
        }

        self.expect_peek(TokenType::Gt)?;
        Some((effect_token, effect_name, filter))
    }

    fn parse_single_parenthesized_expression(&mut self) -> Option<Expression> {
        self.expect_peek(TokenType::LParen)?;
        self.next_token();
        let expr = self.parse_expression(Precedence::Lowest)?;
        self.expect_peek(TokenType::RParen)?;
        Some(expr)
    }

    fn synthetic_error_binding() -> Identifier {
        Identifier {
            token: Token {
                token_type: TokenType::Ident,
                literal: "_err".to_string(),
                span: Span::default(),
            },
            value: "_err".to_string(),
        }
    }

    /// Parse `<log>`, `<log>("msg")`, `<log<tag>>`, `<log<tag>>("msg")`,
    /// `<log<tag<sub>>>`, `<log<tag<sub>>>("msg")`.
    /// Called when curr_token is `<` and peek_token is `log`.
    fn parse_log_expression(&mut self) -> Option<Expression> {
        let token = self.curr_token.clone();
        self.next_token();

        let mut tag: Option<String> = None;
        let mut sub_tag: Option<String> = None;

        if self.peek_token.token_type == TokenType::Lt {
            self.next_token();
            self.next_token();
            if self.curr_token.token_type != TokenType::Ident {
                self.errors.push(diag_hint(
                    codes::EXPECTED_IDENTIFIER,
                    self.curr_token.span,
                    format!(
                        "expected tag name after <log<, got {:?}",
                        self.curr_token.literal
                    ),
                    "use like: <log<debug>>(\"message\")",
                ));
                return None;
            }
            tag = Some(self.curr_token.literal.clone());

            if self.peek_token.token_type == TokenType::Lt {
                self.next_token();
                self.next_token();
                if self.curr_token.token_type != TokenType::Ident {
                    self.errors.push(diag_hint(
                        codes::EXPECTED_IDENTIFIER,
                        self.curr_token.span,
                        format!("expected sub-tag name, got {:?}", self.curr_token.literal),
                        "use like: <log<Error<network>>>(\"message\")",
                    ));
                    return None;
                }
                sub_tag = Some(self.curr_token.literal.clone());

                if self.peek_token.token_type == TokenType::RShift {
                    self.next_token();
                    if self.peek_token.token_type == TokenType::Gt {
                        self.next_token();
                    }
                } else {
                    self.expect_peek(TokenType::Gt)?;
                    if self.peek_token.token_type == TokenType::RShift {
                        self.next_token();
                    } else {
                        self.expect_peek(TokenType::Gt)?;
                        self.expect_peek(TokenType::Gt)?;
                    }
                }
            } else if self.peek_token.token_type == TokenType::RShift {
                self.next_token();
            } else {
                self.expect_peek(TokenType::Gt)?;
                self.expect_peek(TokenType::Gt)?;
            }
        } else {
            self.expect_peek(TokenType::Gt)?;
        }

        let message = if self.peek_token.token_type == TokenType::LParen {
            self.next_token();
            if self.peek_token.token_type == TokenType::RParen {
                self.next_token();
                None
            } else {
                self.next_token();
                let expr = self.parse_expression(Precedence::Lowest)?;
                self.expect_peek(TokenType::RParen)?;
                Some(Box::new(expr))
            }
        } else {
            None
        };

        Some(Expression::Log {
            token,
            tag,
            sub_tag,
            message,
        })
    }

    fn parse_angle_effect_with_target(&mut self, value: Option<Expression>) -> Option<Expression> {
        let (token, effect_name, filter) = self.parse_effect_header()?;

        match effect_name.as_str() {
            "guard" => {
                if self.peek_token.token_type == TokenType::LParen {
                    let fallback = self.parse_single_parenthesized_expression()?;
                    let Some(value) = value else {
                        self.errors.push(diag_hint(
                            codes::UNEXPECTED_TOKEN,
                            token.span,
                            "<guard>(...) requires a target expression",
                            "use like: value <guard>(fallback)",
                        ));
                        return None;
                    };
                    Some(Expression::Guard {
                        token,
                        value: Box::new(value),
                        binding: Self::synthetic_error_binding(),
                        error_tag: filter,
                        fallback: Box::new(fallback),
                    })
                } else {
                    self.next_token();
                    if self.curr_token.token_type != TokenType::Ident {
                        self.errors.push(diag_hint(
                            codes::EXPECTED_IDENTIFIER,
                            self.curr_token.span,
                            format!(
                                "expected identifier after <guard>, got {:?}",
                                self.curr_token.literal
                            ),
                            "use like: value <guard> err -> fallback",
                        ));
                        return None;
                    }
                    let binding = Identifier {
                        token: self.curr_token.clone(),
                        value: self.curr_token.literal.clone(),
                    };
                    self.expect_peek(TokenType::Arrow)?;
                    self.next_token();
                    let fallback = self.parse_expression(Precedence::Lowest)?;
                    let Some(value) = value else {
                        self.errors.push(diag_hint(
                            codes::UNEXPECTED_TOKEN,
                            token.span,
                            "<guard> err -> ... requires a target expression",
                            "use like: value <guard> err -> fallback",
                        ));
                        return None;
                    };
                    Some(Expression::Guard {
                        token,
                        value: Box::new(value),
                        binding,
                        error_tag: filter,
                        fallback: Box::new(fallback),
                    })
                }
            }
            "fail" => {
                let fail_arg = self.parse_single_parenthesized_expression()?;
                match value {
                    Some(value) => Some(Expression::Guard {
                        token: token.clone(),
                        value: Box::new(value),
                        binding: Self::synthetic_error_binding(),
                        error_tag: filter,
                        fallback: Box::new(Expression::Fail {
                            token,
                            value: Box::new(fail_arg),
                        }),
                    }),
                    None => Some(Expression::Fail {
                        token,
                        value: Box::new(fail_arg),
                    }),
                }
            }
            "log" => {
                self.errors.push(diag_hint(
                    codes::UNEXPECTED_TOKEN,
                    token.span,
                    "<log> is no longer a postfix effect",
                    "use <log>(\"message\") or <log<tag>>(\"message\") as a standalone expression",
                ));
                None
            }
            _ => {
                self.errors.push(diag_hint(
                    codes::UNKNOWN_ANGLE_EFFECT,
                    token.span,
                    format!("unknown angle effect '{}'", effect_name),
                    "valid effects: guard, fail, log, type, Error, Value",
                ));
                None
            }
        }
    }

    fn parse_angle_effect_expression(&mut self) -> Option<Expression> {
        if self.peek_token.token_type == TokenType::Ident && self.peek_token.literal == "log" {
            return self.parse_log_expression();
        }

        if self.peek_token.token_type == TokenType::Ident && self.peek_token.literal == "type" {
            self.next_token();
            let token = self.curr_token.clone();
            self.expect_peek(TokenType::Lt)?;
            let target = self.parse_type_annotation()?;
            if !std::mem::take(&mut self.type_close_extra) {
                self.expect_peek(TokenType::Gt)?;
            }
            self.expect_peek(TokenType::LParen)?;
            self.next_token();
            let value = self.parse_expression(Precedence::Lowest)?;
            self.expect_peek(TokenType::RParen)?;
            return Some(Expression::TypeWrap {
                token,
                target,
                value: Box::new(value),
            });
        }

        if self.peek_token.token_type == TokenType::Ident
            && (self.peek_token.literal == "Error" || self.peek_token.literal == "Value")
        {
            self.next_token();
            let token = self.curr_token.clone();
            if self.curr_token.literal == "Error" {
                let tag = if self.peek_token.token_type == TokenType::Lt {
                    self.next_token();
                    if self.peek_token.token_type != TokenType::Ident {
                        self.errors.push(diag_hint(
                            codes::EXPECTED_IDENTIFIER,
                            self.peek_token.span,
                            format!("expected error tag name, got {:?}", self.peek_token.literal),
                            "provide a tag name like Error<MyTag>",
                        ));
                        return None;
                    }
                    self.next_token();
                    let tag = self.curr_token.literal.clone();
                    if self.peek_token.token_type == TokenType::RShift {
                        self.next_token();
                    } else {
                        self.expect_peek(TokenType::Gt)?;
                        self.expect_peek(TokenType::Gt)?;
                    }
                    Some(tag)
                } else {
                    self.expect_peek(TokenType::Gt)?;
                    None
                };
                let value = self.parse_single_parenthesized_expression()?;
                return Some(Expression::ErrorConstruct {
                    token,
                    tag,
                    value: Box::new(value),
                });
            }

            self.expect_peek(TokenType::Gt)?;
            let value = self.parse_single_parenthesized_expression()?;
            return Some(Expression::ValueConstruct {
                token,
                value: Box::new(value),
            });
        }

        self.parse_angle_effect_with_target(None)
    }

    fn parse_fail_expression(&mut self) -> Option<Expression> {
        let token = self.curr_token.clone();
        self.next_token();
        let value = self.parse_expression(Precedence::Prefix)?;
        Some(Expression::Fail {
            token,
            value: Box::new(value),
        })
    }

    fn parse_prefix_expression(&mut self) -> Option<Expression> {
        let tok = self.curr_token.clone();
        let operator = tok.literal.clone();

        self.next_token();
        let right = self.parse_expression(Precedence::Prefix)?;

        Some(Expression::Prefix {
            token: tok,
            operator,
            right: Box::new(right),
        })
    }

    fn parse_grouped_expression(&mut self) -> Option<Expression> {
        let tok = self.curr_token.clone();
        self.next_token();

        if self.curr_token.token_type == TokenType::RParen {
            return Some(Expression::TupleLiteral {
                token: tok,
                elements: Vec::new(),
            });
        }

        let first = self.parse_expression(Precedence::Lowest)?;

        if self.peek_token.token_type == TokenType::Comma {
            let mut elements = vec![first];
            while self.peek_token.token_type == TokenType::Comma {
                self.next_token();
                if self.peek_token.token_type == TokenType::RParen {
                    break;
                }
                self.next_token();
                elements.push(self.parse_expression(Precedence::Lowest)?);
            }
            self.expect_peek(TokenType::RParen)?;
            return Some(Expression::TupleLiteral {
                token: tok,
                elements,
            });
        }

        self.expect_peek(TokenType::RParen)?;
        Some(Expression::Grouped(Box::new(first)))
    }

    fn parse_map_literal(&mut self) -> Option<Expression> {
        let tok = self.curr_token.clone();
        let mut entries = Vec::new();

        while self.peek_token.token_type == TokenType::Newline {
            self.next_token();
        }

        if self.peek_token.token_type == TokenType::RBrace {
            self.next_token();
            return Some(Expression::MapLiteral {
                token: tok,
                entries,
            });
        }

        loop {
            self.next_token();

            while self.curr_token.token_type == TokenType::Newline {
                self.next_token();
            }

            if self.curr_token.token_type == TokenType::RBrace {
                break;
            }

            let key = self.parse_expression(Precedence::Lowest)?;
            self.expect_peek(TokenType::Colon)?;
            self.next_token();
            let value = self.parse_expression(Precedence::Lowest)?;
            entries.push((key, value));

            if self.peek_token.token_type == TokenType::Comma {
                self.next_token();
            }

            while self.peek_token.token_type == TokenType::Newline {
                self.next_token();
            }

            if self.peek_token.token_type == TokenType::RBrace {
                self.next_token();
                break;
            }
        }

        Some(Expression::MapLiteral {
            token: tok,
            entries,
        })
    }

    fn parse_function_expression(&mut self) -> Option<Expression> {
        let token = self.curr_token.clone();

        self.expect_peek(TokenType::LParen)?;
        let parameters = self.parse_function_parameters()?;
        let return_type = self.parse_return_type()?;
        let contracts = self.parse_contracts()?;

        self.expect_peek(TokenType::LBrace)?;
        let body = self.parse_block()?;

        Some(Expression::FunctionLiteral {
            token,
            parameters,
            return_type,
            contracts,
            body,
        })
    }

    fn parse_diverge_expression(&mut self) -> Option<Expression> {
        let tok = self.curr_token.clone();
        if self.peek_token.token_type == TokenType::Each {
            self.next_token();
            return self.parse_diverge_each(tok);
        }
        self.expect_peek(TokenType::LBrace)?;
        let body = self.parse_block()?;
        Some(Expression::Diverge { token: tok, body })
    }

    fn parse_diverge_each(&mut self, tok: Token) -> Option<Expression> {
        self.next_token();
        let var = self.expect_name("a loop variable name")?;
        self.expect_peek(TokenType::In)?;
        self.next_token();
        let iterable = self.parse_block_header()?;
        self.expect_peek(TokenType::LBrace)?;
        let body = self.parse_block()?;
        Some(Expression::DivergeEach {
            token: tok,
            variable: var,
            iterable: Box::new(iterable),
            body,
        })
    }

    fn parse_converge_expression(&mut self) -> Option<Expression> {
        let tok = self.curr_token.clone();
        if self.peek_token.token_type == TokenType::LBrace {
            self.errors.push(diag(
                codes::UNEXPECTED_TOKEN,
                tok.span,
                "structured `converge { ... }` blocks aren't supported yet; use `converge <task>`"
                    .to_string(),
            ));
            return None;
        }
        self.next_token();
        let task = self.parse_expression(Precedence::Prefix)?;
        let mut timeout = None;
        if self.peek_token.token_type == TokenType::Within {
            self.next_token();
            self.next_token();
            timeout = Some(Box::new(self.parse_expression(Precedence::Prefix)?));
        }
        Some(Expression::Converge {
            token: tok,
            task: Box::new(task),
            timeout,
        })
    }

    fn parse_function_parameters(&mut self) -> Option<Vec<TypedParam>> {
        let mut params = Vec::new();
        let mut seen_optional = false;

        if self.peek_token.token_type == TokenType::RParen {
            self.next_token();
            return Some(params);
        }

        self.next_token();
        let param = self.parse_single_param(&mut seen_optional)?;
        params.push(param);

        while self.peek_token.token_type == TokenType::Comma {
            self.next_token();
            self.next_token();
            let param = self.parse_single_param(&mut seen_optional)?;
            params.push(param);
        }

        self.expect_peek(TokenType::RParen)?;
        Some(params)
    }

    /// The optional return type after a parameter list:
    /// `fun area(w <int>, h <int>) <int> { ... }`. The outer `None` is a
    /// parse error; `Some(None)` means no return type was written.
    fn parse_return_type(&mut self) -> Option<Option<TypeAnnotation>> {
        if self.peek_token.token_type != TokenType::Lt {
            return Some(None);
        }
        self.next_token();
        Some(Some(self.parse_type_annotation()?))
    }

    /// The `requires` and `ensures` clauses after a signature, each on the same
    /// line or its own. They are keywords only here.
    fn parse_contracts(&mut self) -> Option<Vec<Contract>> {
        let mut contracts = Vec::new();
        loop {
            let mut newlines = 0;
            while self.peek_nth(newlines).token_type == TokenType::Newline {
                newlines += 1;
            }
            let next = self.peek_nth(newlines);
            let ensures = next.literal == "ensures";
            let clause =
                next.token_type == TokenType::Ident && (ensures || next.literal == "requires");
            let body = next.token_type == TokenType::LBrace && !contracts.is_empty();
            if clause || body {
                for _ in 0..newlines {
                    self.next_token();
                }
            }
            if !clause {
                return Some(contracts);
            }
            self.next_token();
            let token = self.curr_token.clone();
            self.next_token();
            let from = self.curr_token.span.start.offset;
            let (condition, old_values) = if ensures {
                self.parse_ensures_condition()
            } else {
                (self.parse_block_header(), Vec::new())
            };
            let condition = condition?;
            let to = self.curr_token.span.end.offset;
            let text = self.source.get(from..to).unwrap_or("its condition");
            contracts.push(Contract {
                token,
                ensures,
                condition,
                text: text.split_whitespace().collect::<Vec<_>>().join(" "),
                old_values,
            });
        }
    }

    /// An `ensures` condition and the `old(...)` values in it.
    fn parse_ensures_condition(&mut self) -> (Option<Expression>, Vec<OldValue>) {
        let outer = std::mem::replace(&mut self.old_scope, OldScope::Condition(Vec::new()));
        let condition = self.parse_block_header();
        match std::mem::replace(&mut self.old_scope, outer) {
            OldScope::Condition(values) => (condition, values),
            OldScope::Outside | OldScope::Value => (condition, Vec::new()),
        }
    }

    /// `old(value)`, with `token` the `old` and the `(` next.
    fn parse_old(&mut self, token: Token) -> Option<Expression> {
        self.next_token();
        let outer = std::mem::replace(&mut self.old_scope, OldScope::Value);
        let parsed = self.parse_call_args();
        self.old_scope = outer;
        let (mut args, named_args) = parsed?;
        let value = match args.pop() {
            Some(value) if args.is_empty() && named_args.is_empty() => value,
            _ => {
                self.errors.push(diag_hint(
                    codes::WRONG_ARGUMENT_COUNT,
                    token.span,
                    "`old` takes exactly one value",
                    "write `old(n)` for what `n` was when the function was called",
                ));
                return None;
            }
        };
        let id = self.next_old_id;
        match &mut self.old_scope {
            OldScope::Condition(values) => values.push(OldValue {
                id,
                value: value.clone(),
            }),
            OldScope::Outside | OldScope::Value => {
                self.errors.push(diag_hint(
                    codes::UNEXPECTED_TOKEN,
                    token.span,
                    "`old` cannot be used inside another `old`",
                    "everything inside `old(...)` is already read on entry, so drop the inner one",
                ));
                return None;
            }
        }
        self.next_old_id += 1;
        Some(Expression::Old {
            token,
            id,
            value: Box::new(value),
        })
    }

    /// Parse a single function parameter: `name`, `name? <type>`, `name <type> = default`
    fn parse_single_param(&mut self, seen_optional: &mut bool) -> Option<TypedParam> {
        let ident = Identifier {
            token: self.curr_token.clone(),
            value: self.curr_token.literal.clone(),
        };

        let optional =
            if self.peek_token.token_type == TokenType::Illegal && self.peek_token.literal == "?" {
                self.next_token();
                true
            } else {
                false
            };

        let type_ann = if self.peek_token.token_type == TokenType::Lt {
            self.next_token();
            Some(self.parse_type_annotation()?)
        } else {
            None
        };

        let default = if self.peek_token.token_type == TokenType::Assign {
            self.next_token();
            self.next_token();
            Some(self.parse_expression(Precedence::Lowest)?)
        } else {
            None
        };

        let has_default = optional || default.is_some();
        if *seen_optional && !has_default {
            self.errors.push(diag_hint(
                codes::REQUIRED_AFTER_OPTIONAL,
                ident.token.span,
                format!(
                    "required parameter '{}' cannot follow optional/default parameters",
                    ident.value
                ),
                "move required parameters before optional ones",
            ));
            return None;
        }
        if has_default {
            *seen_optional = true;
        }

        Some(TypedParam {
            ident,
            type_ann,
            default,
            optional,
        })
    }

    fn parse_named_function_statement(&mut self) -> Option<Statement> {
        let fun_token = self.curr_token.clone();

        self.next_token();
        let name = Identifier {
            token: self.curr_token.clone(),
            value: self.curr_token.literal.clone(),
        };

        self.expect_peek(TokenType::LParen)?;
        let parameters = self.parse_function_parameters()?;
        let return_type = self.parse_return_type()?;
        let contracts = self.parse_contracts()?;

        self.expect_peek(TokenType::LBrace)?;
        let body = self.parse_block()?;

        Some(Statement::Let {
            name,
            value: Expression::FunctionLiteral {
                token: fun_token,
                parameters,
                return_type,
                contracts,
                body,
            },
        })
    }

    fn parse_give_statement(&mut self) -> Option<Statement> {
        let token = self.curr_token.clone();
        self.next_token();
        let value = self.parse_expression(Precedence::Lowest)?;
        Some(Statement::Give { token, value })
    }

    fn parse_introduce_statement(&mut self) -> Option<Statement> {
        let token = self.curr_token.clone();

        if self.peek_token.token_type == TokenType::LBrace {
            self.next_token();
            let mut names = Vec::new();
            if self.peek_token.token_type != TokenType::RBrace {
                self.next_token();
                names.push(Identifier {
                    token: self.curr_token.clone(),
                    value: self.curr_token.literal.clone(),
                });
                while self.peek_token.token_type == TokenType::Comma {
                    self.next_token();
                    self.next_token();
                    names.push(Identifier {
                        token: self.curr_token.clone(),
                        value: self.curr_token.literal.clone(),
                    });
                }
            }
            self.expect_peek(TokenType::RBrace)?;
            self.expect_peek(TokenType::From)?;
            let path = self.parse_module_path()?;
            Some(Statement::Introduce {
                token,
                path,
                selective: Some(names),
            })
        } else {
            let path = self.parse_module_path()?;
            Some(Statement::Introduce {
                token,
                path,
                selective: None,
            })
        }
    }

    fn parse_module_path(&mut self) -> Option<ModulePath> {
        let mut is_relative = false;
        let mut parent_levels: usize = 0;
        let mut segments = Vec::new();

        if self.peek_token.token_type == TokenType::FullStop {
            is_relative = true;
            let mut dot_count = 0;
            while self.peek_token.token_type == TokenType::FullStop {
                self.next_token();
                dot_count += 1;
                if self.peek_token.token_type == TokenType::Ident {
                    break;
                }
            }
            if dot_count > 1 {
                parent_levels = dot_count - 1;
            }
        }

        if self.peek_token.token_type == TokenType::Ident {
            self.next_token();
            segments.push(self.curr_token.literal.clone());

            while self.peek_token.token_type == TokenType::FullStop {
                self.next_token();
                if self.peek_token.token_type == TokenType::Ident {
                    self.next_token();
                    segments.push(self.curr_token.literal.clone());
                } else {
                    self.errors.push(diag(
                        codes::EXPECTED_MODULE_PATH,
                        self.peek_token.span,
                        "expected identifier after `.` in module path",
                    ));
                    return None;
                }
            }
        } else {
            self.errors.push(diag_hint(
                codes::EXPECTED_MODULE_PATH,
                self.peek_token.span,
                format!("expected module name, got {:?}", self.peek_token.literal),
                "use like: introduce math or introduce .utils",
            ));
            return None;
        }

        Some(ModulePath {
            segments,
            is_relative,
            parent_levels,
        })
    }

    fn parse_guard_expression(&mut self, value: Expression) -> Option<Expression> {
        let token = self.curr_token.clone();

        self.next_token();
        if self.curr_token.token_type != TokenType::Ident {
            self.errors.push(diag_hint(
                codes::EXPECTED_IDENTIFIER,
                self.curr_token.span,
                format!(
                    "expected identifier after guard, got {:?}",
                    self.curr_token.literal
                ),
                "use like: value guard err -> fallback",
            ));
            return None;
        }
        let binding = Identifier {
            token: self.curr_token.clone(),
            value: self.curr_token.literal.clone(),
        };

        self.expect_peek(TokenType::Arrow)?;
        self.next_token();
        let fallback = self.parse_expression(Precedence::Lowest)?;

        Some(Expression::Guard {
            token,
            value: Box::new(value),
            binding,
            error_tag: None,
            fallback: Box::new(fallback),
        })
    }

    fn parse_lt_expression(&mut self, left: Expression) -> Option<Expression> {
        if matches!(
            self.peek_token.token_type,
            TokenType::Guard | TokenType::Fail
        ) {
            return self.parse_angle_effect_with_target(Some(left));
        }
        self.parse_infix_expression(left)
    }

    fn parse_unless_expression(&mut self, consequence: Expression) -> Option<Expression> {
        let token = self.curr_token.clone();

        self.next_token();
        let condition = self.parse_expression(Precedence::Lowest)?;

        self.expect_peek(TokenType::Then)?;
        self.next_token();
        let alternative = self.parse_expression(Precedence::Lowest)?;

        Some(Expression::Unless {
            token,
            consequence: Box::new(consequence),
            condition: Box::new(condition),
            alternative: Box::new(alternative),
        })
    }

    fn parse_infix_expression(&mut self, left: Expression) -> Option<Expression> {
        let tok = self.curr_token.clone();
        let operator = tok.literal.clone();
        let precedence = self.curr_precedence();

        self.next_token();
        let right = self.parse_expression(precedence)?;

        Some(Expression::Infix {
            token: tok,
            left: Box::new(left),
            operator,
            right: Box::new(right),
        })
    }

    fn parse_postfix_expression(&mut self, left: Expression) -> Option<Expression> {
        let tok = self.curr_token.clone();
        Some(Expression::Postfix {
            token: tok.clone(),
            left: Box::new(left),
            operator: tok.literal,
        })
    }

    fn parse_call_expression(&mut self, function: Expression) -> Option<Expression> {
        let tok = self.curr_token.clone();
        let (args, named_args) = self.parse_call_args()?;

        Some(Expression::Call {
            token: tok,
            function: Box::new(function),
            args,
            named_args,
        })
    }

    /// Parse call arguments, handling both positional and named: f(a, b, name=val)
    #[allow(clippy::type_complexity)]
    fn parse_call_args(&mut self) -> Option<(Vec<Expression>, Vec<(String, Expression)>)> {
        let mut args = Vec::new();
        let mut named_args: Vec<(String, Expression)> = Vec::new();
        let mut in_named = false;

        while self.peek_token.token_type == TokenType::Newline {
            self.next_token();
        }

        if self.peek_token.token_type == TokenType::RParen {
            self.next_token();
            return Some((args, named_args));
        }

        loop {
            self.next_token();

            if self.curr_token.token_type == TokenType::Ident
                && self.peek_token.token_type == TokenType::Assign
            {
                let name = self.curr_token.literal.clone();
                self.next_token();
                self.next_token();
                let value = self.parse_expression(Precedence::Lowest)?;
                named_args.push((name, value));
                in_named = true;
            } else {
                if in_named {
                    self.errors.push(diag_hint(
                        codes::POSITIONAL_AFTER_NAMED,
                        self.curr_token.span,
                        "positional argument cannot follow named arguments",
                        "put all positional arguments before named ones",
                    ));
                    return None;
                }
                let expr = self.parse_expression(Precedence::Lowest)?;
                args.push(expr);
            }

            while self.peek_token.token_type == TokenType::Newline {
                self.next_token();
            }

            if self.peek_token.token_type != TokenType::Comma {
                break;
            }
            self.next_token();

            while self.peek_token.token_type == TokenType::Newline {
                self.next_token();
            }
            if self.peek_token.token_type == TokenType::RParen {
                break;
            }
        }

        self.expect_peek(TokenType::RParen)?;
        Some((args, named_args))
    }

    fn parse_index_expression(&mut self, left: Expression) -> Option<Expression> {
        let tok = self.curr_token.clone();
        self.next_token();

        if self.curr_token.token_type == TokenType::Colon {
            if self.peek_token.token_type == TokenType::RBracket {
                self.next_token();
                return Some(Expression::Slice {
                    token: tok,
                    left: Box::new(left),
                    start: None,
                    end: None,
                });
            }
            self.next_token();
            let end = self.parse_expression(Precedence::Lowest)?;
            self.expect_peek(TokenType::RBracket)?;
            return Some(Expression::Slice {
                token: tok,
                left: Box::new(left),
                start: None,
                end: Some(Box::new(end)),
            });
        }

        let index = self.parse_expression(Precedence::Lowest)?;

        if self.peek_token.token_type == TokenType::Colon {
            self.next_token();
            if self.peek_token.token_type == TokenType::RBracket {
                self.next_token();
                return Some(Expression::Slice {
                    token: tok,
                    left: Box::new(left),
                    start: Some(Box::new(index)),
                    end: None,
                });
            }
            self.next_token();
            let end = self.parse_expression(Precedence::Lowest)?;
            self.expect_peek(TokenType::RBracket)?;
            return Some(Expression::Slice {
                token: tok,
                left: Box::new(left),
                start: Some(Box::new(index)),
                end: Some(Box::new(end)),
            });
        }

        self.expect_peek(TokenType::RBracket)?;

        Some(Expression::Index {
            token: tok,
            left: Box::new(left),
            index: Box::new(index),
        })
    }

    fn parse_dot_expression(&mut self, left: Expression) -> Option<Expression> {
        let tok = self.curr_token.clone();
        self.next_token();
        let is_name = !matches!(
            self.curr_token.token_type,
            TokenType::String | TokenType::MultilineString | TokenType::Char | TokenType::Illegal
        ) && self
            .curr_token
            .literal
            .starts_with(|c: char| c.is_ascii_alphabetic() || c == '_')
            && self
                .curr_token
                .literal
                .chars()
                .all(|c| c.is_ascii_alphanumeric() || c == '_');
        if !is_name && self.curr_token.token_type != TokenType::Integer {
            self.errors.push(diag(
                codes::EXPECTED_IDENTIFIER,
                self.curr_token.span,
                format!(
                    "expected a field name after `.`, got {:?}",
                    self.curr_token.literal
                ),
            ));
            return None;
        }
        let field = Identifier {
            token: self.curr_token.clone(),
            value: self.curr_token.literal.clone(),
        };

        if let Expression::Ident(ref ident) = left
            && self.peek_token.token_type == TokenType::LBrace
        {
            let mut idx = 1;
            let mut is_struct_shape = false;
            let mut is_empty = false;
            loop {
                let t = self.peek_nth(idx).token_type.clone();
                if t == TokenType::Newline {
                    idx += 1;
                    continue;
                }
                if t == TokenType::RBrace {
                    is_empty = !self.empty_braces_are_body(idx);
                    break;
                }
                if t == TokenType::Ident {
                    let t2 = self.peek_nth(idx + 1).token_type.clone();
                    if t2 == TokenType::Colon {
                        is_struct_shape = true;
                    }
                }
                break;
            }
            if is_struct_shape || is_empty {
                return self.parse_enum_struct_variant(tok, ident.value.clone(), field.value);
            }
        }

        Some(Expression::DotAccess {
            token: tok,
            left: Box::new(left),
            field,
        })
    }

    fn parse_enum_struct_variant(
        &mut self,
        tok: crate::token::Token,
        enum_name: String,
        variant_name: String,
    ) -> Option<Expression> {
        self.next_token();
        let mut fields: Vec<(String, Expression)> = Vec::new();
        while self.peek_token.token_type == TokenType::Newline {
            self.next_token();
        }
        if self.peek_token.token_type == TokenType::RBrace {
            self.next_token();
            return Some(Expression::EnumVariantConstruct {
                token: tok,
                enum_name,
                variant_name,
                kind: crate::ast::EnumConstructKind::Struct(fields),
            });
        }
        loop {
            self.next_token();
            while self.curr_token.token_type == TokenType::Newline {
                self.next_token();
            }
            if self.curr_token.token_type == TokenType::RBrace {
                break;
            }
            let field_name = self.curr_token.literal.clone();
            self.expect_peek(TokenType::Colon)?;
            self.next_token();
            let value = self.parse_expression(Precedence::Lowest)?;
            fields.push((field_name, value));
            if self.peek_token.token_type == TokenType::Comma {
                self.next_token();
            }
            while self.peek_token.token_type == TokenType::Newline {
                self.next_token();
            }
            if self.peek_token.token_type == TokenType::RBrace {
                self.next_token();
                break;
            }
        }
        Some(Expression::EnumVariantConstruct {
            token: tok,
            enum_name,
            variant_name,
            kind: crate::ast::EnumConstructKind::Struct(fields),
        })
    }

    fn parse_struct_literal_from_ident(&mut self, ident: Identifier) -> Option<Expression> {
        let struct_name = ident.value;
        let tok = self.curr_token.clone();

        let mut field_values = Vec::new();

        while self.peek_token.token_type == TokenType::Newline {
            self.next_token();
        }

        if self.peek_token.token_type == TokenType::RBrace {
            self.next_token();
            return Some(Expression::StructLiteral {
                token: tok,
                struct_name,
                field_values,
            });
        }

        loop {
            self.next_token();

            while self.curr_token.token_type == TokenType::Newline {
                self.next_token();
            }

            if self.curr_token.token_type == TokenType::RBrace {
                break;
            }

            let field_name = self.curr_token.literal.clone();
            self.expect_peek(TokenType::Colon)?;
            self.next_token();
            let value = self.parse_expression(Precedence::Lowest)?;
            field_values.push((field_name, value));

            if self.peek_token.token_type == TokenType::Comma {
                self.next_token();
            }

            while self.peek_token.token_type == TokenType::Newline {
                self.next_token();
            }

            if self.peek_token.token_type == TokenType::RBrace {
                self.next_token();
                break;
            }
        }

        Some(Expression::StructLiteral {
            token: tok,
            struct_name,
            field_values,
        })
    }

    fn parse_expression_list(&mut self, end: TokenType) -> Option<Vec<Expression>> {
        let mut args = Vec::new();

        while self.peek_token.token_type == TokenType::Newline {
            self.next_token();
        }

        if self.peek_token.token_type == end {
            self.next_token();
            return Some(args);
        }

        self.next_token();
        args.push(self.parse_expression(Precedence::Lowest)?);

        loop {
            while self.peek_token.token_type == TokenType::Newline {
                self.next_token();
            }

            if self.peek_token.token_type != TokenType::Comma {
                break;
            }
            self.next_token();

            while self.peek_token.token_type == TokenType::Newline {
                self.next_token();
            }

            if self.peek_token.token_type == end {
                break;
            }

            self.next_token();
            args.push(self.parse_expression(Precedence::Lowest)?);
        }

        self.expect_peek(end)?;
        Some(args)
    }

    fn parse_main_block(&mut self) -> Option<Statement> {
        let token = self.curr_token.clone();
        self.expect_peek(TokenType::LBrace)?;
        let body = self.parse_block()?;
        Some(Statement::Main { token, body })
    }

    /// Parse `<test>("name") { ... }`. Curr token is `<`.
    fn parse_test_statement(&mut self) -> Option<Statement> {
        let token = self.curr_token.clone();
        self.next_token();
        self.expect_peek(TokenType::Gt)?;
        self.expect_peek(TokenType::LParen)?;
        self.next_token();
        let name = self.parse_expression(Precedence::Lowest)?;
        self.expect_peek(TokenType::RParen)?;
        self.expect_peek(TokenType::LBrace)?;
        let body = self.parse_block()?;
        Some(Statement::Test { token, name, body })
    }

    fn parse_each_statement(&mut self) -> Option<Statement> {
        let token = self.curr_token.clone();

        self.next_token();
        let mut variable = self.expect_name("a loop variable name")?;

        let mut index_variable = None;
        if self.peek_token.token_type == TokenType::Comma {
            self.next_token();
            self.next_token();
            index_variable = Some(variable);
            variable = self.expect_name("a loop variable name")?;
        }

        self.expect_peek(TokenType::In)?;
        self.next_token();

        let iterable = self.parse_block_header()?;

        self.expect_peek(TokenType::LBrace)?;
        let body = self.parse_block()?;

        Some(Statement::Each {
            token,
            variable,
            index_variable,
            iterable,
            body,
        })
    }

    fn parse_repeat_statement(&mut self) -> Option<Statement> {
        let token = self.curr_token.clone();

        let negate = self.peek_token.token_type == TokenType::Unless;
        if negate {
            self.expect_peek(TokenType::Unless)?;
        } else {
            self.expect_peek(TokenType::When)?;
        }
        self.next_token();

        let raw_condition = self.parse_block_header()?;

        let condition = if negate {
            Self::negate_loop_condition(raw_condition)
        } else {
            raw_condition
        };

        self.expect_peek(TokenType::LBrace)?;
        let body = self.parse_block()?;

        Some(Statement::Repeat {
            token,
            condition,
            body,
        })
    }

    fn parse_pattern_statement(&mut self) -> Option<Statement> {
        let token = self.curr_token.clone();

        self.next_token();
        let name = self.expect_name("a pattern name")?;

        self.expect_peek(TokenType::LParen)?;

        let mut params = Vec::new();
        if self.peek_token.token_type != TokenType::RParen {
            self.next_token();
            params.push(self.expect_name("a pattern parameter name")?);

            while self.peek_token.token_type == TokenType::Comma {
                self.next_token();
                self.next_token();
                params.push(self.expect_name("a pattern parameter name")?);
            }
        }
        self.expect_peek(TokenType::RParen)?;

        self.expect_peek(TokenType::When)?;
        self.next_token();

        let condition = self.parse_expression(Precedence::Lowest)?;

        Some(Statement::Pattern {
            token,
            name,
            params,
            condition,
        })
    }

    fn parse_choose_statement(&mut self) -> Option<Statement> {
        let token = self.curr_token.clone();

        self.next_token();
        let subject = self.parse_expression(Precedence::Lowest)?;

        self.expect_peek(TokenType::LBrace)?;

        let mut arms = Vec::new();

        while self.peek_token.token_type == TokenType::Newline {
            self.next_token();
        }

        while self.peek_token.token_type != TokenType::RBrace
            && self.peek_token.token_type != TokenType::Eof
        {
            self.next_token();

            while self.curr_token.token_type == TokenType::Newline {
                self.next_token();
            }

            if self.curr_token.token_type == TokenType::RBrace {
                break;
            }

            if self.curr_token.token_type == TokenType::Pattern {
                self.next_token();
                let pattern_name = self.expect_name("a pattern name")?.value;

                self.expect_peek(TokenType::LParen)?;

                let mut params = Vec::new();
                if self.peek_token.token_type != TokenType::RParen {
                    self.next_token();
                    params.push(self.expect_name("a pattern parameter name")?);
                    while self.peek_token.token_type == TokenType::Comma {
                        self.next_token();
                        self.next_token();
                        params.push(self.expect_name("a pattern parameter name")?);
                    }
                }
                self.expect_peek(TokenType::RParen)?;

                self.expect_peek(TokenType::When)?;
                self.next_token();

                let condition = self.parse_expression(Precedence::Lowest)?;

                self.expect_peek(TokenType::Arrow)?;
                self.next_token();

                let body = if self.curr_token.token_type == TokenType::LBrace {
                    if self.brace_opens_map_literal() {
                        vec![Statement::Expr(self.parse_expression(Precedence::Lowest)?)]
                    } else {
                        self.parse_block()?
                    }
                } else {
                    let stmt = self.parse_statement()?;
                    vec![stmt]
                };

                arms.push(ChooseArm {
                    pattern_name,
                    inline_params: Some(params),
                    inline_condition: Some(condition),
                    body,
                });
            } else {
                let pattern_name = self.expect_name("a pattern name or `else`")?.value;

                self.expect_peek(TokenType::Arrow)?;
                self.next_token();

                let body = if self.curr_token.token_type == TokenType::LBrace {
                    if self.brace_opens_map_literal() {
                        vec![Statement::Expr(self.parse_expression(Precedence::Lowest)?)]
                    } else {
                        self.parse_block()?
                    }
                } else {
                    let stmt = self.parse_statement()?;
                    vec![stmt]
                };

                arms.push(ChooseArm {
                    pattern_name,
                    inline_params: None,
                    inline_condition: None,
                    body,
                });
            }

            if self.peek_token.token_type == TokenType::Comma {
                self.next_token();
            }

            while self.peek_token.token_type == TokenType::Newline {
                self.next_token();
            }
        }

        self.expect_peek(TokenType::RBrace)?;

        Some(Statement::Choose {
            token,
            subject,
            arms,
        })
    }

    fn parse_option_expression(&mut self) -> Option<Expression> {
        let token = self.curr_token.clone();
        self.expect_peek(TokenType::LBrace)?;

        let mut arms = Vec::new();
        let mut default: Option<Vec<Statement>> = None;
        let mut error_default: Option<Vec<Statement>> = None;

        while self.peek_token.token_type == TokenType::Newline {
            self.next_token();
        }

        while self.peek_token.token_type != TokenType::RBrace
            && self.peek_token.token_type != TokenType::Eof
        {
            self.next_token();

            while self.curr_token.token_type == TokenType::Newline {
                self.next_token();
            }

            if self.curr_token.token_type == TokenType::RBrace {
                break;
            }

            if self.curr_token.token_type == TokenType::Lt
                && self.peek_token.token_type == TokenType::Ident
                && self.peek_token.literal == "Error"
                && self.peek_nth(1).token_type == TokenType::Gt
                && self.peek_nth(2).token_type == TokenType::Arrow
            {
                self.next_token();
                self.expect_peek(TokenType::Gt)?;
                self.expect_peek(TokenType::Arrow)?;
                self.next_token();

                let body = if self.curr_token.token_type == TokenType::LBrace {
                    if self.brace_opens_map_literal() {
                        vec![Statement::Expr(self.parse_expression(Precedence::Lowest)?)]
                    } else {
                        self.parse_block()?
                    }
                } else {
                    let stmt = self.parse_statement()?;
                    vec![stmt]
                };

                error_default = Some(body);

                if self.peek_token.token_type == TokenType::Comma {
                    self.next_token();
                }
                while self.peek_token.token_type == TokenType::Newline {
                    self.next_token();
                }
                continue;
            }

            if self.curr_token.token_type == TokenType::LBrace && !self.brace_opens_map_literal() {
                default = Some(self.parse_block()?);
                if self.peek_token.token_type == TokenType::Comma {
                    self.next_token();
                }
                while self.peek_token.token_type == TokenType::Newline {
                    self.next_token();
                }
                break;
            }

            let expr = self.parse_expression(Precedence::Lowest)?;

            if self.peek_token.token_type == TokenType::Arrow {
                self.next_token();
                self.next_token();

                let body = if self.curr_token.token_type == TokenType::LBrace {
                    if self.brace_opens_map_literal() {
                        vec![Statement::Expr(self.parse_expression(Precedence::Lowest)?)]
                    } else {
                        self.parse_block()?
                    }
                } else {
                    let stmt = self.parse_statement()?;
                    vec![stmt]
                };

                arms.push(OptionArm {
                    condition: expr,
                    body,
                });
            } else if self.peek_token.token_type == TokenType::LBrace {
                self.errors.push(diag_hint(
                    codes::MISSING_ARROW_IN_OPTION_ARM,
                    self.peek_token.span,
                    "missing `->` before block in option arm",
                    "add `->` between the condition and its body: condition -> { ... }",
                ));
                self.next_token();
                let mut depth = 1i32;
                while depth > 0 && self.curr_token.token_type != TokenType::Eof {
                    self.next_token();
                    match self.curr_token.token_type {
                        TokenType::LBrace => depth += 1,
                        TokenType::RBrace => depth -= 1,
                        _ => {}
                    }
                }
                if self.peek_token.token_type == TokenType::Comma {
                    self.next_token();
                }
                while self.peek_token.token_type == TokenType::Newline {
                    self.next_token();
                }
                continue;
            } else if arms.is_empty() && self.peek_token.token_type == TokenType::Comma {
                self.next_token();
                self.next_token();
                let true_expr = self.parse_expression(Precedence::Lowest)?;

                self.expect_peek(TokenType::Comma)?;
                self.next_token();
                let false_expr = self.parse_expression(Precedence::Lowest)?;

                arms.push(OptionArm {
                    condition: expr,
                    body: vec![Statement::Expr(true_expr)],
                });
                default = Some(vec![Statement::Expr(false_expr)]);
                break;
            } else {
                default = Some(vec![Statement::Expr(expr)]);
                if self.peek_token.token_type == TokenType::Comma {
                    self.next_token();
                }
                while self.peek_token.token_type == TokenType::Newline {
                    self.next_token();
                }
                break;
            }

            if self.peek_token.token_type == TokenType::Comma {
                self.next_token();
            }

            while self.peek_token.token_type == TokenType::Newline {
                self.next_token();
            }
        }

        self.expect_peek(TokenType::RBrace)?;

        Some(Expression::Option {
            token,
            arms,
            default,
            error_default,
        })
    }

    fn parse_unless_statement(&mut self) -> Option<Statement> {
        let token = self.curr_token.clone();

        self.next_token();
        let condition = self.parse_block_header()?;

        let negated = Self::negate_expression(condition);

        self.expect_peek(TokenType::LBrace)?;
        let consequence = self.parse_block()?;

        Some(Statement::If {
            token,
            condition: negated,
            consequence,
            alternative: None,
        })
    }

    fn try_postfix_guard(&mut self, stmt: Statement) -> Option<Statement> {
        let eligible = matches!(
            &stmt,
            Statement::Expr(_)
                | Statement::Give { .. }
                | Statement::Skip { .. }
                | Statement::Stop { .. }
                | Statement::Assign { .. }
                | Statement::DotAssign { .. }
                | Statement::IndexAssign { .. }
                | Statement::CompoundAssign { .. }
        );

        if !eligible {
            return Some(stmt);
        }

        if self.peek_token.token_type == TokenType::When {
            self.next_token();
            self.next_token();
            let condition = self.parse_expression(Precedence::Lowest)?;
            return Some(Statement::If {
                token: Token {
                    token_type: TokenType::If,
                    literal: "if".to_string(),
                    span: Span::default(),
                },
                condition,
                consequence: vec![stmt],
                alternative: None,
            });
        }

        if self.peek_token.token_type == TokenType::Unless {
            self.next_token();
            self.next_token();
            let condition = self.parse_expression(Precedence::Lowest)?;
            let alternative = if self.peek_token.token_type == TokenType::Then {
                self.next_token();
                self.next_token();
                let stmt = self.parse_statement_inner()?;
                Some(vec![self.try_postfix_guard(stmt)?])
            } else {
                None
            };
            let negated = Self::negate_expression(condition);
            return Some(Statement::If {
                token: Token {
                    token_type: TokenType::If,
                    literal: "if".to_string(),
                    span: Span::default(),
                },
                condition: negated,
                consequence: vec![stmt],
                alternative,
            });
        }

        Some(stmt)
    }

    fn parse_block(&mut self) -> Option<Vec<Statement>> {
        if !self.enter_nesting() {
            return None;
        }
        let in_header = std::mem::replace(&mut self.in_block_header, false);
        let block = self.parse_block_at_depth();
        self.in_block_header = in_header;
        self.depth -= 1;
        block
    }

    /// The expression in front of a block: `each x in <expr> {`.
    fn parse_block_header(&mut self) -> Option<Expression> {
        let outer = std::mem::replace(&mut self.in_block_header, true);
        let expr = self.parse_expression(Precedence::Lowest);
        self.in_block_header = outer;
        expr
    }

    /// Whether the empty braces closing at `peek_nth(close)` are the body of
    /// the header being parsed rather than a struct literal: `items {}` ends
    /// the line there, where `[Pt {}]` or `f(Pt {})` carries on.
    fn empty_braces_are_body(&mut self, close: usize) -> bool {
        self.in_block_header
            && matches!(
                self.peek_nth(close + 1).token_type,
                TokenType::Newline | TokenType::Eof | TokenType::RBrace
            )
    }

    fn parse_block_at_depth(&mut self) -> Option<Vec<Statement>> {
        let mut statements = Vec::new();

        let open_brace_span = self.curr_token.span;
        self.next_token();

        while self.curr_token.token_type == TokenType::Newline {
            self.next_token();
        }

        while self.curr_token.token_type != TokenType::RBrace
            && self.curr_token.token_type != TokenType::Eof
        {
            if self.too_deep {
                return None;
            }
            if let Some(stmt) = self.parse_statement() {
                self.expect_statement_end(true);
                statements.push(stmt);
            }
            self.next_token();

            while self.curr_token.token_type == TokenType::Newline {
                self.next_token();
            }
        }

        if self.curr_token.token_type == TokenType::Eof {
            self.errors.push(diag_hint(
                codes::UNCLOSED_DELIMITER,
                open_brace_span,
                "unclosed block: expected '}' before end of file",
                "add a closing '}' to match this opening brace",
            ));
            return None;
        }

        Some(statements)
    }

    fn parse_struct_definition(&mut self) -> Option<Statement> {
        let token = self.curr_token.clone();

        self.next_token();
        let name = Identifier {
            token: self.curr_token.clone(),
            value: self.curr_token.literal.clone(),
        };

        let parent = if self.peek_token.token_type == TokenType::LParen {
            self.next_token();
            self.next_token();
            let parent_ident = Identifier {
                token: self.curr_token.clone(),
                value: self.curr_token.literal.clone(),
            };
            self.expect_peek(TokenType::RParen)?;
            Some(parent_ident)
        } else if self.peek_token.token_type == TokenType::Ident
            && self.peek_token.literal == "includes"
            && self.peek_nth(1).token_type == TokenType::Ident
        {
            self.next_token();
            self.next_token();
            let parent_ident = Identifier {
                token: self.curr_token.clone(),
                value: self.curr_token.literal.clone(),
            };
            Some(parent_ident)
        } else {
            None
        };

        self.expect_peek(TokenType::LBrace)?;

        let mut fields = Vec::new();

        while self.peek_token.token_type == TokenType::Newline {
            self.next_token();
        }

        while self.peek_token.token_type != TokenType::RBrace
            && self.peek_token.token_type != TokenType::Eof
        {
            self.next_token();

            while self.curr_token.token_type == TokenType::Newline {
                self.next_token();
            }

            if self.curr_token.token_type == TokenType::RBrace {
                return Some(Statement::StructDef {
                    token,
                    name,
                    parent,
                    fields,
                });
            }

            let hidden = if self.curr_token.token_type == TokenType::Hide
                || (self.curr_token.token_type == TokenType::Ident
                    && self.curr_token.literal == "hidden"
                    && self.peek_token.token_type == TokenType::Ident)
            {
                self.next_token();
                true
            } else {
                false
            };

            let field_name = Identifier {
                token: self.curr_token.clone(),
                value: self.curr_token.literal.clone(),
            };

            self.expect_peek(TokenType::Lt)?;
            let type_ann = self.parse_type_annotation()?;

            fields.push(crate::ast::StructField {
                name: field_name,
                type_ann,
                hidden,
            });

            while self.peek_token.token_type == TokenType::Newline {
                self.next_token();
            }
        }

        self.expect_peek(TokenType::RBrace)?;

        Some(Statement::StructDef {
            token,
            name,
            parent,
            fields,
        })
    }

    fn parse_enum_definition(&mut self) -> Option<Statement> {
        let token = self.curr_token.clone();

        self.next_token();
        let name = Identifier {
            token: self.curr_token.clone(),
            value: self.curr_token.literal.clone(),
        };

        self.expect_peek(TokenType::LBrace)?;

        let mut variants: Vec<crate::ast::EnumVariant> = Vec::new();

        while self.peek_token.token_type == TokenType::Newline {
            self.next_token();
        }

        while self.peek_token.token_type != TokenType::RBrace
            && self.peek_token.token_type != TokenType::Eof
        {
            self.next_token();

            while self.curr_token.token_type == TokenType::Newline
                || self.curr_token.token_type == TokenType::Comma
            {
                self.next_token();
            }

            if self.curr_token.token_type == TokenType::RBrace {
                return Some(Statement::EnumDef {
                    token,
                    name,
                    variants,
                });
            }

            if self.curr_token.token_type != TokenType::Ident {
                return None;
            }

            let variant_name = Identifier {
                token: self.curr_token.clone(),
                value: self.curr_token.literal.clone(),
            };

            let kind = match self.peek_token.token_type {
                TokenType::Colon => {
                    self.next_token();
                    self.next_token();
                    let expr = self.parse_expression(Precedence::Lowest)?;
                    crate::ast::VariantKind::Unit(Some(expr))
                }
                TokenType::LParen => {
                    self.next_token();
                    let mut params: Vec<(Identifier, TypeAnnotation)> = Vec::new();
                    if self.peek_token.token_type != TokenType::RParen {
                        loop {
                            self.next_token();
                            let param_name = Identifier {
                                token: self.curr_token.clone(),
                                value: self.curr_token.literal.clone(),
                            };
                            self.expect_peek(TokenType::Lt)?;
                            let type_ann = self.parse_type_annotation()?;
                            params.push((param_name, type_ann));
                            if self.peek_token.token_type == TokenType::Comma {
                                self.next_token();
                            } else {
                                break;
                            }
                        }
                    }
                    self.expect_peek(TokenType::RParen)?;
                    crate::ast::VariantKind::Tuple(params)
                }
                TokenType::LBrace => {
                    self.next_token();
                    let mut fields: Vec<crate::ast::StructField> = Vec::new();
                    while self.peek_token.token_type == TokenType::Newline
                        || self.peek_token.token_type == TokenType::Comma
                    {
                        self.next_token();
                    }
                    while self.peek_token.token_type != TokenType::RBrace
                        && self.peek_token.token_type != TokenType::Eof
                    {
                        self.next_token();
                        while self.curr_token.token_type == TokenType::Newline
                            || self.curr_token.token_type == TokenType::Comma
                        {
                            self.next_token();
                        }
                        if self.curr_token.token_type == TokenType::RBrace {
                            break;
                        }
                        let field_name = Identifier {
                            token: self.curr_token.clone(),
                            value: self.curr_token.literal.clone(),
                        };
                        self.expect_peek(TokenType::Lt)?;
                        let type_ann = self.parse_type_annotation()?;
                        fields.push(crate::ast::StructField {
                            name: field_name,
                            type_ann,
                            hidden: false,
                        });
                        while self.peek_token.token_type == TokenType::Newline
                            || self.peek_token.token_type == TokenType::Comma
                        {
                            self.next_token();
                        }
                    }
                    self.expect_peek(TokenType::RBrace)?;
                    crate::ast::VariantKind::Struct(fields)
                }
                _ => crate::ast::VariantKind::Unit(None),
            };

            variants.push(crate::ast::EnumVariant {
                name: variant_name,
                kind,
            });

            while self.peek_token.token_type == TokenType::Newline
                || self.peek_token.token_type == TokenType::Comma
            {
                self.next_token();
            }
        }

        self.expect_peek(TokenType::RBrace)?;

        Some(Statement::EnumDef {
            token,
            name,
            variants,
        })
    }

    fn parse_includes_statement(&mut self) -> Option<Statement> {
        let struct_name = Identifier {
            token: self.curr_token.clone(),
            value: self.curr_token.literal.clone(),
        };
        let token = self.curr_token.clone();

        self.next_token();
        self.expect_peek(TokenType::LBrace)?;

        let mut methods = Vec::new();

        while self.peek_token.token_type == TokenType::Newline {
            self.next_token();
        }

        while self.peek_token.token_type != TokenType::RBrace
            && self.peek_token.token_type != TokenType::Eof
        {
            self.next_token();

            while self.curr_token.token_type == TokenType::Newline {
                self.next_token();
            }

            if self.curr_token.token_type == TokenType::RBrace {
                break;
            }

            if self.curr_token.token_type != TokenType::Function {
                self.errors.push(diag_hint(
                    codes::EXPECTED_FUN_IN_INCLUDES,
                    self.curr_token.span,
                    format!(
                        "expected `fun` inside includes block, got {:?}",
                        self.curr_token.literal
                    ),
                    "includes blocks should only contain method definitions: fun name() { ... }",
                ));
                return None;
            }

            let fun_token = self.curr_token.clone();

            self.next_token();
            let method_name = Identifier {
                token: self.curr_token.clone(),
                value: self.curr_token.literal.clone(),
            };

            self.expect_peek(TokenType::LParen)?;
            let parameters = self.parse_function_parameters()?;
            let return_type = self.parse_return_type()?;
            let contracts = self.parse_contracts()?;

            self.expect_peek(TokenType::LBrace)?;
            let body = self.parse_block()?;

            let func_expr = Expression::FunctionLiteral {
                token: fun_token,
                parameters,
                return_type,
                contracts,
                body,
            };

            methods.push((method_name, func_expr));

            while self.peek_token.token_type == TokenType::Newline {
                self.next_token();
            }
        }

        self.expect_peek(TokenType::RBrace)?;

        Some(Statement::IncludesDef {
            token,
            struct_name,
            methods,
        })
    }

    /// Skip tokens until a likely statement boundary, for error recovery.
    fn synchronize(&mut self) {
        let mut brace_depth: i32 = 0;
        loop {
            match self.curr_token.token_type {
                TokenType::Eof => break,
                TokenType::LBrace => {
                    brace_depth += 1;
                    self.next_token();
                    continue;
                }
                TokenType::RBrace => {
                    if brace_depth > 0 {
                        brace_depth -= 1;
                        self.next_token();
                        continue;
                    }
                    self.next_token();
                    break;
                }
                _ => {}
            }
            if brace_depth == 0 {
                match self.curr_token.token_type {
                    TokenType::Each
                    | TokenType::Repeat
                    | TokenType::Pattern
                    | TokenType::Choose
                    | TokenType::Struct
                    | TokenType::Function
                    | TokenType::Give
                    | TokenType::Introduce
                    | TokenType::Unless
                    | TokenType::OptionKw => break,
                    _ => {}
                }
                if self.curr_token.token_type == TokenType::Newline
                    && !matches!(
                        self.peek_token.token_type,
                        TokenType::Newline | TokenType::Eof
                    )
                {
                    self.next_token();
                    break;
                }
            }
            self.next_token();
        }
    }

    fn next_token(&mut self) {
        self.curr_token = self.peek_token.clone();
        if let Some(buffered) = self.lookahead_buffer.pop_front() {
            self.peek_token = buffered;
        } else {
            self.peek_token = self.lexer.next_token();
        }
    }

    /// With the current token on `{` in arm or default-arm position, does it open a map literal rather than a block?
    ///
    /// `{}` is the empty map and `{ <key> :` is a map entry; anything else is a block. A compound key (`{a + b: 1}`) reads as a block.
    fn brace_opens_map_literal(&mut self) -> bool {
        let mut idx = 0;
        while self.peek_nth(idx).token_type == TokenType::Newline {
            idx += 1;
        }
        if self.peek_nth(idx).token_type == TokenType::RBrace {
            return true;
        }
        self.peek_nth(idx + 1).token_type == TokenType::Colon
    }

    fn peek_nth(&mut self, n: usize) -> &Token {
        if n == 0 {
            return &self.peek_token;
        }
        let needed = n;
        while self.lookahead_buffer.len() < needed {
            let tok = self.lexer.next_token();
            self.lookahead_buffer.push_back(tok);
        }
        &self.lookahead_buffer[needed - 1]
    }

    fn peek_unless_has_then(&mut self) -> bool {
        if self.peek_token.token_type != TokenType::Unless {
            return false;
        }

        let mut idx = 1;
        let mut depth = 0usize;
        loop {
            match self.peek_nth(idx).token_type {
                TokenType::Then if depth == 0 => return true,
                TokenType::LParen
                | TokenType::LBracket
                | TokenType::LBrace
                | TokenType::InterpStart
                | TokenType::MultilineInterpStart => depth += 1,
                TokenType::RParen
                | TokenType::RBracket
                | TokenType::RBrace
                | TokenType::InterpEnd => {
                    if depth == 0 {
                        return false;
                    }
                    depth -= 1;
                }
                TokenType::Newline | TokenType::Comma if depth == 0 => return false,
                TokenType::Eof => return false,
                _ => {}
            }
            idx += 1;
        }
    }

    /// Skips one annotation member; the flag says whether it also consumed the
    /// annotation's closing `>`.
    fn skip_type_member_at(&mut self, mut pos: usize) -> Option<(usize, bool)> {
        let token_type = self.peek_nth(pos).token_type.clone();
        let token_literal = self.peek_nth(pos).literal.clone();
        if !Self::is_type_name_token(&token_type) {
            return None;
        }
        let next_type = self.peek_nth(pos + 1).token_type.clone();
        let next_next_type = self.peek_nth(pos + 2).token_type.clone();
        if token_type == TokenType::Ident
            && token_literal == "Error"
            && next_type == TokenType::Lt
            && next_next_type == TokenType::Ident
        {
            let closing_type = self.peek_nth(pos + 3).token_type.clone();
            return match closing_type {
                TokenType::Gt => Some((pos + 4, false)),
                TokenType::RShift => Some((pos + 4, true)),
                _ => None,
            };
        }
        if token_type == TokenType::Ident
            && next_type == TokenType::FullStop
            && next_next_type == TokenType::Ident
        {
            return Some((pos + 3, false));
        }
        pos += 1;
        Some((pos, false))
    }

    /// Scans past a type annotation starting at peek_nth(offset).
    /// Supports both `<A || B>` and legacy `<A> || <B>` unions.
    /// Returns the offset of the token AFTER the full type annotation.
    fn skip_type_annotation(&mut self, start: usize) -> Option<usize> {
        if self.peek_nth(start).token_type != TokenType::Lt {
            return None;
        }
        let (mut pos, mut closed) = self.skip_type_member_at(start + 1)?;

        loop {
            let current_type = self.peek_nth(pos).token_type.clone();
            if closed && current_type != TokenType::DoublePipe {
                return Some(pos);
            }
            let next_type = self.peek_nth(pos + 1).token_type.clone();
            match current_type {
                TokenType::Gt if next_type == TokenType::DoublePipe => {
                    pos += 1;
                }
                TokenType::Gt | TokenType::RShift => return Some(pos + 1),
                TokenType::DoublePipe => {
                    pos += 1;
                    if self.peek_nth(pos).token_type == TokenType::Lt {
                        pos += 1;
                    }
                    (pos, closed) = self.skip_type_member_at(pos)?;
                }
                _ => return None,
            }
        }
    }

    fn is_typed_declaration(&mut self) -> bool {
        if let Some(after) = self.skip_type_annotation(0) {
            let t = self.peek_nth(after).token_type.clone();
            t == TokenType::Assign || t == TokenType::Walrus
        } else {
            false
        }
    }

    fn is_typed_declare_shorthand(&mut self) -> bool {
        if let Some(after) = self.skip_type_annotation(0) {
            let t = self.peek_nth(after).token_type.clone();
            t != TokenType::Assign && t != TokenType::Walrus
        } else {
            false
        }
    }

    fn is_as_typed_declare(&mut self) -> bool {
        self.skip_type_annotation(1).is_some()
    }

    fn register_prefix(&mut self, tt: TokenType, f: PrefixParseFn) {
        self.prefix_fns.insert(tt, f);
    }

    fn register_infix(&mut self, tt: TokenType, f: InfixParseFn) {
        self.infix_fns.insert(tt, f);
    }

    fn expect_peek(&mut self, tt: TokenType) -> Option<()> {
        if self.peek_token.token_type == tt {
            self.next_token();
            Some(())
        } else {
            let suggestion = Self::suggest_for_expected(&tt, &self.peek_token);
            let mut d = diag(
                codes::UNEXPECTED_TOKEN,
                self.peek_token.span,
                format!(
                    "expected {:?}, got {:?} ({:?})",
                    tt, self.peek_token.token_type, self.peek_token.literal
                ),
            );
            if let Some(hint) = suggestion {
                d = d.help(hint);
            }
            self.errors.push(d);
            None
        }
    }

    fn suggest_for_expected(expected: &TokenType, got: &Token) -> Option<String> {
        match expected {
            TokenType::RBrace => Some("you may be missing a closing `}`".to_string()),
            TokenType::RParen => Some("you may be missing a closing `)`".to_string()),
            TokenType::RBracket => Some("you may be missing a closing `]`".to_string()),
            TokenType::LBrace => Some("expected a `{` to open a block".to_string()),
            TokenType::LParen => Some("expected `(` for function parameters".to_string()),
            TokenType::In => Some("did you mean `each <var> in <iterable>`?".to_string()),
            TokenType::When => Some("did you mean `repeat when <condition>`?".to_string()),
            TokenType::Arrow => Some("expected `->` to separate pattern from body".to_string()),
            TokenType::Then => Some("did you mean `unless <cond> then <fallback>`?".to_string()),
            TokenType::Lt => match got.token_type {
                TokenType::Includes
                | TokenType::Function
                | TokenType::Struct
                | TokenType::Each
                | TokenType::Repeat
                | TokenType::Introduce => {
                    Some("you may be missing a closing `}` on a previous block".to_string())
                }
                TokenType::Assign => {
                    Some("use `<type>` for type annotations, e.g. `name <str>`".to_string())
                }
                _ => Some("expected `<type>` annotation, e.g. `<str>`, `<int>`".to_string()),
            },
            TokenType::Gt => {
                Some("you may be missing a closing `>` on a type annotation".to_string())
            }
            TokenType::Colon => {
                if got.token_type == TokenType::Assign {
                    Some("use `:` not `=` to separate key from value".to_string())
                } else {
                    None
                }
            }
            TokenType::Walrus | TokenType::Assign => {
                if got.token_type == TokenType::Assign {
                    Some("use `:=` for initial assignment or `=` for reassignment".to_string())
                } else {
                    None
                }
            }
            TokenType::Includes => Some("did you mean `StructName includes { ... }`?".to_string()),
            TokenType::From => Some("did you mean `introduce {name} from module`?".to_string()),
            _ => None,
        }
    }

    fn peek_precedence(&self) -> Precedence {
        precedence_of(&self.peek_token.token_type)
    }

    fn curr_precedence(&self) -> Precedence {
        precedence_of(&self.curr_token.token_type)
    }
}

#[cfg(test)]
mod tests;

/// What Oxigen calls a keyword from another language, for a word that is not
/// one here and so parses as a plain name.
fn foreign_keyword(word: &str) -> Option<&'static str> {
    Some(match word {
        "return" => {
            "Oxigen has no `return`: a function returns its last expression. \
             To return early, use `give value` (or `give value when condition`)"
        }
        "break" => "to leave a loop, use `stop`",
        "continue" => "to go to the next loop iteration, use `skip`",
        "let" | "var" | "const" => "declare a variable with `name := value`",
        "def" | "func" | "function" | "fn" => "define a function with `fun name(params) { ... }`",
        "import" | "require" | "use" | "include" => "import a module with `introduce name`",
        "if" | "elif" | "switch" => {
            "branch with `option { condition -> { ... } }` (see control flow docs)"
        }
        "while" => "loop with `repeat when condition { ... }`",
        "for" | "foreach" => "loop with `each item in collection { ... }`",
        "throw" | "raise" => "raise an error with `fail \"message\"`",
        _ => return None,
    })
}

/// The arithmetic operator a compound-assignment token applies (`+=` -> `+`).
fn compound_operator(token_type: &TokenType) -> Option<&'static str> {
    match token_type {
        TokenType::PlusAssign => Some("+"),
        TokenType::MinusAssign => Some("-"),
        TokenType::AsteriskAssign => Some("*"),
        TokenType::SlashAssign => Some("/"),
        _ => None,
    }
}
