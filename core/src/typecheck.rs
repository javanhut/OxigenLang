//! The part of `oxigen check` that looks at types, calls and members.
//!
//! It reports only what is certain to fail when the line runs. Anything it
//! cannot work out has no type (`None`), and nothing is ever reported about a
//! value without one, so untyped code stays quiet and one mistake does not
//! cause a second report further on.
//!
//! Names are not resolved by scope. A name counts only when the program binds
//! it exactly once; one that is shadowed or redefined anywhere has no type.
//! Whether a value fits an annotation is decided by the VM's own `type_matches`.

use crate::ast::*;
use crate::compiler::Compiler;
use crate::diagnostics::suggest::nearest;
use crate::diagnostics::{Applicability, Diagnostic, Edit, registry as codes};
use crate::token::Span;
use crate::vm::{is_builtin_type_name, type_matches};
use std::collections::{HashMap, HashSet};

/// Everything `oxigen check` reports for a program that parses. `known` holds
/// the names that exist without being defined (builtins, and whatever the host
/// adds); `load` returns the source of an imported module, if it can be found.
pub fn check(
    program: &Program,
    known: &HashSet<String>,
    load: &dyn Fn(&str) -> Option<String>,
) -> Vec<Diagnostic> {
    let mut out = Compiler::new().check(program, known);
    let mut paths = Vec::new();
    visit(program, &mut |node| {
        if let Node::S(Statement::Introduce { path, .. }) = node {
            paths.push(path.import_path());
        }
    });
    let sources: Vec<(String, Program)> = paths
        .into_iter()
        .filter_map(|path| {
            let source = load(&path)?;
            let mut parser = crate::parser::Parser::new(crate::lexer::Lexer::new(&source), &source);
            let program = parser.parse_program();
            parser.errors().is_empty().then_some((path, program))
        })
        .collect();
    let modules = sources
        .iter()
        .map(|(path, program)| (path.as_str(), Index::new(program, known)))
        .collect();
    let mut checker = Checker {
        index: Index::new(program, known),
        modules,
        known,
        out: Vec::new(),
        quiet: false,
        returns: None,
        owner: None,
    };
    for stmt in &program.statements {
        checker.node(Node::S(stmt));
    }
    out.append(&mut checker.out);
    out
}

#[derive(Clone, Copy)]
enum Node<'a> {
    S(&'a Statement),
    E(&'a Expression),
}

fn stmts(body: &[Statement]) -> impl Iterator<Item = Node<'_>> {
    body.iter().map(Node::S)
}

/// The statements and expressions directly inside `node`.
fn children(node: Node<'_>) -> Vec<Node<'_>> {
    use Node::{E, S};
    let mut out = Vec::new();
    match node {
        S(stmt) => match stmt {
            Statement::Let { value, .. }
            | Statement::Expr(value)
            | Statement::Give { value, .. }
            | Statement::TypedLet { value, .. }
            | Statement::Assign { value, .. }
            | Statement::Lock { value, .. } => out.push(E(value)),
            Statement::Each { iterable, body, .. } => {
                out.push(E(iterable));
                out.extend(stmts(body));
            }
            Statement::Repeat {
                condition, body, ..
            } => {
                out.push(E(condition));
                out.extend(stmts(body));
            }
            Statement::Pattern { condition, .. } => out.push(E(condition)),
            Statement::Choose { subject, arms, .. } => {
                out.push(E(subject));
                for arm in arms {
                    out.extend(arm.inline_condition.iter().map(E));
                    out.extend(stmts(&arm.body));
                }
            }
            Statement::If {
                condition,
                consequence,
                alternative,
                ..
            } => {
                out.push(E(condition));
                out.extend(stmts(consequence));
                out.extend(alternative.iter().flat_map(|b| stmts(b)));
            }
            Statement::EnumDef { variants, .. } => {
                out.extend(variants.iter().filter_map(|v| match &v.kind {
                    VariantKind::Unit(Some(value)) => Some(E(value)),
                    _ => None,
                }));
            }
            Statement::IncludesDef { methods, .. } => {
                out.extend(methods.iter().map(|(_, m)| E(m)));
            }
            Statement::DotAssign { object, value, .. } => out.extend([E(object), E(value)]),
            Statement::Unpack { value, values, .. } => match values {
                Some(values) => out.extend(values.iter().map(E)),
                None => out.push(E(value)),
            },
            Statement::IndexAssign {
                object,
                index,
                value,
                ..
            } => out.extend([E(object), E(index), E(value)]),
            Statement::CompoundAssign { target, value, .. } => out.extend([E(target), E(value)]),
            Statement::Main { body, .. } => out.extend(stmts(body)),
            Statement::Test { name, body, .. } => {
                out.push(E(name));
                out.extend(stmts(body));
            }
            Statement::TypedDeclare { .. }
            | Statement::StructDef { .. }
            | Statement::Introduce { .. }
            | Statement::Skip { .. }
            | Statement::Stop { .. } => {}
        },
        E(expr) => match expr {
            Expression::Ident(_)
            | Expression::Int { .. }
            | Expression::Str { .. }
            | Expression::Float { .. }
            | Expression::Char { .. }
            | Expression::Boolean { .. }
            | Expression::NoneExpr { .. } => {}
            Expression::Array { elements, .. } | Expression::TupleLiteral { elements, .. } => {
                out.extend(elements.iter().map(E));
            }
            Expression::Prefix { right, .. } => out.push(E(right)),
            Expression::Infix { left, right, .. } => out.extend([E(left), E(right)]),
            Expression::Postfix { left, .. } | Expression::DotAccess { left, .. } => {
                out.push(E(left));
            }
            Expression::Call {
                function,
                args,
                named_args,
                ..
            } => {
                out.push(E(function));
                out.extend(args.iter().map(E));
                out.extend(named_args.iter().map(|(_, v)| E(v)));
            }
            Expression::Index { left, index, .. } => out.extend([E(left), E(index)]),
            Expression::Grouped(inner) => out.push(E(inner)),
            Expression::FunctionLiteral {
                parameters,
                contracts,
                body,
                ..
            } => {
                out.extend(parameters.iter().filter_map(|p| p.default.as_ref()).map(E));
                out.extend(contracts.iter().map(|c| E(&c.condition)));
                out.extend(stmts(body));
            }
            Expression::StructLiteral { field_values, .. } => {
                out.extend(field_values.iter().map(|(_, v)| E(v)));
            }
            Expression::EnumVariantConstruct { kind, .. } => match kind {
                EnumConstructKind::Tuple(values) => out.extend(values.iter().map(E)),
                EnumConstructKind::Struct(fields) => {
                    out.extend(fields.iter().map(|(_, v)| E(v)));
                }
            },
            Expression::Slice {
                left, start, end, ..
            } => {
                out.push(E(left));
                out.extend(start.iter().chain(end).map(|e| E(e)));
            }
            Expression::MapLiteral { entries, .. } => {
                out.extend(entries.iter().flat_map(|(k, v)| [E(k), E(v)]));
            }
            Expression::Option {
                arms,
                default,
                error_default,
                ..
            } => {
                for arm in arms {
                    out.push(E(&arm.condition));
                    out.extend(stmts(&arm.body));
                }
                out.extend(default.iter().chain(error_default).flat_map(|b| stmts(b)));
            }
            Expression::Guard {
                value, fallback, ..
            } => out.extend([E(value), E(fallback)]),
            Expression::Log { message, .. } => out.extend(message.iter().map(|m| E(m))),
            Expression::ErrorConstruct { value, .. }
            | Expression::ValueConstruct { value, .. }
            | Expression::TypeWrap { value, .. }
            | Expression::Fail { value, .. } => out.push(E(value)),
            Expression::Unless {
                consequence,
                condition,
                alternative,
                ..
            } => out.extend([E(consequence), E(condition), E(alternative)]),
            Expression::StringInterp { parts, .. } => {
                out.extend(parts.iter().filter_map(|p| match p {
                    StringInterpPart::Expr(e) => Some(E(e)),
                    StringInterpPart::Literal(_) => None,
                }));
            }
            Expression::Diverge { body, .. } => out.extend(stmts(body)),
            Expression::DivergeEach { iterable, body, .. } => {
                out.push(E(iterable));
                out.extend(stmts(body));
            }
            Expression::Old { value, .. } => out.push(E(value)),
            Expression::Converge { task, timeout, .. } => {
                out.push(E(task));
                out.extend(timeout.iter().map(|t| E(t)));
            }
        },
    }
    out
}

/// Calls `f` on every node of `program`.
fn visit<'a>(program: &'a Program, f: &mut dyn FnMut(Node<'a>)) {
    let mut todo: Vec<Node<'a>> = stmts(&program.statements).collect();
    while let Some(node) = todo.pop() {
        f(node);
        todo.extend(children(node));
    }
}

/// Every name `expr` reads, at any depth.
pub(crate) fn names_in(expr: &Expression) -> Vec<&Identifier> {
    let mut names = Vec::new();
    let mut todo = vec![Node::E(expr)];
    while let Some(node) = todo.pop() {
        if let Node::E(Expression::Ident(name)) = node {
            names.push(name);
        }
        todo.extend(children(node));
    }
    names
}

/// What the only binding of a name is.
#[derive(Clone, Copy)]
enum Kind<'a> {
    /// A variable or parameter whose annotation locks its type.
    Locked(&'a TypeAnnotation),
    /// `name := value`.
    Value(&'a Expression),
    Function(Signature<'a>),
    Struct,
    Enum(&'a [EnumVariant]),
    /// `introduce path`.
    Module(&'a ModulePath),
    /// `introduce {name} from path`.
    Imported(&'a ModulePath),
    Other,
}

#[derive(Clone, Copy)]
struct Signature<'a> {
    params: &'a [TypedParam],
    returns: Option<&'a TypeAnnotation>,
    span: Span,
}

struct Binding<'a> {
    kind: Kind<'a>,
    declared: usize,
    assigned: usize,
}

struct StructInfo<'a> {
    parent: Option<&'a str>,
    fields: &'a [StructField],
    methods: Vec<(&'a str, Signature<'a>)>,
}

/// A struct's fields and methods, its parents' included.
struct Layout<'a> {
    fields: Vec<&'a StructField>,
    methods: Vec<(&'a str, Signature<'a>)>,
}

impl<'a> Layout<'a> {
    fn names(&self) -> impl Iterator<Item = &'a str> {
        let fields = self.fields.iter().map(|f| f.name.value.as_str());
        fields.chain(self.methods.iter().map(|(n, _)| *n))
    }
}

/// What a program (or module) binds.
struct Index<'a> {
    bindings: HashMap<&'a str, Binding<'a>>,
    structs: HashMap<&'a str, StructInfo<'a>>,
    hidden: &'a [String],
}

fn signature(value: &Expression, span: Span) -> Option<Signature<'_>> {
    match value {
        Expression::FunctionLiteral {
            parameters,
            return_type,
            ..
        } => Some(Signature {
            params: parameters,
            returns: return_type.as_ref(),
            span,
        }),
        _ => None,
    }
}

impl<'a> Index<'a> {
    fn new(program: &'a Program, known: &HashSet<String>) -> Self {
        let mut index = Index {
            bindings: HashMap::new(),
            structs: HashMap::new(),
            hidden: &program.hidden,
        };
        visit(program, &mut |node| index.bind(node));
        visit(program, &mut |node| {
            if let Node::S(Statement::IncludesDef {
                struct_name,
                methods,
                ..
            }) = node
                && let Some(info) = index.structs.get_mut(struct_name.value.as_str())
            {
                info.methods.extend(methods.iter().filter_map(|(name, m)| {
                    Some((name.value.as_str(), signature(m, name.token.span)?))
                }));
            }
        });
        // A definition counts only at the top level, where every use sees it,
        // and not when it replaces a builtin, which calls before it still reach.
        let top: HashSet<&str> = program
            .statements
            .iter()
            .filter_map(|s| match s {
                Statement::Let { name, .. }
                | Statement::StructDef { name, .. }
                | Statement::EnumDef { name, .. } => Some(name.value.as_str()),
                _ => None,
            })
            .collect();
        for (name, binding) in &mut index.bindings {
            let definition = matches!(
                binding.kind,
                Kind::Function(_) | Kind::Struct | Kind::Enum(_)
            );
            if known.contains(*name) || definition && !top.contains(name) {
                binding.kind = Kind::Other;
            }
        }
        index
    }

    fn declare(&mut self, name: &'a Identifier, kind: Kind<'a>) {
        self.declare_name(&name.value, kind);
    }

    fn declare_name(&mut self, name: &'a str, kind: Kind<'a>) {
        let entry = self.bindings.entry(name).or_insert(Binding {
            kind,
            declared: 0,
            assigned: 0,
        });
        entry.kind = kind;
        entry.declared += 1;
    }

    fn assign(&mut self, name: &'a Identifier) {
        let entry = self.bindings.entry(&name.value).or_insert(Binding {
            kind: Kind::Other,
            declared: 0,
            assigned: 0,
        });
        entry.assigned += 1;
    }

    fn bind(&mut self, node: Node<'a>) {
        match node {
            Node::S(stmt) => match stmt {
                Statement::Let { name, value } => {
                    let kind = match signature(value, name.token.span) {
                        Some(sig) => Kind::Function(sig),
                        None => Kind::Value(value),
                    };
                    self.declare(name, kind);
                }
                Statement::TypedLet { name, type_ann, .. }
                | Statement::TypedDeclare { name, type_ann } => {
                    self.declare(name, Kind::Locked(type_ann));
                }
                Statement::Lock {
                    name,
                    type_ann,
                    value,
                    ..
                } => {
                    let kind = type_ann.as_ref().map_or(Kind::Value(value), Kind::Locked);
                    self.declare(name, kind);
                }
                Statement::Assign { name, .. } => self.assign(name),
                Statement::CompoundAssign {
                    target: Expression::Ident(name),
                    ..
                } => self.assign(name),
                Statement::Each {
                    variable,
                    index_variable,
                    ..
                } => {
                    self.declare(variable, Kind::Other);
                    if let Some(name) = index_variable {
                        self.declare(name, Kind::Other);
                    }
                }
                Statement::Pattern { name, params, .. } => {
                    self.declare(name, Kind::Other);
                    for p in params {
                        self.declare(p, Kind::Other);
                    }
                }
                Statement::Choose { arms, .. } => {
                    for p in arms.iter().flat_map(|a| a.inline_params.iter().flatten()) {
                        self.declare(p, Kind::Other);
                    }
                }
                Statement::StructDef {
                    name,
                    parent,
                    fields,
                    ..
                } => {
                    self.declare(name, Kind::Struct);
                    self.structs.insert(
                        &name.value,
                        StructInfo {
                            parent: parent.as_ref().map(|p| p.value.as_str()),
                            fields,
                            methods: Vec::new(),
                        },
                    );
                }
                Statement::EnumDef { name, variants, .. } => {
                    self.declare(name, Kind::Enum(variants));
                }
                Statement::Introduce {
                    path, selective, ..
                } => match selective {
                    Some(names) => {
                        for name in names {
                            self.declare(name, Kind::Imported(path));
                        }
                    }
                    None => {
                        if let Some(name) = path.segments.last() {
                            self.declare_name(name, Kind::Module(path));
                        }
                    }
                },
                Statement::Unpack { names, .. } => {
                    for name in names {
                        self.declare(name, Kind::Other);
                    }
                }
                _ => {}
            },
            Node::E(Expression::FunctionLiteral {
                parameters,
                contracts,
                ..
            }) => {
                if contracts.iter().any(|c| c.ensures) {
                    self.declare_name("result", Kind::Other);
                }
                for p in parameters {
                    // An omitted argument is `None`, whatever the annotation.
                    let kind = match &p.type_ann {
                        Some(ann) if !p.optional && p.default.is_none() => Kind::Locked(ann),
                        _ => Kind::Other,
                    };
                    self.declare(&p.ident, kind);
                }
            }
            Node::E(Expression::Guard { binding, .. }) => self.declare(binding, Kind::Other),
            Node::E(Expression::DivergeEach { variable, .. }) => {
                self.declare(variable, Kind::Other);
            }
            Node::E(_) => {}
        }
    }

    /// The meaning of `name`, when the program gives it exactly one.
    fn get(&self, name: &str) -> Option<Kind<'a>> {
        let b = self.bindings.get(name).filter(|b| b.declared == 1)?;
        (b.assigned == 0 || matches!(b.kind, Kind::Locked(_))).then_some(b.kind)
    }

    /// `name`'s layout, when it and all its parents are defined here.
    fn layout(&self, name: &str) -> Option<Layout<'a>> {
        let mut chain = Vec::new();
        let mut next = Some(name);
        while let Some(name) = next {
            if chain.len() > 64 || !matches!(self.get(name), Some(Kind::Struct)) {
                return None;
            }
            let info = self.structs.get(name)?;
            chain.push(info);
            next = info.parent;
        }
        let mut layout = Layout {
            fields: Vec::new(),
            methods: Vec::new(),
        };
        // Parents' fields come first; a child's method wins over its parent's.
        for info in chain.iter().rev() {
            for field in info.fields {
                if !layout
                    .fields
                    .iter()
                    .any(|f| f.name.value == field.name.value)
                {
                    layout.fields.push(field);
                }
            }
        }
        for info in chain {
            layout.methods.extend(info.methods.iter().copied());
        }
        Some(layout)
    }
}

/// A type as the annotation that names it: `INTEGER || NONE` is `int || None`.
fn spelled(ty: &str) -> String {
    ty.split(" || ")
        .map(|t| match t {
            "INTEGER" => "int".to_string(),
            "STRING" => "str".to_string(),
            "BOOLEAN" => "bool".to_string(),
            "NONE" => "None".to_string(),
            "ENUM" => "Enum".to_string(),
            "VALUE" => "Value".to_string(),
            "FLOAT" | "CHAR" | "ARRAY" | "BYTE" | "UINT" | "TUPLE" | "MAP" | "SET" | "GENERIC" => {
                t.to_lowercase()
            }
            other => other.replacen("ERROR", "Error", 1),
        })
        .collect::<Vec<_>>()
        .join(" || ")
}

const BASIC_TYPES: [&str; 12] = [
    "INTEGER", "STRING", "FLOAT", "CHAR", "BOOLEAN", "ARRAY", "BYTE", "UINT", "TUPLE", "MAP",
    "SET", "NONE",
];

/// Whether `x <target> := value` can work for some value of type `from`. The
/// declaration converts with `=` as well as with `:=`.
fn may_convert(from: &str, target: &str) -> bool {
    if target.contains(" || ") {
        return target.split(" || ").any(|t| may_convert(from, t));
    }
    match target {
        "INTEGER" => matches!(
            from,
            "INTEGER" | "FLOAT" | "STRING" | "BOOLEAN" | "BYTE" | "UINT" | "CHAR"
        ),
        "FLOAT" => matches!(
            from,
            "INTEGER" | "FLOAT" | "STRING" | "BOOLEAN" | "BYTE" | "UINT"
        ),
        "STRING" => from != "NONE",
        "CHAR" => matches!(from, "CHAR" | "INTEGER" | "STRING"),
        "BYTE" => matches!(from, "BYTE" | "INTEGER" | "UINT" | "CHAR" | "BOOLEAN"),
        "UINT" => matches!(
            from,
            "UINT" | "INTEGER" | "FLOAT" | "BYTE" | "STRING" | "BOOLEAN"
        ),
        "ARRAY" => matches!(from, "ARRAY" | "STRING"),
        "BOOLEAN" | "GENERIC" | "VALUE" => true,
        // Tuples, maps, sets, structs, enums and errors only accept their own.
        _ => from == target,
    }
}

/// Whether a struct field declared `expected` takes a value of type `actual`.
fn field_accepts(expected: &str, actual: &str) -> bool {
    let named = |t: &str| !is_builtin_type_name(t) && !t.starts_with("ERROR");
    type_matches(expected, actual)
        || actual == "INTEGER" && type_matches(expected, "FLOAT")
        || actual == "NONE" && expected.split(" || ").any(named)
}

/// Where `expr` starts.
fn start(expr: &Expression) -> Span {
    match expr {
        Expression::Ident(ident) => ident.token.span,
        Expression::Grouped(inner) => start(inner),
        Expression::Infix { left, .. }
        | Expression::Postfix { left, .. }
        | Expression::Index { left, .. }
        | Expression::Slice { left, .. }
        | Expression::DotAccess { left, .. } => start(left),
        Expression::Call { function, .. } => start(function),
        Expression::Int { token, .. }
        | Expression::Str { token, .. }
        | Expression::Float { token, .. }
        | Expression::Char { token, .. }
        | Expression::Boolean { token, .. }
        | Expression::NoneExpr { token }
        | Expression::Array { token, .. }
        | Expression::Prefix { token, .. }
        | Expression::FunctionLiteral { token, .. }
        | Expression::StructLiteral { token, .. }
        | Expression::EnumVariantConstruct { token, .. }
        | Expression::TupleLiteral { token, .. }
        | Expression::MapLiteral { token, .. }
        | Expression::Option { token, .. }
        | Expression::Guard { token, .. }
        | Expression::Log { token, .. }
        | Expression::ErrorConstruct { token, .. }
        | Expression::ValueConstruct { token, .. }
        | Expression::TypeWrap { token, .. }
        | Expression::Fail { token, .. }
        | Expression::Unless { token, .. }
        | Expression::StringInterp { token, .. }
        | Expression::Diverge { token, .. }
        | Expression::DivergeEach { token, .. }
        | Expression::Old { token, .. }
        | Expression::Converge { token, .. } => token.span,
    }
}

/// Points out the closest of `candidates` to `wanted`, or falls back to `help`.
pub(crate) fn suggest<'n>(
    d: Diagnostic,
    wanted: &str,
    span: Span,
    candidates: impl IntoIterator<Item = &'n str>,
    help: &str,
) -> Diagnostic {
    match nearest(wanted, candidates) {
        Some(name) => d.suggest(
            format!("did you mean `{name}`?"),
            vec![Edit {
                span,
                replacement: name.to_string(),
            }],
            Applicability::MaybeIncorrect,
        ),
        None => d.help(help),
    }
}

struct Checker<'a> {
    index: Index<'a>,
    modules: HashMap<&'a str, Index<'a>>,
    known: &'a HashSet<String>,
    out: Vec<Diagnostic>,
    /// Inside a form that catches errors, where failing may be the point.
    quiet: bool,
    /// The enclosing function's declared return type.
    returns: Option<&'a TypeAnnotation>,
    /// The struct whose `includes` block this is.
    owner: Option<&'a str>,
}

impl<'a> Checker<'a> {
    fn report(&mut self, d: Diagnostic) {
        if !self.quiet {
            self.out.push(d);
        }
    }

    /// What a bare `name` means here. In a method it may be a field or another
    /// method of the struct instead.
    fn lookup(&self, name: &str) -> Option<Kind<'a>> {
        if let Some(owner) = self.owner
            && self.index.layout(owner)?.names().any(|n| n == name)
        {
            return None;
        }
        self.index.get(name)
    }

    fn module(&self, path: &ModulePath) -> Option<&Index<'a>> {
        self.modules.get(path.import_path().as_str())
    }

    /// The runtime name of the type an annotation pins down exactly.
    fn exact(&self, ann: &TypeAnnotation) -> Option<String> {
        let name = ann.type_name();
        let basic = BASIC_TYPES.contains(&name.as_str());
        let local = matches!(ann, TypeAnnotation::Struct(_)) && self.index.layout(&name).is_some();
        (basic || local).then_some(name)
    }

    /// The type of `expr`, when it can only have one.
    fn ty(&self, expr: &Expression, depth: usize) -> Option<String> {
        if depth > 16 {
            return None;
        }
        let next = depth + 1;
        let name = match expr {
            Expression::Int { .. } => "INTEGER",
            Expression::Float { .. } => "FLOAT",
            Expression::Str { .. } | Expression::StringInterp { .. } => "STRING",
            Expression::Char { .. } => "CHAR",
            Expression::Boolean { .. } => "BOOLEAN",
            Expression::NoneExpr { .. } => "NONE",
            Expression::Array { .. } => "ARRAY",
            Expression::TupleLiteral { .. } => "TUPLE",
            Expression::MapLiteral { .. } => "MAP",
            Expression::Grouped(inner) | Expression::Old { value: inner, .. } => {
                return self.ty(inner, next);
            }
            Expression::Prefix {
                operator, right, ..
            } if operator == "-" => {
                return self
                    .ty(right, next)
                    .filter(|t| t == "INTEGER" || t == "FLOAT");
            }
            Expression::Infix {
                left,
                operator,
                right,
                ..
            } => {
                let (l, r) = (self.ty(left, next)?, self.ty(right, next)?);
                let same = l == r;
                return match operator.as_str() {
                    "+" | "-" | "*" if same && (l == "INTEGER" || l == "FLOAT") => Some(l),
                    "+" if same && l == "STRING" => Some(l),
                    _ => None,
                };
            }
            Expression::Ident(name) => {
                return match self.lookup(&name.value)? {
                    Kind::Locked(TypeAnnotation::NoneType) => None,
                    Kind::Locked(ann) => self.exact(ann),
                    Kind::Value(value) => self.ty(value, next),
                    _ => None,
                };
            }
            Expression::StructLiteral { struct_name, .. } => {
                self.index.layout(struct_name)?;
                struct_name
            }
            Expression::Call { function, .. } => {
                let Expression::Ident(name) = &**function else {
                    return None;
                };
                return match self.lookup(&name.value)? {
                    Kind::Struct if self.index.layout(&name.value).is_some() => {
                        Some(name.value.clone())
                    }
                    Kind::Function(sig) => self.exact(sig.returns?),
                    _ => None,
                };
            }
            _ => return None,
        };
        Some(name.to_string())
    }

    fn node(&mut self, node: Node<'a>) {
        match node {
            Node::S(stmt) => self.stmt(stmt),
            Node::E(expr) => self.expr(expr),
        }
    }

    fn descend(&mut self, node: Node<'a>) {
        for child in children(node) {
            self.node(child);
        }
    }

    fn mismatch(&mut self, value: &Expression, message: String, expected: &str, actual: &str) {
        self.report(
            Diagnostic::error(codes::TYPE_MISMATCH, start(value), message).label(format!(
                "expected <{}>, got <{}>",
                spelled(expected),
                spelled(actual)
            )),
        );
    }

    fn stmt(&mut self, stmt: &'a Statement) {
        match stmt {
            Statement::TypedLet {
                name,
                type_ann,
                value,
                ..
            } => self.typed_let(name, type_ann, value),
            Statement::Lock {
                name,
                type_ann: Some(ann),
                value,
                ..
            } => self.typed_let(name, ann, value),
            Statement::Assign { name, value } => {
                if let Some(Kind::Locked(ann)) = self.lookup(&name.value)
                    && !matches!(ann, TypeAnnotation::NoneType)
                    && let Some(actual) = self.ty(value, 0)
                    && !type_matches(&ann.type_name(), &actual)
                {
                    let message = format!("`{}` cannot hold this value", name.value);
                    self.mismatch(value, message, &ann.type_name(), &actual);
                }
            }
            Statement::Give { value, .. } => self.returned(value),
            Statement::DotAssign {
                object,
                field,
                value,
                ..
            } => {
                if let Some(owner) = self.member(object, field, false)
                    && let Some(f) = owner.fields.iter().find(|f| f.name.value == field.value)
                {
                    self.field_value(f, value);
                }
            }
            Statement::IncludesDef { struct_name, .. } => {
                let outer = self.owner.replace(&struct_name.value);
                self.descend(Node::S(stmt));
                self.owner = outer;
                return;
            }
            Statement::Introduce {
                path,
                selective: Some(names),
                ..
            } => {
                for name in names {
                    self.module_member(path, name);
                }
            }
            _ => {}
        }
        self.descend(Node::S(stmt));
    }

    fn typed_let(&mut self, name: &Identifier, ann: &TypeAnnotation, value: &Expression) {
        // `<None>` is not enforced on a declaration.
        if matches!(ann, TypeAnnotation::NoneType) {
            return;
        }
        let expected = ann.type_name();
        let Some(actual) = self.ty(value, 0) else {
            return;
        };
        let ok = if let (Expression::Str { value, .. }, "INTEGER" | "FLOAT") =
            (value, expected.as_str())
        {
            if expected == "INTEGER" {
                value.parse::<i64>().is_ok()
            } else {
                value.parse::<f64>().is_ok()
            }
        } else {
            may_convert(&actual, &expected)
        };
        if !ok {
            let message = format!("`{}` cannot hold this value", name.value);
            self.mismatch(value, message, &expected, &actual);
        }
    }

    fn returned(&mut self, value: &Expression) {
        if let Some(ann) = self.returns
            && let Some(actual) = self.ty(value, 0)
            && !type_matches(&ann.type_name(), &actual)
        {
            let message = "this does not match the function's return type".to_string();
            self.mismatch(value, message, &ann.type_name(), &actual);
        }
    }

    fn field_value(&mut self, field: &StructField, value: &Expression) {
        let expected = field.type_ann.type_name();
        if let Some(actual) = self.ty(value, 0)
            && !field_accepts(&expected, &actual)
        {
            let message = format!("field `{}` cannot hold this value", field.name.value);
            self.mismatch(value, message, &expected, &actual);
        }
    }

    fn expr(&mut self, expr: &'a Expression) {
        match expr {
            Expression::Guard {
                value, fallback, ..
            } => {
                let outer = std::mem::replace(&mut self.quiet, true);
                self.expr(value);
                self.quiet = outer;
                self.expr(fallback);
                return;
            }
            Expression::TypeWrap { value, .. } => {
                let outer = std::mem::replace(&mut self.quiet, true);
                self.expr(value);
                self.quiet = outer;
                return;
            }
            Expression::FunctionLiteral {
                return_type, body, ..
            } => {
                // A function runs later, outside any form that wraps it here.
                let outer = std::mem::replace(&mut self.returns, return_type.as_ref());
                let quiet = std::mem::replace(&mut self.quiet, false);
                if let Some(Statement::Expr(last)) = body.last() {
                    self.returned(last);
                }
                self.descend(Node::E(expr));
                self.returns = outer;
                self.quiet = quiet;
                return;
            }
            Expression::Diverge { .. } | Expression::DivergeEach { .. } => {
                let outer = self.returns.take();
                self.descend(Node::E(expr));
                self.returns = outer;
                return;
            }
            Expression::Call {
                function,
                args,
                named_args,
                ..
            } => {
                self.call(function, args, named_args);
                // The callee's member was looked up as part of the call.
                if let Expression::DotAccess { left, .. } = &**function {
                    self.expr(left);
                } else {
                    self.expr(function);
                }
                for arg in args.iter().chain(named_args.iter().map(|(_, v)| v)) {
                    self.expr(arg);
                }
                return;
            }
            Expression::DotAccess { left, field, .. } => {
                self.member(left, field, false);
            }
            Expression::StructLiteral {
                token,
                struct_name,
                field_values,
            } => {
                if let Some(layout) = self.index.layout(struct_name) {
                    self.struct_literal(struct_name, &layout, token.span, field_values);
                }
            }
            _ => {}
        }
        self.descend(Node::E(expr));
    }

    /// Reports `left.field` when `left` has no such member. Returns the layout
    /// of the struct `left` is, if that is what it is.
    fn member(
        &mut self,
        left: &Expression,
        field: &Identifier,
        called: bool,
    ) -> Option<Layout<'a>> {
        let span = field.token.span;
        let wanted = field.value.as_str();
        if let Expression::Ident(name) = left {
            if name.value == "self" {
                // `self` may be a child struct with more members, so this is
                // only a warning, and nothing when a child is in sight.
                let owner = self.owner?;
                let layout = self.index.layout(owner)?;
                let has_child = self.index.structs.values().any(|s| s.parent == Some(owner));
                if !has_child && !layout.names().any(|n| n == wanted) {
                    let message = format!("`{owner}` has no field or method `{wanted}`");
                    let d = Diagnostic::warning(codes::UNKNOWN_MEMBER, span, message);
                    let help = "check the struct definition for its fields and methods";
                    self.report(suggest(d, wanted, span, layout.names(), help));
                }
                return Some(layout);
            }
            match self.lookup(&name.value) {
                Some(Kind::Module(path)) => {
                    self.module_member(path, field);
                    return None;
                }
                Some(Kind::Enum(variants)) => {
                    let names = || variants.iter().map(|v| v.name.value.as_str());
                    if !names().any(|n| n == wanted) {
                        let message = format!("enum `{}` has no variant `{wanted}`", name.value);
                        let d = Diagnostic::error(codes::UNKNOWN_MEMBER, span, message);
                        let help = "check the enum definition for its variants";
                        self.report(suggest(d, wanted, span, names(), help));
                    }
                    return None;
                }
                _ => {}
            }
        }
        let ty = self.ty(left, 0)?;
        if called && (ty == "ARRAY" || ty == "STRING") {
            // `value.f()` calls the builtin or function named `f`.
            let exists = self.known.contains(&format!("__{wanted}"))
                || self.known.contains(wanted)
                || self.index.bindings.contains_key(wanted);
            if !exists {
                let message = format!("<{}> has no method `{wanted}`", spelled(&ty));
                let d = Diagnostic::error(codes::UNKNOWN_MEMBER, span, message);
                let names = self
                    .known
                    .iter()
                    .map(|n| n.strip_prefix("__").unwrap_or(n.as_str()));
                let help = "see `oxigen doc array` and `oxigen doc strings`";
                let d = suggest(d, wanted, span, names, help);
                self.report(d);
            }
            return None;
        }
        let layout = self.index.layout(&ty)?;
        if !layout.names().any(|n| n == wanted) {
            let message = format!("`{ty}` has no field or method `{wanted}`");
            let d = Diagnostic::error(codes::UNKNOWN_MEMBER, span, message);
            let help = "check the struct definition for its fields and methods";
            self.report(suggest(d, wanted, span, layout.names(), help));
        }
        Some(layout)
    }

    fn module_member(&mut self, path: &ModulePath, member: &Identifier) {
        let wanted = member.value.as_str();
        let Some(module) = self.module(path) else {
            return;
        };
        let span = member.token.span;
        let label = path.segments.last().map_or("", String::as_str);
        let hidden = module.hidden.iter().any(|h| h == wanted);
        if !hidden && (module.bindings.contains_key(wanted) || self.known.contains(wanted)) {
            return;
        }
        let d = if hidden {
            let message = format!("`{wanted}` is hidden inside module `{label}`");
            Diagnostic::error(codes::UNKNOWN_MEMBER, span, message)
                .help("it is declared `hide`; use something the module exposes")
        } else {
            let names = module
                .bindings
                .keys()
                .copied()
                .filter(|n| !module.hidden.iter().any(|h| h == n));
            let message = format!("module `{label}` has no member `{wanted}`");
            let d = Diagnostic::error(codes::UNKNOWN_MEMBER, span, message);
            let help = format!("run `oxigen doc {label}` or read the module for what it offers");
            suggest(d, wanted, span, names, &help)
        };
        self.report(d);
    }

    fn call(
        &mut self,
        function: &'a Expression,
        args: &'a [Expression],
        named: &'a [(String, Expression)],
    ) {
        match function {
            Expression::Ident(name) => match self.lookup(&name.value) {
                Some(Kind::Function(sig)) => {
                    self.arguments(&name.value, sig, true, name.token.span, args, named);
                }
                Some(Kind::Imported(path)) => {
                    if let Some(sig) = self.module_function(path, &name.value) {
                        self.arguments(&name.value, sig, false, name.token.span, args, named);
                    }
                }
                Some(Kind::Struct) => {
                    if let Some(layout) = self.index.layout(&name.value) {
                        self.construct(&name.value, &layout, name.token.span, args, named);
                    }
                }
                _ => {}
            },
            Expression::DotAccess { left, field, .. } => {
                let layout = self.member(left, field, true);
                if let Some(layout) = layout {
                    let is_field = layout.fields.iter().any(|f| f.name.value == field.value);
                    let method = layout.methods.iter().find(|(n, _)| *n == field.value);
                    // An overridden method may take different arguments.
                    let on_self = matches!(&**left, Expression::Ident(n) if n.value == "self");
                    if let Some((_, sig)) = method
                        && !is_field
                        && !on_self
                    {
                        self.arguments(&field.value, *sig, true, field.token.span, args, named);
                    }
                } else if let Expression::Ident(name) = &**left
                    && let Some(Kind::Module(path)) = self.lookup(&name.value)
                    && let Some(sig) = self.module_function(path, &field.value)
                {
                    self.arguments(&field.value, sig, false, field.token.span, args, named);
                }
            }
            _ => {}
        }
    }

    fn module_function(&self, path: &ModulePath, name: &str) -> Option<Signature<'a>> {
        match self.module(path)?.get(name)? {
            Kind::Function(sig) => Some(sig),
            _ => None,
        }
    }

    /// Checks a call against `sig`; `here` says the function is in this file.
    fn arguments(
        &mut self,
        name: &str,
        sig: Signature<'a>,
        here: bool,
        span: Span,
        args: &'a [Expression],
        named: &'a [(String, Expression)],
    ) {
        let defined = |d: Diagnostic| {
            if here {
                d.secondary(sig.span, "defined here")
            } else {
                d
            }
        };
        let count = |message: String, help: String| {
            defined(Diagnostic::error(
                codes::WRONG_ARGUMENT_COUNT,
                span,
                message,
            ))
            .help(help)
        };
        let plural = |n: usize| if n == 1 { "argument" } else { "arguments" };
        let max = sig.params.len();
        if args.len() > max {
            let message = format!(
                "`{name}` takes at most {max} {} but {} were given",
                plural(max),
                args.len()
            );
            let extra = args.len() - max;
            self.report(count(
                message,
                format!("remove the extra {}", plural(extra)),
            ));
            return;
        }
        let mut given: Vec<Option<&Expression>> = args.iter().map(Some).collect();
        given.resize(max, None);
        for (arg, value) in named {
            let Some(i) = sig.params.iter().position(|p| p.ident.value == *arg) else {
                let names = sig.params.iter().map(|p| p.ident.value.as_str());
                let help = match nearest(arg, names) {
                    Some(close) => format!("did you mean `{close}`?"),
                    None => "check the function's parameter names".to_string(),
                };
                self.report(count(format!("`{name}` has no parameter `{arg}`"), help));
                return;
            };
            if given[i].is_some() {
                let message = format!("argument `{arg}` is given more than once");
                self.report(count(message, "pass it by position or by name".to_string()));
                return;
            }
            given[i] = Some(value);
        }
        let missing: Vec<String> = sig
            .params
            .iter()
            .zip(&given)
            .filter(|(p, g)| g.is_none() && !p.optional && p.default.is_none())
            .map(|(p, _)| match &p.type_ann {
                Some(ann) => format!("`{} <{}>`", p.ident.value, spelled(&ann.type_name())),
                None => format!("`{}`", p.ident.value),
            })
            .collect();
        if !missing.is_empty() {
            let message = format!(
                "this call to `{name}` is missing {} {}",
                plural(missing.len()),
                missing.join(", ")
            );
            self.report(count(message, "add what is missing".to_string()));
            return;
        }

        let mut wrong: Vec<(usize, &Expression, String, String)> = Vec::new();
        for (i, (param, value)) in sig.params.iter().zip(&given).enumerate() {
            let (Some(ann), Some(value)) = (&param.type_ann, value) else {
                continue;
            };
            let expected = ann.type_name();
            let Some(actual) = self.ty(value, 0) else {
                continue;
            };
            let omitted = actual == "NONE" && (param.optional || param.default.is_some());
            if !omitted && !type_matches(&expected, &actual) {
                wrong.push((i, value, expected, actual));
            }
        }
        if let [(a, value, want_a, got_a), (b, _, want_b, got_b)] = wrong.as_slice()
            && type_matches(want_a, got_b)
            && type_matches(want_b, got_a)
        {
            let (a, b) = (&sig.params[*a].ident.value, &sig.params[*b].ident.value);
            let message = format!("arguments `{a}` and `{b}` of `{name}` are swapped");
            let d = Diagnostic::error(codes::TYPE_MISMATCH, start(value), message);
            self.report(defined(d).help("swap the two arguments"));
            return;
        }
        for (i, value, expected, actual) in wrong {
            let param = &sig.params[i].ident.value;
            let message = format!("argument `{param}` of `{name}` has the wrong type");
            let d = Diagnostic::error(codes::TYPE_MISMATCH, start(value), message).label(format!(
                "expected <{}>, got <{}>",
                spelled(&expected),
                spelled(&actual)
            ));
            self.report(defined(d));
        }
    }

    /// `Point(1, 2)`: fields in order, then by name.
    fn construct(
        &mut self,
        name: &str,
        layout: &Layout<'a>,
        span: Span,
        args: &'a [Expression],
        named: &'a [(String, Expression)],
    ) {
        if args.len() > layout.fields.len() {
            let message = format!(
                "`{name}` has {} fields but {} values were given",
                layout.fields.len(),
                args.len()
            );
            self.report(
                Diagnostic::error(codes::STRUCT_MISSING_FIELDS, span, message)
                    .help("remove the extra values"),
            );
            return;
        }
        let mut given: Vec<Option<&Expression>> = args.iter().map(Some).collect();
        given.resize(layout.fields.len(), None);
        for (slot, field) in given.iter_mut().zip(&layout.fields) {
            if slot.is_none() {
                *slot = named
                    .iter()
                    .find(|(n, _)| *n == field.name.value)
                    .map(|(_, v)| v);
            }
        }
        self.fields(name, layout, span, &given, args.len() + named.len());
    }

    fn struct_literal(
        &mut self,
        name: &str,
        layout: &Layout<'a>,
        span: Span,
        values: &'a [(String, Expression)],
    ) {
        for (field, value) in values {
            if !layout.fields.iter().any(|f| f.name.value == *field) {
                let names = layout.fields.iter().map(|f| f.name.value.as_str());
                let help = match nearest(field, names) {
                    Some(close) => format!("did you mean `{close}`?"),
                    None => "check the struct definition for its fields".to_string(),
                };
                let message = format!("`{name}` has no field `{field}`");
                self.report(
                    Diagnostic::error(codes::UNKNOWN_MEMBER, start(value), message).help(help),
                );
                return;
            }
        }
        let given: Vec<Option<&Expression>> = layout
            .fields
            .iter()
            .map(|f| {
                let hit = values.iter().rev().find(|(n, _)| *n == f.name.value);
                hit.map(|(_, v)| v)
            })
            .collect();
        self.fields(name, layout, span, &given, values.len());
    }

    fn fields(
        &mut self,
        name: &str,
        layout: &Layout<'a>,
        span: Span,
        given: &[Option<&Expression>],
        supplied: usize,
    ) {
        let missing: Vec<String> = layout
            .fields
            .iter()
            .zip(given)
            .filter(|(f, g)| g.is_none() && !type_matches(&f.type_ann.type_name(), "NONE"))
            .map(|(f, _)| format!("`{}`", f.name.value))
            .collect();
        if supplied > 0 && !missing.is_empty() {
            let message = format!("`{name}` is missing {}", missing.join(", "));
            self.report(
                Diagnostic::error(codes::STRUCT_MISSING_FIELDS, span, message)
                    .help("give every field a value, or none at all for zero values"),
            );
            return;
        }
        for (field, value) in layout.fields.iter().zip(given) {
            if let Some(value) = value {
                self.field_value(field, value);
            }
        }
    }
}
