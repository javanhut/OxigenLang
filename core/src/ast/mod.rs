use crate::token::Token;

#[derive(Debug, Clone, PartialEq)]
pub enum TypeAnnotation {
    Int,
    Str,
    Float,
    Char,
    Bool,
    Array,
    Byte,
    Uint,
    Tuple,
    Map,
    Set,
    Generic,
    NoneType,
    ErrorType(Option<String>),
    ValueType,
    Union(Vec<TypeAnnotation>),
    Struct(String),
    /// `<shapes.Pt>`: a struct or enum named through its module. Types are
    /// checked by name, so it checks as `Pt`; the module is used to build the
    /// zero value of `p <shapes.Pt>`.
    Qualified {
        module: String,
        name: String,
    },
    EnumGeneric,
}

impl TypeAnnotation {
    #[allow(clippy::should_implement_trait)]
    pub fn from_str(s: &str) -> Option<TypeAnnotation> {
        match s {
            "int" => Some(TypeAnnotation::Int),
            "str" => Some(TypeAnnotation::Str),
            "float" => Some(TypeAnnotation::Float),
            "char" => Some(TypeAnnotation::Char),
            "bool" => Some(TypeAnnotation::Bool),
            "array" => Some(TypeAnnotation::Array),
            "byte" => Some(TypeAnnotation::Byte),
            "uint" => Some(TypeAnnotation::Uint),
            "tuple" => Some(TypeAnnotation::Tuple),
            "map" => Some(TypeAnnotation::Map),
            "set" => Some(TypeAnnotation::Set),
            "generic" => Some(TypeAnnotation::Generic),
            "None" => Some(TypeAnnotation::NoneType),
            "Error" => Some(TypeAnnotation::ErrorType(None)),
            "Value" => Some(TypeAnnotation::ValueType),
            "Enum" => Some(TypeAnnotation::EnumGeneric),
            _ => None,
        }
    }

    pub fn from_str_or_struct(s: &str) -> TypeAnnotation {
        match Self::from_str(s) {
            Some(ta) => ta,
            None => TypeAnnotation::Struct(s.to_string()),
        }
    }

    pub fn type_name(&self) -> String {
        match self {
            TypeAnnotation::Int => "INTEGER".to_string(),
            TypeAnnotation::Str => "STRING".to_string(),
            TypeAnnotation::Float => "FLOAT".to_string(),
            TypeAnnotation::Char => "CHAR".to_string(),
            TypeAnnotation::Bool => "BOOLEAN".to_string(),
            TypeAnnotation::Array => "ARRAY".to_string(),
            TypeAnnotation::Byte => "BYTE".to_string(),
            TypeAnnotation::Uint => "UINT".to_string(),
            TypeAnnotation::Tuple => "TUPLE".to_string(),
            TypeAnnotation::Map => "MAP".to_string(),
            TypeAnnotation::Set => "SET".to_string(),
            TypeAnnotation::Generic => "GENERIC".to_string(),
            TypeAnnotation::NoneType => "NONE".to_string(),
            TypeAnnotation::ErrorType(tag) => match tag {
                Some(tag) => format!("ERROR<{}>", tag),
                None => "ERROR".to_string(),
            },
            TypeAnnotation::ValueType => "VALUE".to_string(),
            TypeAnnotation::Union(types) => types
                .iter()
                .map(|t| t.type_name())
                .collect::<Vec<_>>()
                .join(" || "),
            TypeAnnotation::Struct(name) => name.clone(),
            TypeAnnotation::Qualified { name, .. } => name.clone(),
            TypeAnnotation::EnumGeneric => "ENUM".to_string(),
        }
    }
}

#[derive(Debug, Clone, PartialEq)]
pub struct Program {
    pub statements: Vec<Statement>,
    /// Top-level names declared with `hide`. The compiler copies this onto the
    /// script `Function`, and `import_module` turns it into the module's private
    /// set.
    pub hidden: Vec<String>,
}

#[derive(Debug, Clone, PartialEq)]
pub enum Statement {
    Let {
        name: Identifier,
        value: Expression,
    },
    Expr(Expression),
    Each {
        token: Token,
        /// The element binding — always the value, in both the one- and
        /// two-name forms.
        variable: Identifier,
        /// Present for `each k, v in coll`: the leading name, bound to the
        /// map key or the sequence index. `None` is the plain `each v in coll`.
        index_variable: Option<Identifier>,
        iterable: Expression,
        body: Vec<Statement>,
    },
    Repeat {
        token: Token,
        condition: Expression,
        body: Vec<Statement>,
    },
    Pattern {
        token: Token,
        name: Identifier,
        params: Vec<Identifier>,
        condition: Expression,
    },
    Choose {
        token: Token,
        subject: Expression,
        arms: Vec<ChooseArm>,
    },
    If {
        token: Token,
        condition: Expression,
        consequence: Vec<Statement>,
        alternative: Option<Vec<Statement>>,
    },
    /// `skip` / `stop` carry their keyword token for the span.
    Skip {
        token: Token,
    },
    Stop {
        token: Token,
    },
    Give {
        token: Token,
        value: Expression,
    },
    TypedLet {
        name: Identifier,
        type_ann: TypeAnnotation,
        value: Expression,
        walrus: bool,
    },
    TypedDeclare {
        name: Identifier,
        type_ann: TypeAnnotation,
    },
    Assign {
        name: Identifier,
        value: Expression,
    },
    StructDef {
        token: Token,
        name: Identifier,
        parent: Option<Identifier>,
        fields: Vec<StructField>,
    },
    EnumDef {
        token: Token,
        name: Identifier,
        variants: Vec<EnumVariant>,
    },
    IncludesDef {
        token: Token,
        struct_name: Identifier,
        methods: Vec<(Identifier, Expression)>,
    },
    DotAssign {
        token: Token,
        object: Expression,
        field: Identifier,
        value: Expression,
    },
    Introduce {
        token: Token,
        path: ModulePath,
        selective: Option<Vec<Identifier>>,
    },
    Unpack {
        names: Vec<Identifier>,
        value: Expression,
        values: Option<Vec<Expression>>,
        reassign: bool,
    },
    IndexAssign {
        token: Token,
        object: Expression,
        index: Expression,
        value: Expression,
    },
    /// `lock name = value` / `lock name <type> = value`: a binding that can
    /// never change, to a deep read-only copy of `value`.
    Lock {
        token: Token,
        name: Identifier,
        type_ann: Option<TypeAnnotation>,
        value: Expression,
    },
    /// `target += value` (also `-=`, `*=`, `/=`). `target` is a variable, an
    /// index or a field; `operator` is the arithmetic operator (`+`, `-`, ...)
    /// and `token` the compound operator token.
    CompoundAssign {
        token: Token,
        target: Expression,
        operator: String,
        value: Expression,
    },
    Main {
        token: Token,
        body: Vec<Statement>,
    },
    Test {
        token: Token,
        name: Expression,
        body: Vec<Statement>,
    },
}

#[derive(Debug, Clone, PartialEq)]
pub struct ModulePath {
    pub segments: Vec<String>,
    pub is_relative: bool,
    pub parent_levels: usize,
}

impl ModulePath {
    /// The path as the VM resolves it: `strings`, `./shapes`, `../lib/x`.
    pub fn import_path(&self) -> String {
        let prefix = match (self.is_relative, self.parent_levels) {
            (false, _) => String::new(),
            (true, 0) => "./".to_string(),
            (true, levels) => "../".repeat(levels),
        };
        prefix + &self.segments.join("/")
    }
}

#[derive(Debug, Clone, PartialEq)]
pub struct OptionArm {
    pub condition: Expression,
    pub body: Vec<Statement>,
}

#[derive(Debug, Clone, PartialEq)]
pub struct ChooseArm {
    pub pattern_name: String,
    pub inline_params: Option<Vec<Identifier>>,
    pub inline_condition: Option<Expression>,
    pub body: Vec<Statement>,
}

#[derive(Debug, Clone, PartialEq)]
pub struct StructField {
    pub name: Identifier,
    pub type_ann: TypeAnnotation,
    pub hidden: bool,
}

#[derive(Debug, Clone, PartialEq)]
pub struct EnumVariant {
    pub name: Identifier,
    pub kind: VariantKind,
}

#[derive(Debug, Clone, PartialEq)]
pub enum VariantKind {
    Unit(Option<Expression>),
    Tuple(Vec<(Identifier, TypeAnnotation)>),
    Struct(Vec<StructField>),
}

#[derive(Debug, Clone, PartialEq)]
pub enum EnumConstructKind {
    Tuple(Vec<Expression>),
    Struct(Vec<(String, Expression)>),
}

#[derive(Debug, Clone, PartialEq)]
pub struct TypedParam {
    pub ident: Identifier,
    pub type_ann: Option<TypeAnnotation>,
    pub default: Option<Expression>,
    pub optional: bool,
}

/// `requires <condition>` or `ensures <condition>` after a function's
/// signature. An `ensures` condition may read the returned value as `result`.
#[derive(Debug, Clone, PartialEq)]
pub struct Contract {
    pub token: Token,
    pub ensures: bool,
    pub condition: Expression,
    /// The condition as written, for the error message.
    pub text: String,
    /// The `old(...)` values the condition reads, evaluated on entry.
    pub old_values: Vec<OldValue>,
}

/// The value of an `old(...)` in an `ensures` condition.
#[derive(Debug, Clone, PartialEq)]
pub struct OldValue {
    /// Matches the `Expression::Old` that reads it. Unique within a program.
    pub id: usize,
    pub value: Expression,
}

#[derive(Debug, Clone, PartialEq)]
pub struct Identifier {
    pub token: Token,
    pub value: String,
}

#[derive(Debug, Clone, PartialEq)]
pub enum Expression {
    Ident(Identifier),
    Int {
        token: Token,
        value: i64,
    },
    Str {
        token: Token,
        value: String,
    },
    Float {
        token: Token,
        value: f64,
    },
    Char {
        token: Token,
        value: char,
    },
    Boolean {
        token: Token,
        value: bool,
    },
    NoneExpr {
        token: Token,
    },
    Array {
        token: Token,
        elements: Vec<Expression>,
    },

    Prefix {
        token: Token,
        operator: String,
        right: Box<Expression>,
    },

    Infix {
        token: Token,
        left: Box<Expression>,
        operator: String,
        right: Box<Expression>,
    },

    Postfix {
        token: Token,
        left: Box<Expression>,
        operator: String,
    },

    Call {
        token: Token,
        function: Box<Expression>,
        args: Vec<Expression>,
        named_args: Vec<(String, Expression)>,
    },

    Index {
        token: Token,
        left: Box<Expression>,
        index: Box<Expression>,
    },

    Grouped(Box<Expression>),

    FunctionLiteral {
        token: Token,
        parameters: Vec<TypedParam>,
        /// `fun area(w <int>, h <int>) <int> { ... }`: the declared return
        /// type, checked against every value the function returns.
        return_type: Option<TypeAnnotation>,
        contracts: Vec<Contract>,
        body: Vec<Statement>,
    },
    StructLiteral {
        token: Token,
        struct_name: String,
        field_values: Vec<(String, Expression)>,
    },
    EnumVariantConstruct {
        token: Token,
        enum_name: String,
        variant_name: String,
        kind: EnumConstructKind,
    },
    DotAccess {
        token: Token,
        left: Box<Expression>,
        field: Identifier,
    },
    Slice {
        token: Token,
        left: Box<Expression>,
        start: Option<Box<Expression>>,
        end: Option<Box<Expression>>,
    },
    TupleLiteral {
        token: Token,
        elements: Vec<Expression>,
    },
    MapLiteral {
        token: Token,
        entries: Vec<(Expression, Expression)>,
    },
    Option {
        token: Token,
        arms: Vec<OptionArm>,
        default: Option<Vec<Statement>>,
        error_default: Option<Vec<Statement>>,
    },
    Guard {
        token: Token,
        value: Box<Expression>,
        binding: Identifier,
        error_tag: Option<String>,
        fallback: Box<Expression>,
    },
    Log {
        token: Token,
        tag: Option<String>,
        sub_tag: Option<String>,
        message: Option<Box<Expression>>,
    },
    ErrorConstruct {
        token: Token,
        tag: Option<String>,
        value: Box<Expression>,
    },
    ValueConstruct {
        token: Token,
        value: Box<Expression>,
    },
    TypeWrap {
        token: Token,
        target: TypeAnnotation,
        value: Box<Expression>,
    },
    Fail {
        token: Token,
        value: Box<Expression>,
    },
    Unless {
        token: Token,
        consequence: Box<Expression>,
        condition: Box<Expression>,
        alternative: Box<Expression>,
    },
    StringInterp {
        token: Token,
        parts: Vec<StringInterpPart>,
    },

    Diverge {
        token: Token,
        body: Vec<Statement>,
    },
    DivergeEach {
        token: Token,
        variable: Identifier,
        iterable: Box<Expression>,
        body: Vec<Statement>,
    },
    Converge {
        token: Token,
        task: Box<Expression>,
        timeout: Option<Box<Expression>>,
    },
    /// `old(value)` in an `ensures` condition: what `value` was on entry.
    Old {
        token: Token,
        id: usize,
        value: Box<Expression>,
    },
}

#[derive(Debug, Clone, PartialEq)]
pub enum StringInterpPart {
    Literal(String),
    Expr(Expression),
}

fn syn_ident(tok: &Token, name: &str) -> Expression {
    Expression::Ident(Identifier {
        token: tok.clone(),
        value: name.to_string(),
    })
}

fn syn_call(tok: &Token, name: &str, args: Vec<Expression>) -> Expression {
    Expression::Call {
        token: tok.clone(),
        function: Box::new(syn_ident(tok, name)),
        args,
        named_args: Vec::new(),
    }
}

fn syn_thunk(tok: &Token, body: Vec<Statement>) -> Expression {
    Expression::FunctionLiteral {
        token: tok.clone(),
        parameters: Vec::new(),
        return_type: None,
        contracts: Vec::new(),
        body,
    }
}

pub fn desugar_diverge(tok: &Token, body: &[Statement]) -> Expression {
    syn_call(tok, "__spawn", vec![syn_thunk(tok, body.to_vec())])
}

pub fn desugar_diverge_each(
    tok: &Token,
    variable: &Identifier,
    iterable: &Expression,
    body: &[Statement],
) -> Expression {
    let empty_arr = || Expression::Array {
        token: tok.clone(),
        elements: Vec::new(),
    };
    let id = |n: &str| Identifier {
        token: tok.clone(),
        value: n.to_string(),
    };

    let spawn_call = syn_call(tok, "__spawn", vec![syn_thunk(tok, body.to_vec())]);
    let spawn_loop = Statement::Each {
        token: tok.clone(),
        variable: variable.clone(),
        index_variable: None,
        iterable: iterable.clone(),
        body: vec![Statement::Expr(syn_call(
            tok,
            "push",
            vec![syn_ident(tok, "__dv_hs"), spawn_call],
        ))],
    };

    let join_call = syn_call(tok, "__join_task", vec![syn_ident(tok, "__dv_h")]);
    let join_loop = Statement::Each {
        token: tok.clone(),
        variable: id("__dv_h"),
        index_variable: None,
        iterable: syn_ident(tok, "__dv_hs"),
        body: vec![Statement::Expr(syn_call(
            tok,
            "push",
            vec![syn_ident(tok, "__dv_rs"), join_call],
        ))],
    };

    let lowered_body = vec![
        Statement::Let {
            name: id("__dv_hs"),
            value: empty_arr(),
        },
        spawn_loop,
        Statement::Let {
            name: id("__dv_rs"),
            value: empty_arr(),
        },
        join_loop,
        Statement::Expr(syn_ident(tok, "__dv_rs")),
    ];
    Expression::Call {
        token: tok.clone(),
        function: Box::new(syn_thunk(tok, lowered_body)),
        args: Vec::new(),
        named_args: Vec::new(),
    }
}

pub fn desugar_converge(
    tok: &Token,
    task: &Expression,
    timeout: Option<&Expression>,
) -> Expression {
    let mut args = vec![task.clone()];
    if let Some(ms) = timeout {
        args.push(ms.clone());
    }
    syn_call(tok, "__join_task", args)
}
