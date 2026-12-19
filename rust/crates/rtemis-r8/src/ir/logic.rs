//! Expressions of the rule dialect, held in the IR.
//!
//! A rule's invariant and condition and a computed field's expression are
//! JSONLogic expressions in the strict dialect of
//! `rtemis-schema`, extended by R8's intrinsics. The IR holds each as a typed
//! syntax tree, [`Logic`], whose serde implementations read and write the
//! JSONLogic encoding: an expression reads back to the text it was read from.
//!
//! A path to a field or a column is a [`FieldPath`], its names in order, which
//! the document writes `{"val": ["visit", "sbp"]}`: the operator `val` of the
//! JSON Logic community, whose names are keys taken literally, so that a name
//! with a period or a space, `{"val": ["Sepal.Length"]}`, has one form. The
//! first name `.x` is the element of an enclosing `all()` or `any()`. In R,
//! `val(x)` inside a rule is R's value of `x`, a constant, which R evaluates
//! before the IR is built; the document's `val` is a path alone.
//! spec: R8/class-system#rules

use serde::de::{self, Deserializer};
use serde::ser::{SerializeMap, SerializeSeq, Serializer};
use serde::{Deserialize, Serialize};
use serde_json::Value;

use crate::ir::{Double, Number};
use crate::rules::read::{PathFound, ReadFault};
use crate::tree::Tree;

macro_rules! operators {
    ($($(#[$doc:meta])* $v:ident = $s:literal),* $(,)?) => {
        /// An operator of the rule dialect, named in JSONLogic by its text.
        #[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
        #[repr(u8)]
        pub enum Operator {
            $($(#[$doc])* $v),*
        }

        impl Operator {
            /// Every operator of the dialect, in the order of its declaration.
            pub const ALL: &'static [Operator] = &[$(Operator::$v),*];

            /// The operator named `s`, if the dialect has one.
            pub fn parse(s: &str) -> Option<Operator> {
                match s {
                    $($s => Some(Operator::$v),)*
                    _ => None,
                }
            }

            /// The operator's JSONLogic name.
            pub fn as_str(self) -> &'static str {
                match self {
                    $(Operator::$v => $s),*
                }
            }
        }
    };
}

operators! {
    /// `===`: strict equality.
    StrictEq = "===",
    /// `!==`: strict inequality.
    StrictNe = "!==",
    /// `==`: JSONLogic's loose equality, which R8 rules reject.
    LooseEq = "==",
    /// `!=`: JSONLogic's loose inequality, which R8 rules reject.
    LooseNe = "!=",
    /// `<`.
    Lt = "<",
    /// `<=`.
    Le = "<=",
    /// `>`.
    Gt = ">",
    /// `>=`.
    Ge = ">=",
    /// `!`: negation.
    Not = "!",
    /// `+`.
    Add = "+",
    /// `-`: subtraction or negation.
    Sub = "-",
    /// `*`.
    Mul = "*",
    /// `/`.
    Div = "/",
    /// `floor_mod`: the remainder of floored division, of the sign of the
    /// divisor, as R's `%%` and Python's `%`: `floor_mod(-5, 3)` is 1.
    /// JSONLogic's `%` is the truncated remainder of JavaScript, of the sign of
    /// the dividend (`-5 % 3` is -2), and a rule that holds `%` is refused
    /// with `rule_truncated_remainder` (`rules::compile`).
    /// spec: R8/class-system#rules
    FloorMod = "floor_mod",
    /// `floor_div`: floored division, the greatest whole number at most the
    /// quotient, as R's `%/%` and Python's `//`: `floor_div(-5, 3)` is -2. With
    /// `floor_mod`, `x == floor_div(x, y) * y + floor_mod(x, y)`.
    FloorDiv = "floor_div",
    /// `min`.
    Min = "min",
    /// `max`.
    Max = "max",
    /// `in`: membership in an array or a string.
    In = "in",
    /// `cat`: string concatenation.
    Cat = "cat",
    /// `length`.
    Length = "length",
    /// `subset`.
    Subset = "subset",
    /// `non_increasing`.
    NonIncreasing = "non_increasing",
    /// `non_decreasing`.
    NonDecreasing = "non_decreasing",
    /// `floor`.
    Floor = "floor",
    /// `ceiling`.
    Ceiling = "ceiling",
    /// `round`.
    Round = "round",
    /// `nrow`.
    Nrow = "nrow",
    /// `ncol`.
    Ncol = "ncol",
    /// `dim`.
    Dim = "dim",
    /// `is_null`: a presence test.
    IsNull = "is_null",
    /// `is_variant`.
    IsVariant = "is_variant",
    /// `levels`.
    Levels = "levels",
    /// `all`.
    All = "all",
    /// `any`.
    Any = "any",
    /// `if`.
    If = "if",
    /// `and`.
    And = "and",
    /// `or`.
    Or = "or",
    /// `abs`: the absolute value of a number.
    Abs = "abs",
    /// `sum`: the double nearest the exact sum of numbers, ties to even; the
    /// empty sum is 0.
    Sum = "sum",
    /// `nchar`: the number of Unicode code points of a string.
    Nchar = "nchar",
    /// `mean`: the exact sum of numbers, rounded, over their count.
    Mean = "mean",
    /// `pmin`: the least of the operands.
    Pmin = "pmin",
    /// `pmax`: the greatest of the operands.
    Pmax = "pmax",
    /// `sqrt`.
    Sqrt = "sqrt",
    /// `log`: the natural logarithm.
    Log = "log",
    /// `exp`.
    Exp = "exp",
    /// `is_na`: the value is missing, or is `NaN`.
    IsNa = "is_na",
    /// `^`: a power of a number.
    Pow = "^",
    /// `n`: the number of rows of a table, or of a group of its rows.
    N = "n",
    /// `count`: the number of rows of a table, or of a group, where a condition
    /// is true.
    Count = "count",
    /// `median`: the middle number of a column, or the mean of the two middle
    /// ones.
    Median = "median",
    /// `na_rm`: the cells of the operand of an aggregate that are not
    /// missing, which R writes as the argument `na.rm = TRUE`.
    NaRm = "na_rm",
    /// `each`: a column of a selection of a table's columns, which a call over
    /// a table expands into one expression for each selected column
    /// (`rules::calc::expanded`); its operands are pairs of an argument's
    /// name and its strings, `["names", ["alpha", "beta"], "base_type",
    /// ["double"]]`, and none select every column.
    Each = "each",
    /// `call`: a call of a typed function, `["ns::f", "x", operand, "trim",
    /// 0.2]`: the function's qualified name, then each argument given, by
    /// its parameter's name. Only the expressions of table functions call one.
    Call = "call",
    /// `sd`: the sample standard deviation of the cells of a column, over
    /// n − 1.
    Sd = "sd",
    /// `variance`: the sample variance of the cells of a column, over n − 1,
    /// which R writes `var()`.
    Variance = "variance",
    /// `quantile`: the quantile of the cells of a column at a probability, by
    /// the linear interpolation of the order statistics (R's type 7).
    Quantile = "quantile",
    /// `n_unique`: the number of distinct values of a column, its missing
    /// cells one value.
    NUnique = "n_unique",
    /// `na_count`: the number of missing cells of a column.
    NaCount = "na_count",
    /// `first`: the cell of the first row of a table, or of a group of its
    /// rows.
    First = "first",
    /// `last`: the cell of the last row of a table, or of a group of its rows.
    Last = "last",
    /// `log10`: the logarithm to base 10.
    Log10 = "log10",
    /// `log2`: the logarithm to base 2.
    Log2 = "log2",
    /// `log1p`: the natural logarithm of 1 plus a number.
    Log1p = "log1p",
    /// `sign`: -1, 0, or 1, as a number is negative, zero, or positive.
    Sign = "sign",
    /// `trunc`: a number rounded toward zero.
    Trunc = "trunc",
    /// `is_finite`: a number that is neither missing, `NaN`, nor infinite.
    IsFinite = "is_finite",
    /// `coalesce`: the first of its operands that is not missing.
    Coalesce = "coalesce",
    /// `in_bounds`: every position of a position or a vector of positions
    /// names one of a count of elements.
    /// spec: R8/class-system#positions-held-as-data
    InBounds = "in_bounds",
    /// `disjoint`: no element of the first vector is in the second.
    Disjoint = "disjoint",
    /// `as_integer`: a whole number within R's integers, as an integer.
    /// spec: R8/raven#summaries
    AsInteger = "as_integer",
    /// `as_double`: a number as a double.
    AsDouble = "as_double",
}

/// The path of a field or a column that a rule reads: its names in order,
/// at least one, each a column name ([`crate::name::is_column_name`]). The
/// first name `.x` is the element of an enclosing `all()` or `any()`, which
/// the compiler of rules resolves by scope; a column named `.x` is read
/// outside a quantifier and shadowed inside one. One path has one value, so
/// two paths are `==` exactly where their names are.
/// spec: R8/class-system#rules
#[derive(Debug, Clone, PartialEq, Eq, Hash)]
pub struct FieldPath(Box<[Box<str>]>);

impl FieldPath {
    /// The path of `names`; the reader's `rule_path` where it holds no name
    /// or a name that is not a column name.
    pub fn new<S: AsRef<str>>(names: &[S]) -> Result<FieldPath, ReadFault> {
        if names.is_empty() {
            return Err(ReadFault::Path(PathFound::Empty));
        }
        if let Some(bad) = names
            .iter()
            .map(AsRef::as_ref)
            .find(|n| !crate::name::is_column_name(n))
        {
            return Err(ReadFault::Path(PathFound::Name(bad.to_string())));
        }
        Ok(FieldPath(names.iter().map(|n| n.as_ref().into()).collect()))
    }

    /// The names, in order.
    pub fn names(&self) -> &[Box<str>] {
        &self.0
    }

    /// The first name, the field, the column, or `.x`.
    pub fn first(&self) -> &str {
        &self.0[0]
    }

    /// Whether the first name is `.x`, the element of an enclosing `all()` or
    /// `any()`.
    pub fn starts_at_element(&self) -> bool {
        self.first() == ".x"
    }

    /// The path with `name` in place of its first name, the path of a field
    /// or a column after a rename; the reader's `rule_path` where `name` is
    /// not a column name.
    pub fn with_first(&self, name: &str) -> Result<FieldPath, ReadFault> {
        if !crate::name::is_column_name(name) {
            return Err(ReadFault::Path(PathFound::Name(name.to_string())));
        }
        let mut names = self.0.clone();
        names[0] = name.into();
        Ok(FieldPath(names))
    }
}

/// A JSONLogic expression of the rule dialect, as declared.
///
/// An operation is an object of one member, the operator, whose value is the
/// array of its operands. A constant is `null`, a logical, an integer of R8,
/// a double, or a string; R8's JSON form writes an integer as
/// `{"$integer": 1}` and a double as a plain number, so that each reads back
/// as its kind, and a host's form keeps each kind as the host holds it.
/// [`crate::rules::read()`] reads the host's form and refuses each form outside
/// the dialect with its code and path.
/// spec: R8/class-system#rules
#[derive(Debug, Clone, PartialEq, Eq, Hash)]
pub enum Logic {
    /// `null`.
    Null,
    /// A logical.
    Bool(bool),
    /// An integer of R8, from -2147483647 to 2147483647
    /// ([`crate::rules::INTEGER_MIN`]).
    Integer(i32),
    /// A double, finite ([`Double::constant`]).
    Double(Double),
    /// A string.
    String(Box<str>),
    /// An array literal.
    Array(Box<[Logic]>),
    /// `{"val": ["visit", "sbp"]}`, a field or a column, or a path into one.
    Path(FieldPath),
    /// `{"op": [operands]}`.
    Call {
        /// The operator.
        op: Operator,
        /// The operands.
        args: Box<[Logic]>,
    },
}

impl Logic {
    /// The subexpression at `positions`, each the position of an operand from
    /// 0, from the expression down: `[0]` is `sum(p)` in `sum(p) <= 1`, and
    /// `[1, 0]` the left operand of the condition of an `all()`; `None` where
    /// a position is past the operands or below a constant.
    /// spec: R8/raven#checks
    pub fn at(&self, positions: &[usize]) -> Option<&Logic> {
        positions.iter().try_fold(self, |e, &i| match e {
            Logic::Call { args, .. } => args.get(i),
            _ => None,
        })
    }

    /// The JSON Pointer of the subexpression at `positions` ([`Logic::at`]),
    /// each step the operator and the operand's position, `/<=/0`, with `~`
    /// and `/` of an operator escaped (`/~1/0` in `a / b`), as the diagnosis
    /// of a value's problem exports it; `None` where [`Logic::at`] gives none.
    pub fn pointer(&self, positions: &[usize]) -> Option<String> {
        let mut out = String::new();
        let mut e = self;
        for &i in positions {
            let Logic::Call { op, args } = e else {
                return None;
            };
            e = args.get(i)?;
            let key = op.as_str().replace('~', "~0").replace('/', "~1");
            out.push_str(&format!("/{key}/{i}"));
        }
        Some(out)
    }

    /// The string of a string literal.
    pub fn as_str(&self) -> Option<&str> {
        match self {
            Logic::String(s) => Some(s),
            _ => None,
        }
    }

    /// The expression as a JSON value, in R8's JSON form of a number without
    /// a declared type: an integer as `{"$integer": n}`, a double plain.
    pub fn to_value(&self) -> Value {
        serde_json::to_value(self).expect("an expression serializes")
    }

    /// The tree of the expression in a host's form: an integer as a whole
    /// number and a double as a double, each kept as its kind. A document
    /// writes the tree's numbers through
    /// [`crate::semi_structured::serialize_untyped`].
    pub fn to_tree(&self) -> Tree {
        match self {
            Logic::Null => Tree::Null,
            Logic::Bool(b) => Tree::Bool(*b),
            Logic::Integer(i) => Tree::Num(match u64::try_from(*i) {
                Ok(u) => Number::U64(u),
                Err(_) => Number::I64(i64::from(*i)),
            }),
            Logic::Double(d) => Tree::Num(Number::F64(d.get())),
            Logic::String(s) => Tree::Str(s.clone()),
            Logic::Array(items) => Tree::Array(items.iter().map(Logic::to_tree).collect()),
            Logic::Path(p) => Tree::Object(Box::new([(
                "val".into(),
                Tree::Array(p.names().iter().map(|n| Tree::Str(n.clone())).collect()),
            )])),
            Logic::Call { op, args } => Tree::Object(Box::new([(
                op.as_str().into(),
                Tree::Array(args.iter().map(Logic::to_tree).collect()),
            )])),
        }
    }

    /// The expression of a JSON value, its numbers in R8's JSON form
    /// ([`crate::semi_structured::read_json_numbers`]), or every refusal of a
    /// form outside the dialect, each at its JSON Pointer from the value's
    /// root ([`crate::rules::read()`]).
    pub fn from_value(v: &Value) -> Result<Logic, Vec<crate::rules::RuleError>> {
        let mut t = Tree::from_value(v);
        crate::semi_structured::read_json_numbers(&mut t);
        crate::rules::read(&t, "")
    }
}

/// Writes a constant in R8's JSON form to a human-readable format, such as
/// JSON text, an integer as `{"$integer": n}` and a double as a plain number
/// in its shortest text, and in its kind to a host's form, such as R's lists.
/// spec: R8/class-system#ir-document
impl Serialize for Logic {
    fn serialize<S: Serializer>(&self, s: S) -> Result<S::Ok, S::Error> {
        match self {
            Logic::Null => s.serialize_unit(),
            Logic::Bool(b) => s.serialize_bool(*b),
            Logic::Integer(i) if s.is_human_readable() => {
                let mut m = s.serialize_map(Some(1))?;
                m.serialize_entry(crate::semi_structured::INTEGER_TAG, i)?;
                m.end()
            }
            Logic::Integer(i) => s.serialize_i32(*i),
            Logic::Double(d) if s.is_human_readable() => Number::of_f64(d.get()).serialize(s),
            Logic::Double(d) => s.serialize_f64(d.get()),
            Logic::String(t) => s.serialize_str(t),
            Logic::Array(items) => {
                let mut seq = s.serialize_seq(Some(items.len()))?;
                for x in items.iter() {
                    seq.serialize_element(x)?;
                }
                seq.end()
            }
            Logic::Path(path) => {
                let mut m = s.serialize_map(Some(1))?;
                m.serialize_entry("val", path.names())?;
                m.end()
            }
            Logic::Call { op, args } => {
                let mut m = s.serialize_map(Some(1))?;
                m.serialize_entry(op.as_str(), &**args)?;
                m.end()
            }
        }
    }
}

/// Reads the expression through [`crate::rules::read()`], its numbers in R8's
/// JSON form from a human-readable format and in their kinds from a host's
/// form ([`crate::semi_structured::untyped`]); a form outside the dialect is
/// an error that names the first refusal, its code, and its path.
impl<'de> Deserialize<'de> for Logic {
    fn deserialize<D: Deserializer<'de>>(d: D) -> Result<Self, D::Error> {
        let tree = crate::semi_structured::untyped(d)?;
        crate::rules::read(&tree, "").map_err(|errors| {
            let e = &errors[0];
            de::Error::custom(format!(
                "{} [{} at {}]",
                e.message(&crate::problem::Neutral),
                e.code,
                e.path
            ))
        })
    }
}

#[cfg(feature = "schema")]
impl schemars::JsonSchema for Logic {
    fn schema_name() -> std::borrow::Cow<'static, str> {
        "Logic".into()
    }

    fn json_schema(g: &mut schemars::SchemaGenerator) -> schemars::Schema {
        let integer = g.subschema_for::<crate::semi_structured::IntegerForm>();
        schemars::json_schema!({
            "description": "A JSONLogic expression of the rule dialect. A constant is null, a logical, a string, an array, a double as a plain number, or an integer as `{\"$integer\": n}`.",
            "anyOf": [
                integer,
                {"not": {"type": "object", "required": [crate::semi_structured::INTEGER_TAG]}}
            ]
        })
    }
}

#[cfg(test)]
mod tests {
    use super::{Logic, Operator};

    fn call(op: Operator, args: Vec<Logic>) -> Logic {
        Logic::Call {
            op,
            args: args.into(),
        }
    }

    /// A subexpression is found by the positions of its operands, and named
    /// by its pointer: `[1, 0]` in `all(xs, sum(p) / n <= 1)`.
    #[test]
    fn a_subexpression_is_at_its_positions() {
        let field = |n: &str| Logic::String(n.into());
        let ratio = call(Operator::Div, vec![field("p"), field("n")]);
        let condition = call(Operator::Le, vec![ratio.clone(), Logic::Integer(1)]);
        let all = call(Operator::All, vec![field("xs"), condition.clone()]);
        assert_eq!(all.at(&[]), Some(&all));
        assert_eq!(all.at(&[1]), Some(&condition));
        assert_eq!(all.at(&[1, 0]), Some(&ratio));
        assert_eq!(all.pointer(&[1, 0]).as_deref(), Some("/all/1/<=/0"));
        assert_eq!(all.pointer(&[1, 0, 1]).as_deref(), Some("/all/1/<=/0/~1/1"));
        // Past the operands, and below a constant.
        assert_eq!(all.at(&[2]), None);
        assert_eq!(all.at(&[1, 1, 0]), None);
        assert_eq!(all.pointer(&[1, 1, 0]), None);
    }

    /// The derive macro reads the JSONLogic text of `#[r8()]` with its own
    /// list of operators, `OPERATORS` of `rtemis-r8-macros/src/lib.rs`, since
    /// the macro crate does not depend on this one: the list holds each
    /// operator of the core, by its key and its variant, in the order of
    /// [`Operator::ALL`], and no other.
    #[test]
    fn the_macros_list_of_operators_is_the_cores() {
        // The crate as published holds no workspace and no source of the
        // macros beside it; the comparison runs in the workspace, whose
        // manifest is two directories up.
        let workspace = concat!(env!("CARGO_MANIFEST_DIR"), "/../../Cargo.toml");
        if !std::path::Path::new(workspace).exists() {
            return;
        }
        let path = concat!(
            env!("CARGO_MANIFEST_DIR"),
            "/../rtemis-r8-macros/src/lib.rs"
        );
        let source = std::fs::read_to_string(path).expect("the source of the derive macro");
        let list = source
            .split("const OPERATORS: &[(&str, &str)] = &[")
            .nth(1)
            .and_then(|rest| rest.split("];").next())
            .expect("the list OPERATORS");
        let listed: Vec<(String, String)> = list
            .lines()
            .filter_map(|line| {
                let pair = line.trim().strip_prefix("(\"")?.strip_suffix("\"),")?;
                let (key, variant) = pair.split_once("\", \"")?;
                Some((key.to_string(), variant.to_string()))
            })
            .collect();
        let core: Vec<(String, String)> = Operator::ALL
            .iter()
            .map(|o| (o.as_str().to_string(), format!("{o:?}")))
            .collect();
        assert_eq!(listed, core);
        assert_eq!(Operator::parse("%"), None);
        assert_eq!(Operator::parse("floor_mod"), Some(Operator::FloorMod));
    }
}
