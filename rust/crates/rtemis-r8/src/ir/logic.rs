//! Expressions of the rule dialect, held in the IR.
//!
//! A rule's invariant and condition, a computed field's expression, and a
//! migration's expressions are JSONLogic expressions in the strict dialect of
//! `rtemis-schema`, extended by R8's intrinsics. The IR holds each as a typed
//! syntax tree, [`Logic`], whose serde implementations read and write the
//! JSONLogic encoding: an expression reads back to the text it was read from.

use std::fmt;

use serde::de::{self, Deserializer, MapAccess, SeqAccess, Visitor};
use serde::ser::{SerializeMap, SerializeSeq, Serializer};
use serde::{Deserialize, Serialize};
use serde_json::Value;

use crate::ir::Number;
use crate::tree::{Exact, Tree};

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
    /// `var`: a field, or a path into it.
    Var = "var",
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
    /// `path`: a field, or a path into one, as its names in order, for a path
    /// with a name that is not an R8 name, such as a column `Petal.Width`.
    Path = "path",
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
    /// which R writes `var()`; `var` is JSONLogic's operator of a field.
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

/// A JSONLogic expression of the rule dialect, as declared.
///
/// An operation is an object of one member, the operator, whose value is its
/// operands: an array, or one operand written without an array, which
/// `single` records so that the expression writes back as declared. A number
/// keeps its JSON form (`1` and `1.0` differ) as an [`ir::Number`](Number).
#[derive(Debug, Clone, PartialEq)]
pub enum Logic {
    /// `null`.
    Null,
    /// A boolean.
    Bool(bool),
    /// A number.
    Number(Number),
    /// A string.
    String(Box<str>),
    /// An array literal.
    Array(Box<[Logic]>),
    /// `{"var": "path"}`, a field or a path into it.
    Var(Box<str>),
    /// `{"op": [operands]}`, or `{"op": operand}` when `single`.
    Call {
        /// The operator.
        op: Operator,
        /// The operand was written without an array.
        single: bool,
        /// The operands.
        args: Box<[Logic]>,
    },
    /// An object that is not an operation of the dialect: an unknown
    /// operator, or not one member. The declaration check reports it with its
    /// code and path. Its numbers are kept as written.
    Other(Box<Tree>),
}

impl Logic {
    /// The string of a string literal.
    pub fn as_str(&self) -> Option<&str> {
        match self {
            Logic::String(s) => Some(s),
            _ => None,
        }
    }

    /// The expression as a JSON value.
    pub fn to_value(&self) -> Value {
        serde_json::to_value(self).expect("an expression serializes")
    }

    /// The expression of a JSON value.
    pub fn from_value(v: &Value) -> Logic {
        Logic::deserialize(v).expect("every JSON value reads as an expression")
    }
}

impl Serialize for Logic {
    fn serialize<S: Serializer>(&self, s: S) -> Result<S::Ok, S::Error> {
        match self {
            Logic::Null => s.serialize_unit(),
            Logic::Bool(b) => s.serialize_bool(*b),
            Logic::Number(n) => n.serialize(s),
            Logic::String(t) => s.serialize_str(t),
            Logic::Array(items) => {
                let mut seq = s.serialize_seq(Some(items.len()))?;
                for x in items.iter() {
                    seq.serialize_element(x)?;
                }
                seq.end()
            }
            Logic::Var(path) => {
                let mut m = s.serialize_map(Some(1))?;
                m.serialize_entry("var", &**path)?;
                m.end()
            }
            Logic::Call { op, single, args } => {
                let mut m = s.serialize_map(Some(1))?;
                match (single, &**args) {
                    (true, [one]) => m.serialize_entry(op.as_str(), one)?,
                    _ => m.serialize_entry(op.as_str(), &**args)?,
                }
                m.end()
            }
            Logic::Other(v) => v.serialize(s),
        }
    }
}

impl<'de> Deserialize<'de> for Logic {
    fn deserialize<D: Deserializer<'de>>(d: D) -> Result<Self, D::Error> {
        d.deserialize_any(LogicVisitor)
    }
}

/// Builds the tree in one pass over any self-describing input, including the
/// buffered content of an internally tagged enum.
struct LogicVisitor;

/// An object of one member whose key names no operator, kept as written.
fn other_object(key: String, value: &Logic) -> Logic {
    let member = (key.into_boxed_str(), Tree::from_value(&value.to_value()));
    Logic::Other(Box::new(Tree::Object(Box::new([member]))))
}

impl<'de> Visitor<'de> for LogicVisitor {
    type Value = Logic;

    fn expecting(&self, f: &mut fmt::Formatter) -> fmt::Result {
        f.write_str("a JSONLogic expression")
    }

    fn visit_unit<E>(self) -> Result<Logic, E> {
        Ok(Logic::Null)
    }

    fn visit_none<E>(self) -> Result<Logic, E> {
        Ok(Logic::Null)
    }

    fn visit_some<D: Deserializer<'de>>(self, d: D) -> Result<Logic, D::Error> {
        Logic::deserialize(d)
    }

    fn visit_bool<E>(self, b: bool) -> Result<Logic, E> {
        Ok(Logic::Bool(b))
    }

    fn visit_u64<E>(self, n: u64) -> Result<Logic, E> {
        Ok(Logic::Number(Number::U64(n)))
    }

    fn visit_i64<E>(self, n: i64) -> Result<Logic, E> {
        Ok(Logic::Number(if n >= 0 {
            Number::U64(n as u64)
        } else {
            Number::I64(n)
        }))
    }

    fn visit_f64<E: de::Error>(self, n: f64) -> Result<Logic, E> {
        if n.is_finite() {
            Ok(Logic::Number(Number::F64(n)))
        } else {
            Err(E::custom("a JSONLogic number is finite"))
        }
    }

    fn visit_str<E>(self, s: &str) -> Result<Logic, E> {
        Ok(Logic::String(s.into()))
    }

    fn visit_seq<A: SeqAccess<'de>>(self, mut seq: A) -> Result<Logic, A::Error> {
        let mut items = Vec::with_capacity(seq.size_hint().unwrap_or(0));
        while let Some(x) = seq.next_element()? {
            items.push(x);
        }
        Ok(Logic::Array(items.into_boxed_slice()))
    }

    fn visit_map<A: MapAccess<'de>>(self, mut map: A) -> Result<Logic, A::Error> {
        let Some(key) = map.next_key::<String>()? else {
            return Ok(Logic::Other(Box::new(Tree::Object(Box::new([])))));
        };
        let value: Logic = map.next_value()?;
        if let Some(second) = map.next_key::<String>()? {
            let mut m: Vec<(Box<str>, Tree)> = vec![
                (key.into_boxed_str(), Tree::from_value(&value.to_value())),
                (second.into_boxed_str(), map.next_value::<Exact>()?.0),
            ];
            while let Some((k, v)) = map.next_entry::<String, Exact>()? {
                m.push((k.into_boxed_str(), v.0));
            }
            return Ok(Logic::Other(Box::new(Tree::Object(m.into_boxed_slice()))));
        }
        let Some(op) = Operator::parse(&key) else {
            return Ok(other_object(key, &value));
        };
        Ok(match (op, value) {
            (Operator::Var, Logic::String(path)) => Logic::Var(path),
            (op, Logic::Array(args)) => Logic::Call {
                op,
                single: false,
                args,
            },
            (op, one) => Logic::Call {
                op,
                single: true,
                args: Box::new([one]),
            },
        })
    }
}

#[cfg(feature = "schema")]
impl schemars::JsonSchema for Logic {
    fn schema_name() -> std::borrow::Cow<'static, str> {
        "Logic".into()
    }

    fn json_schema(_: &mut schemars::SchemaGenerator) -> schemars::Schema {
        schemars::json_schema!({
            "description": "A JSONLogic expression of the rule dialect."
        })
    }
}

#[cfg(test)]
mod tests {
    use super::Operator;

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
