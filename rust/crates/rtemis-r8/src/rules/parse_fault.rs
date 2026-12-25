//! The wording of a refusal of r8's rule text: [`word`] gives each typed
//! [`ParseError`] its code, its place, and its [`Fault`], which writes the
//! examples of its hint through the host's syntax.

use crate::ir::build::call;
use crate::ir::{FieldPath, Logic, Operator};
use crate::name::nearest;
use crate::rules::fault::{Among, ExprPlace, Fault, Part, Phrase, Shape, if_without_else, phrase};
use crate::rules::parsed::logic;
use crate::rules::read::{PathFound, ReadFault};
use rtemis_r8_parser::{
    Expected, Form, ParseError, ParseErrorKind, ParsedExpr, ParsedExprKind, SourceSpan, TokenFound,
    r8_spelling,
};

/// The escapes of a string.
const ESCAPES: &str = r#"\n \r \t \\ \" \0 \u{...}"#;

/// The order of the arguments of `each()`.
const EACH_ORDER: &str = "names, base_type, starts_with, ends_with, matches, exclude";

/// A refusal of a rule text, worded: its code, its place, and what it gets
/// wrong.
#[derive(Debug, Clone, PartialEq)]
pub struct ParseFault {
    /// The code, such as `rule_syntax` or `rule_na_rm`.
    pub code: &'static str,
    /// The place in the text.
    pub at: SourceSpan,
    /// What the text gets wrong.
    pub fault: Box<Fault>,
}

/// The sentence of the fault, in the syntax [`Neutral`](crate::problem::Neutral).
impl std::fmt::Display for ParseFault {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.write_str(&self.fault.sentence(&crate::problem::Neutral))
    }
}

impl std::error::Error for ParseFault {}

/// The worded refusal of `e`, of a text standing at `place`.
pub(crate) fn word(e: &ParseError, place: ExprPlace) -> Box<ParseFault> {
    word_kind(e.kind(), e.span(), place)
}

/// The worded refusal `kind` at `at`, of a text standing at `place`. A tree
/// of a fact that the IR does not hold is worded by the refusal of its
/// conversion.
pub(crate) fn word_kind(
    kind: &ParseErrorKind,
    at: SourceSpan,
    place: ExprPlace,
) -> Box<ParseFault> {
    match fault(kind, place) {
        Ok(fault) => Box::new(ParseFault {
            code: kind.code(),
            at,
            fault: Box::new(fault),
        }),
        Err(inner) => inner,
    }
}

/// A refusal of the text's form under `rule_syntax`.
fn syntax(expected: impl Into<Phrase>, found: impl Into<Phrase>) -> Fault {
    Fault::wrong(Shape::Form, "the text", "takes", expected).found(found)
}

fn if_operand() -> Phrase {
    phrase!["an ", Part::Token("if"), " as an operand"]
}

fn logics(items: &[ParsedExpr], place: ExprPlace) -> Result<Vec<Logic>, Box<ParseFault>> {
    items.iter().map(|x| logic(x, place)).collect()
}

/// The token as a message names it.
fn found(t: &TokenFound) -> Part {
    match t {
        TokenFound::Number => Part::Words("a number"),
        TokenFound::String => Part::Words("a string"),
        TokenFound::Name(n) => Part::Name(n.to_string()),
        TokenFound::Punctuation(p) => Part::Token(p),
        TokenFound::Description => Part::Words("a description"),
        TokenFound::EndOfLine => Part::Words("the end of the line"),
        TokenFound::EndOfText => Part::Words("the end of the text"),
    }
}

/// What the grammar takes, as a message names it.
fn expected(e: Expected) -> Phrase {
    match e {
        Expected::OperatorOrEnd => "an operator or the end of the text".into(),
        Expected::ClosingParenthesis => "a closing parenthesis".into(),
        Expected::DottedName => phrase![Part::Token(".x"), " or ", Part::Token(".result")],
        Expected::NameAfterDot => phrase!["a name after ", Part::Token(".")],
        Expected::NameAfterAt => phrase!["the name of a session's value after ", Part::Token("@")],
        Expected::CommaOrClosingParenthesis => {
            phrase![Part::Token(","), " or ", Part::Token(")")]
        }
        Expected::CommaOrClosingBracket => phrase![Part::Token(","), " or ", Part::Token("]")],
        Expected::ItemAfterComma => phrase!["an item after ", Part::Token(",")],
        Expected::OpeningBraceAfterCondition => {
            phrase![Part::Token("{"), " after the condition"]
        }
        Expected::ClosingBrace => Part::Token("}").into(),
        Expected::OpeningBraceOrIfAfterElse => phrase![
            Part::Token("{"),
            " or ",
            Part::Token("if"),
            " after ",
            Part::Token("else")
        ],
        Expected::TypedFunctionName => "the name of a typed function".into(),
        Expected::OpeningParenthesisAfterTypedFunction => {
            phrase![Part::Token("("), " after the name of a typed function"]
        }
        Expected::Operand => "an operand".into(),
    }
}

/// The fault of `kind`, or the worded refusal of the conversion of a tree among its
/// facts.
fn fault(kind: &ParseErrorKind, place: ExprPlace) -> Result<Fault, Box<ParseFault>> {
    use ParseErrorKind as K;
    let another = || Part::Words("another character");
    Ok(match kind {
        K::TextTooLong => syntax(
            "a text of at most 4,294,967,295 bytes",
            Part::Words("a longer text"),
        ),
        K::LeadingZero => syntax(
            "a number without a leading zero",
            Part::Words("a leading zero"),
        ),
        K::FractionDigitsMissing => syntax("digits after the decimal point", Part::Words("none")),
        K::ExponentDigitsMissing => syntax("digits in the exponent", Part::Words("none")),
        K::NumberSuffixed => syntax(
            "a number in decimal digits",
            Part::Words("a number joined to other characters"),
        ),
        K::LeadingDigitMissing => syntax("a number that starts with a digit", Part::Token(".")),
        K::LogicalOperatorIncomplete { op } => {
            let (one, two) = if *op == Operator::And {
                ("&", "&&")
            } else {
                ("|", "||")
            };
            Fault::wrong(
                Shape::Form,
                "the text",
                "takes",
                phrase![Part::Token(two), " for ", Part::Token(one)],
            )
            .hint(phrase!["write ", Part::Token(two)])
        }
        K::CharacterUnexpected => syntax("an operand, an operator, or a bracket", another()),
        K::SlashesDoubled => Fault::wrong(
            Shape::Form,
            Part::Token("//"),
            "must be",
            phrase![
                "written ",
                Part::Token("floor_div()"),
                " for the whole part of a quotient, or ",
                Part::Token("#"),
                " before a comment"
            ],
        )
        .hint(phrase!["write ", Part::Token("floor_div(a, b)")]),
        K::EscapeInvalid { .. } => syntax(
            phrase!["one of the escapes ", Part::Token(ESCAPES)],
            another(),
        ),
        K::UnicodeEscapeInvalid => syntax(
            phrase![
                "an escape ",
                Part::Token("\\u{...}"),
                " of a Unicode scalar value"
            ],
            another(),
        ),
        K::ControlCharacterUnescaped => syntax("a printing character", another()),
        K::QuoteUnclosed => syntax("a closing quote", Part::Words("the end of the text")),
        K::Unexpected {
            expected: e,
            found: f,
        } => syntax(expected(*e), found(f)),
        K::IfOperandUnparenthesized { found: f } => {
            let fault = Fault::wrong(Shape::Form, if_operand(), "takes", "parentheses");
            match f {
                Some(f) => fault.found(found(f)),
                None => fault,
            }
            .hint(phrase!["write ", Part::Token("(if a { b } else { c })")])
        }
        K::PrefixPlus => Fault::wrong(
            Shape::Form,
            "the text",
            "takes",
            phrase!["no prefix ", Part::Token("+")],
        )
        .hint("write the operand alone"),
        K::ComparisonChained { first, next_op } => {
            let b = logic(
                first.at(&[1]).expect("a comparison has two operands"),
                place,
            )?;
            chained(logic(first, place)?, *next_op, b)
        }
        K::NegationAmbiguous {
            negation,
            op,
            right,
        } => negation_ambiguous(logic(negation, place)?, *op, logic(right, place)?),
        K::IfWithoutElse { branches } => {
            let mut args = Vec::with_capacity(2 * branches.len());
            for (condition, value) in branches {
                args.extend([logic(condition, place)?, logic(value, place)?]);
            }
            let refs: Vec<&Logic> = args.iter().collect();
            if_without_else(&refs, place)
        }
        K::TooDeep | K::RecursionLimitExceeded => crate::rules::too_deep_fault(),
        K::ValCall => Fault::wrong(
            Shape::Form,
            "a session's value",
            "must be",
            phrase![
                "written ",
                Part::Token("@"),
                " and its name, such as ",
                Part::Token("@cutoff")
            ],
        )
        .found(Part::Token("val()")),
        K::FunctionUnknown { name } => unknown_function(name),
        K::FunctionRenamed { op, args } => {
            let (given, written) = match op {
                Operator::IsNa => ("is_na()", "is_missing()"),
                _ => ("is_null()", "is_nothing()"),
            };
            let example = call(*op, logics(args, place)?);
            Fault::wrong(
                Shape::Form,
                Part::Token(given),
                "must be",
                phrase!["written ", Part::Token(written)],
            )
            .hint(phrase!["write ", Part::Expr(Box::new(example))])
        }
        K::NothingAsOperand => Fault::wrong(
            Shape::Form,
            "an expression",
            "must give",
            phrase!["a value or ", Part::Token("missing")],
        )
        .found(Part::Token("nothing"))
        .hint(phrase![
            "write ",
            Part::Token("missing"),
            " for a value that is not known; to test whether a field was left out, write ",
            Part::Token("is_nothing()"),
            " around its name, such as ",
            Part::Token("is_nothing(note)")
        ]),
        K::MissingWordForeign { word } => Fault::wrong(
            Shape::Form,
            Part::Name(word.to_string()),
            "must be",
            phrase!["written ", Part::Token("missing")],
        )
        .hint(phrase![
            "write ",
            Part::Token("missing"),
            ", or a column of that name in backticks"
        ]),
        K::NaRmAsFunction { args } => {
            let example = call(
                Operator::Sum,
                vec![call(Operator::NaRm, logics(args, place)?)],
            );
            Fault::wrong(
                Shape::Form,
                Part::Token("na_rm"),
                "is",
                "the last argument of an aggregate",
            )
            .hint(phrase!["write ", Part::Expr(Box::new(example))])
        }
        K::NaRmNotLast { op } => na_rm_fault(*op, "is", "the last argument", None),
        K::NaRmRepeated { op } => na_rm_fault(*op, "is", "given once", None),
        K::NaRmNotAllowed { op } => Fault::wrong(
            Shape::Form,
            *op,
            "takes",
            phrase!["no ", Part::Token("na_rm")],
        ),
        K::NaRmNotTrue {
            op,
            value,
            operands,
        } => {
            let hint = match value.kind() {
                ParsedExprKind::Bool(false) => {
                    let without = call(*op, logics(operands, place)?);
                    Some(phrase!["write ", Part::Expr(Box::new(without))])
                }
                _ => None,
            };
            na_rm_fault(
                *op,
                "takes",
                Part::Token("true"),
                Some((logic(value, place)?, hint)),
            )
        }
        K::ArgumentNameNotAllowed { .. } => syntax(
            phrase![
                "arguments by position, and ",
                Part::Token("na_rm = true"),
                " last"
            ],
            Part::Words("an argument by name"),
        ),
        K::InfixRequired { op, args } => {
            let infix = call(*op, logics(args, place)?);
            syntax(
                phrase![
                    "the operator between two operands, ",
                    Part::Expr(Box::new(infix))
                ],
                Part::Words("a function of two operands"),
            )
        }
        K::EachPositionalAfterKey => syntax(
            "the names before the arguments by name",
            Part::Words("a name after them"),
        ),
        K::EachNameNotString => syntax(
            "a string, the name of a column",
            Part::Words("another operand"),
        ),
        K::EachKeyUnknown { key } => syntax(
            phrase!["a key of ", Operator::Each, ": ", Part::Token(EACH_ORDER)],
            Part::Name(key.to_string()),
        ),
        K::EachKeyOutOfOrder { key } => syntax(
            phrase![
                "the arguments of ",
                Operator::Each,
                " in the order ",
                Part::Token(EACH_ORDER)
            ],
            Part::Name(key.to_string()),
        ),
        K::EachNamesByKey { names } => {
            let names = match logic(names, place)? {
                Logic::Array(items) => items,
                one => [one].into(),
            };
            let each = vec![Logic::String("names".into()), Logic::Array(names)];
            Fault::wrong(
                Shape::Form,
                phrase!["the names of ", Operator::Each],
                "must be",
                phrase!["given by position, without ", Part::Token("names =")],
            )
            .hint(phrase![
                "write ",
                Part::Expr(Box::new(call(Operator::Each, each)))
            ])
        }
        K::EachValueWithoutBrackets { key, value } => {
            let value = logic(value, place)?;
            let list = Logic::Array([value.clone()].into());
            Fault::wrong(
                Shape::Form,
                phrase![Part::Name(key.to_string()), " of ", Operator::Each],
                "must be",
                "a list in brackets",
            )
            .found(Part::Expr(Box::new(value)))
            .hint(phrase!["write ", Part::Expr(Box::new(list))])
        }
        K::TypedCallArgumentPositional => Fault::wrong(
            Shape::Form,
            "a typed function's call",
            "takes",
            "each argument by the name of its parameter",
        ),
        K::TypedCallNameInvalid { name, .. } => Fault::wrong(
            Shape::Form,
            Part::Name(name.to_string()),
            "is",
            "a name of letters, digits, and underscores that starts with a letter",
        ),
        K::IntegerOutOfRange => Fault::wrong(
            Shape::Form,
            "an integer",
            "is",
            "from -2,147,483,647 to 2,147,483,647",
        )
        .hint("write a double, with a fraction or an exponent"),
        K::NegativeZero { is_double } => {
            let zero = if *is_double { "0.0" } else { "0" };
            Fault::wrong(Shape::Form, "a zero", "takes", "no sign")
                .hint(phrase!["write ", Part::Token(zero)])
        }
        K::DoubleNotFinite => Fault::wrong(Shape::Form, "a double", "is", "finite"),
        K::NameBackticksUnnecessary { name } if &**name == ".x" => dotted_ticked(".x"),
        K::NameBackticksUnnecessary { name } if &**name == ".result" => dotted_ticked(".result"),
        K::NameBackticksUnnecessary { name } => Fault::wrong(
            Shape::Form,
            Part::Name(name.to_string()),
            "is",
            "written without backticks",
        )
        .hint("write the name without them"),
        K::NameBackticksRequired { name } => Fault::wrong(
            Shape::Form,
            Part::Name(name.to_string()),
            "is",
            "written in backticks, since it is a reserved word or no identifier",
        )
        .hint("write the name in backticks"),
        K::PathNameInvalid { name } => {
            Fault::Read(ReadFault::Path(PathFound::Name(name.to_string())))
        }
    })
}

fn unknown_function(name: &str) -> Fault {
    let known: Vec<&str> = Operator::ALL
        .iter()
        .filter_map(|op| r8_spelling(*op, Form::Function))
        .collect();
    Fault::Unknown {
        name: name.to_string(),
        among: Among::Operators,
        known: known.iter().take(8).map(|s| s.to_string()).collect(),
        total: known.len(),
        nearest: nearest(name, known.iter().copied()).map(str::to_string),
    }
}

fn na_rm_fault(
    op: Operator,
    verb: &'static str,
    expected: impl Into<Phrase>,
    found: Option<(Logic, Option<Phrase>)>,
) -> Fault {
    let mut fault = Fault::wrong(
        Shape::Form,
        phrase![Part::Token("na_rm"), " of ", op],
        verb,
        expected,
    );
    if let Some((x, hint)) = found {
        fault = fault.found(Part::Expr(Box::new(x))).hint_of(hint);
    }
    fault
}

/// `a < b < c`, refused with `a < b && b < c` as its suggestion.
fn chained(first: Logic, op2: Operator, b: Logic) -> Fault {
    let example = call(
        Operator::And,
        vec![
            first,
            call(
                op2,
                vec![b, Logic::Path(FieldPath::new(&["c"]).expect("a name"))],
            ),
        ],
    );
    Fault::wrong(
        Shape::Form,
        "a comparison",
        "takes",
        "no comparison as an operand without parentheses",
    )
    .hint(phrase!["write ", Part::Expr(Box::new(example))])
}

/// The fault of an ungrouped `!x` as the left operand of arithmetic, a
/// comparison, or `in`, which R reads with `!` around the whole operation:
/// R reads `!a == b` as `!(a == b)`, and r8 binds `!` tighter. The hint gives
/// both groupings of the text, `!(a == b)` and `(!a) == b`.
fn negation_ambiguous(negation: Logic, op: Operator, right: Logic) -> Fault {
    let Logic::Call { args, .. } = &negation else {
        unreachable!("a negation is a call of `!`")
    };
    let sym = r8_spelling(op, Form::Infix).unwrap_or("");
    let x = args[0].clone();
    let outer = call(Operator::Not, vec![call(op, vec![x, right.clone()])]);
    let inner = call(op, vec![negation.clone(), right]);
    Fault::wrong(
        Shape::Form,
        phrase![
            Part::Expr(Box::new(negation)),
            " as the left operand of ",
            Part::Token(sym)
        ],
        "takes",
        "parentheses",
    )
    .hint(phrase![
        "write ",
        Part::Expr(Box::new(outer)),
        " or ",
        Part::Expr(Box::new(inner))
    ])
}

/// The fault of `name`, `.x` or `.result`, in backticks.
fn dotted_ticked(name: &'static str) -> Fault {
    Fault::wrong(
        Shape::Form,
        Part::Token(name),
        "is",
        "written without backticks",
    )
}
