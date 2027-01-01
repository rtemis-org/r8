//! The wording of a refusal of r8's rule text: [`word`] gives each typed
//! [`ParseError`] its code, its place, and its [`Fault`], which writes the
//! examples of its hint through the host's syntax.

use crate::diagnostic::call::CallExpr;
use crate::ir::build::call;
use crate::ir::{FieldPath, Logic, Operator};
use crate::name::nearest;
use crate::rules::fault::{
    Among, ExprPlace, Fault, Part, Phrase, Shape, code, count, if_without_else, must, phrase,
};
use crate::rules::parsed::logic;
use crate::rules::read::{PathFound, ReadFault};
use crate::rules::text::text;
use rtemis_r8_parser::{
    Expected, Form, ParseError, ParseErrorKind, ParsedExpr, ParsedExprKind, SourceSpan, TokenFound,
    is_expression_function, is_na_rm_allowed, named_arguments, operand_names, r8_spelling,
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

impl ParseFault {
    /// The worded refusal of `e`, of a text standing at `place`, for a host
    /// that reads an expression as a part of a longer text.
    pub fn of(e: &ParseError, place: ExprPlace) -> Box<ParseFault> {
        word(e, place)
    }
}

/// The worded refusal of `e`, of a text standing at `place`.
fn word(e: &ParseError, place: ExprPlace) -> Box<ParseFault> {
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

/// The hint that writes `code` in place of the text.
fn write(code: &'static str) -> Phrase {
    phrase!["write ", Part::Token(code)]
}

/// The fault of brackets after `of` that hold `items`, several parts or none.
fn element_not_one(
    of: &ParsedExpr,
    items: &[ParsedExpr],
    place: ExprPlace,
) -> Result<Fault, Box<ParseFault>> {
    let of = text(&logic(of, place)?);
    let written = items.iter().map(|x| Ok(text(&logic(x, place)?)));
    let written: Vec<String> = written.collect::<Result<_, Box<ParseFault>>>()?;
    let is_name = |x: &ParsedExpr| {
        matches!(
            x.kind(),
            ParsedExprKind::Path(_) | ParsedExprKind::String(_)
        )
    };
    let condition = (items.iter()).position(|x| matches!(x.kind(), ParsedExprKind::Call { .. }));
    let table = of.trim_start_matches('@');
    let hint = match condition {
        Some(i) => phrase!["write ", code(&format!("filter({table}, {})", written[i]))],
        None if !items.is_empty() && items.iter().all(is_name) => phrase![
            "write ",
            code(&format!("select({table}, [{}])", written.join(", ")))
        ],
        None => phrase![
            "write ",
            Part::Token("filter(labs, crp > 10)"),
            " for some of the rows of a table, or ",
            Part::Token("select(labs, [crp])"),
            " for some of its columns"
        ],
    };
    let expected = "one column of a table, or the place of one item of an array";
    let fault = must(
        phrase!["the brackets after ", code(&of)],
        "must hold",
        expected,
    );
    let found = match (condition, items.len()) {
        (Some(_), _) => phrase!["a condition"],
        (None, 0) => phrase!["nothing"],
        (None, n) => phrase![count(n, "part", "parts")],
    };
    Ok(fault.found(found).hint(hint))
}

fn if_operand() -> Phrase {
    phrase!["an ", Part::Token("if"), " as an operand"]
}

fn logics(items: &[ParsedExpr], place: ExprPlace) -> Result<Vec<Logic>, Box<ParseFault>> {
    items.iter().map(|x| logic(x, place)).collect()
}

/// The token as a message names it.
impl From<&TokenFound> for Part {
    fn from(t: &TokenFound) -> Part {
        match t {
            TokenFound::Number => Part::Words("a number"),
            TokenFound::String => Part::Words("a string"),
            TokenFound::Name(n) => Part::Name(n.to_string()),
            TokenFound::Punctuation(p) => Part::Token(p),
            TokenFound::Rationale => Part::Token("///"),
            TokenFound::EndOfLine => Part::Words("the end of the line"),
            TokenFound::EndOfText => Part::Words("the end of the text"),
            // A token that a later version of the parser adds.
            _ => Part::Words("another part of the text"),
        }
    }
}

/// What the grammar takes in an expression of `place`, as a message names it.
fn expected(e: Expected, place: ExprPlace) -> Phrase {
    match e {
        Expected::OperatorOrEnd => "an operator, or end".into(),
        Expected::ClosingParenthesis => {
            phrase!["a closing ", Part::Token(")")]
        }
        Expected::ClosureParameter => {
            phrase!["the name of an item, such as ", Part::Token("|v| v > 0")]
        }
        Expected::ClosureBar => phrase![
            Part::Token("|"),
            " to close the name of the item, as in ",
            Part::Token("|v| v > 0")
        ],
        // `.result` stands in a guarantee alone.
        Expected::DottedName if place == ExprPlace::Rule => {
            phrase![Part::Token(".x"), " or ", Part::Token(".result")]
        }
        Expected::DottedName => Part::Token(".x").into(),
        Expected::NameAfterDot => phrase!["a name after ", Part::Token(".")],
        Expected::NameAfterAt => phrase!["the name of a session's value after ", Part::Token("@")],
        Expected::CommaOrClosingParenthesis => {
            phrase![Part::Token(","), " or ", Part::Token(")")]
        }
        Expected::CommaOrClosingBracket => phrase![Part::Token(","), " or ", Part::Token("]")],
        Expected::ItemAfterComma => "another item after the comma".into(),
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
        Expected::CallAfterPipe => {
            phrase!["a call after ", Part::Token("|>")]
        }
        Expected::Operand => "a value, such as a name, a number, or a string".into(),
        Expected::Type => phrase![
            "the name of a type, such as ",
            Part::Token("double"),
            " or ",
            Part::Token("Array<double>")
        ],
        Expected::CommaOrClosingAngle => phrase![Part::Token(","), " or ", Part::Token(">")],
        Expected::LimitName => phrase![
            "the name of a limit, such as ",
            Part::Token("min"),
            " in ",
            Part::Token("double(min = 0.0)")
        ],
        Expected::EqualsAfterLimit => phrase![Part::Token("="), " and the value of the limit"],
        Expected::LimitValue => phrase![
            "a number, a string, ",
            Part::Token("true"),
            ", ",
            Part::Token("false"),
            ", or a list of them"
        ],
        _ => "another part of an expression".into(),
    }
}

/// The fault of `kind`, or the worded refusal of the conversion of a tree among its
/// facts.
fn fault(kind: &ParseErrorKind, place: ExprPlace) -> Result<Fault, Box<ParseFault>> {
    use ParseErrorKind as K;
    let number = "a number";
    Ok(match kind {
        K::TextTooLong => must("the text", "must be", "of at most 4,294,967,295 bytes"),
        K::LeadingZero => must(
            number,
            "must be",
            "written without a zero before its digits",
        ),
        K::FractionDigitsMissing => {
            must(number, "must have", "digits after its decimal point").hint(write("1.0"))
        }
        K::ExponentDigitsMissing => must(
            number,
            "must have",
            phrase![
                "digits after its ",
                Part::Token("e"),
                ", such as ",
                Part::Token("1e5")
            ],
        ),
        K::NumberSuffixed => must(
            number,
            "must be",
            "written in digits with at most one point, without letters after it",
        )
        .hint(phrase![
            "write ",
            Part::Token("2 * x"),
            " for ",
            Part::Token("2x")
        ]),
        K::NumberOfOtherBase { base, value } => {
            let base = match base {
                2 => "in base 10, not in base 2",
                8 => "in base 10, not in base 8",
                _ => "in base 10, not in base 16",
            };
            let fault = must(number, "must be written", base);
            match value {
                Some(value) => fault.hint(phrase![
                    "write ",
                    Part::Expr(Box::new(Logic::Integer(*value)))
                ]),
                None => fault,
            }
        }
        K::LeadingDigitMissing => must(number, "must start with", "a digit").hint(phrase![
            "write ",
            Part::Token("0.5"),
            " for ",
            Part::Token(".5")
        ]),
        K::LogicalOperatorIncomplete { op } => {
            let (one, two, example) = if *op == Operator::And {
                ("&", "&&", "a && b")
            } else {
                ("|", "||", "a || b")
            };
            let written = phrase!["written ", Part::Token(two)];
            must(Part::Token(one), "must be", written).hint(write(example))
        }
        K::CharacterUnexpected => must(
            "the text",
            "must go on with",
            "a name, a number, a string, an operator, or a bracket",
        )
        .found("another character"),
        K::SlashesDoubled => Fault::required(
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
        K::EscapeInvalid { in_name: true } => must(
            "a backslash in a name",
            "must stand",
            "before another backslash or a backtick",
        )
        .hint(phrase![
            "write ",
            Part::Token("\\\\"),
            " for a backslash itself"
        ]),
        K::EscapeInvalid { in_name: false } => must(
            phrase!["a backslash in a string"],
            "must start",
            phrase!["one of the escapes ", Part::Token(ESCAPES)],
        )
        .hint(phrase![
            "write ",
            Part::Token("\\\\"),
            " for a backslash itself"
        ]),
        K::UnicodeEscapeInvalid => must(
            Part::Token("\\u{...}"),
            "must hold",
            phrase![
                "the code of a Unicode character in hexadecimal digits, such as ",
                Part::Token("\\u{e9}")
            ],
        ),
        K::ControlCharacterUnescaped { in_name: true } => must(
            "a name in backticks",
            "must hold",
            "no tab, no line break, and no other control character",
        ),
        K::ControlCharacterUnescaped { in_name: false } => must(
            "a tab, a line break, or another control character",
            "must be",
            "written in a string as an escape",
        )
        .hint(phrase![
            "write ",
            Part::Token("\\t"),
            " for a tab, or ",
            Part::Token("\\n"),
            " for a line break"
        ]),
        K::QuoteUnclosed => must(
            "a string, or a name in backticks,",
            "must end with",
            "the mark that it starts with",
        ),
        K::PassageOpen { quotes, lines } => {
            let mark = code(&"\"".repeat(*quotes as usize));
            let ends = phrase!["a line that holds ", mark.clone(), " alone"];
            let fault = must("a passage of prose", "must end with", ends);
            let hint = phrase!["write ", mark, " on a line of its own after the passage"];
            fault.hint(match &**lines {
                [_] | [] => hint,
                lines => {
                    let lines = lines.iter().map(|n| Part::Integer(i128::from(*n)));
                    let marks = Part::Series(lines.collect(), "and");
                    phrase![
                        Part::Group(hint.0),
                        "; marks stand on the lines ",
                        marks,
                        ", and each passage needs two of them"
                    ]
                }
            })
        }
        K::PassageMisplaced => must(
            code("\"\"\""),
            "must stand",
            "alone on its line, between two statements, before and after a passage of prose",
        )
        .hint(phrase![
            "write a string between two ",
            code("\""),
            ", and ",
            Part::Token("\\n"),
            " for a line break in it"
        ]),
        K::Unexpected {
            expected: Expected::EndOfType,
            found: f,
        } => must("the text", "must end", "after the type")
            .found(phrase!["go on with ", Part::from(f)]),
        K::Unexpected {
            expected:
                e @ (Expected::Type
                | Expected::CommaOrClosingAngle
                | Expected::LimitName
                | Expected::EqualsAfterLimit
                | Expected::LimitValue),
            found: f,
        } => must("a type", "must go on with", expected(*e, place)).found(f),
        K::Unexpected {
            expected: e,
            found: f,
        } => {
            let fault = must("the text", "must go on with", expected(*e, place)).found(f);
            match (e, f) {
                (Expected::DottedName, TokenFound::Name(n)) => fault.hint(phrase![
                    "write ",
                    Part::Token(".x"),
                    " for each item, or ",
                    Part::Name(n.to_string()),
                    " without its dot for a name"
                ]),
                _ => fault,
            }
        }
        K::IfOperandUnparenthesized { .. } => {
            must(if_operand(), "must have", "parentheses").hint(write("(if a { b } else { c })"))
        }
        K::OperatorBeforePipe { .. } => must(
            Part::Token("|>"),
            "must have",
            "one value before it, not an operation",
        )
        .hint(phrase![
            "write the operation in parentheses, as in ",
            Part::Token("(x + 1) |> abs()")
        ]),
        K::PipedNameWithoutCall { name } => must(
            Part::Name(name.to_string()),
            "must have",
            phrase![
                "parentheses after it, as every function after ",
                Part::Token("|>")
            ],
        ),
        K::ElementNotOne { of, items } => element_not_one(of, items, place)?,
        K::PrefixPlus => must(Part::Token("+"), "must stand", "between two values")
            .hint(phrase!["write the value without ", Part::Token("+")]),
        K::LevelsUnnamed { ty, levels } => {
            let levels = CallExpr::Vector(levels.iter().map(|l| CallExpr::from(&**l)).collect());
            let written = CallExpr::Call {
                function: ty.to_string(),
                arguments: vec![("levels".to_string(), levels)],
            };
            must(
                phrase!["the levels of ", Part::Token(ty)],
                "must be",
                phrase!["in a list after the name ", Part::Token("levels")],
            )
            .hint(phrase!["write ", Part::Call(Box::new(written))])
        }
        K::ComparisonChained { first, next_op, .. } if is_array_type(first, *next_op) => must(
            phrase!["a type, such as ", Part::Token("Array<double>"), ","],
            "must be",
            phrase![
                "in ",
                Part::Token("types"),
                " of ",
                Part::Function("R8::set"),
                ", or after the name of a field or a parameter, not in a calculation"
            ],
        )
        .hint(phrase![
            "to change the type of a column, write it as in ",
            Part::Token("labs |> set(types = {age: double(allow_missing = true)})")
        ]),
        K::ComparisonChained {
            first,
            next_op,
            last,
        } => {
            let b = logic(
                first.at(&[1]).expect("a comparison has two operands"),
                place,
            )?;
            let last = match last {
                Some(last) => logic(last, place)?,
                None => Logic::Path(FieldPath::new(&["c"]).expect("a name")),
            };
            chained(logic(first, place)?, *next_op, b, last)
        }
        K::NegationAmbiguous {
            negation,
            op,
            right,
        } => negation_ambiguous(logic(negation, place)?, *op, logic(right, place)?),
        K::CoalesceAmbiguous { operand, readings } => {
            let mut hint = phrase!["write "];
            for (i, x) in readings.iter().enumerate() {
                hint.0.extend((i > 0).then(|| Part::from(" or ")));
                hint.0.push(Part::Expr(Box::new(logic(x, place)?)));
            }
            Fault::required(
                Shape::Form,
                phrase![
                    Part::Expr(Box::new(logic(operand, place)?)),
                    " beside ",
                    Operator::Coalesce
                ],
                "must have",
                "parentheses",
            )
            .hint(hint)
        }
        K::IfWithoutElse { branches } => {
            let mut args = Vec::with_capacity(2 * branches.len());
            for (condition, value) in branches {
                args.extend([logic(condition, place)?, logic(value, place)?]);
            }
            let refs: Vec<&Logic> = args.iter().collect();
            let Fault::Wrong { hint, .. } = if_without_else(&refs, place) else {
                unreachable!("the fault of an `if` is a requirement")
            };
            let last = phrase!["an ", Part::Token("else"), " with its last value"];
            must(Operator::If, "must have", last).hint_of(hint)
        }
        K::TooDeep | K::RecursionLimitExceeded => crate::rules::too_deep_fault(),
        K::ValCall => Fault::required(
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
        K::FunctionUnknown { name } => unknown_function(name, place),
        K::FunctionRenamed { name, op, args } => {
            // A cell is missing, where a field of a value can be left out.
            let op = match op {
                Operator::IsNull if place != ExprPlace::Rule => Operator::IsNa,
                op => *op,
            };
            let hint = match args.is_empty() {
                true => None,
                false => Some(phrase![
                    "write ",
                    Part::Expr(Box::new(call(op, logics(args, place)?)))
                ]),
            };
            let written = match name.starts_with(char::is_alphabetic) {
                true => format!("{name}()"),
                false => name.to_string(),
            };
            Fault::required(
                Shape::Form,
                code(&written),
                "must be",
                phrase!["written ", op],
            )
            .hint_of(hint)
        }
        K::NothingAsOperand => Fault::required(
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
        K::MissingWordForeign { word } => Fault::required(
            Shape::Form,
            Part::Name(word.to_string()),
            "must be",
            phrase!["written ", Part::Token("missing")],
        )
        .hint(phrase![
            "write ",
            Part::Token("missing"),
            " for the value, ",
            Part::Token("is_missing(x)"),
            " to test whether ",
            Part::Token("x"),
            " is missing, or a column of that name in backticks"
        ]),
        K::NaRmAsFunction { name, args } => {
            let example = call(
                Operator::Sum,
                vec![call(Operator::NaRm, logics(args, place)?)],
            );
            Fault::required(
                Shape::Form,
                Part::Token(name),
                "must be",
                phrase![
                    Part::Token("skip_missing = true"),
                    ", the last argument of an aggregate"
                ],
            )
            .hint(phrase!["write ", Part::Expr(Box::new(example))])
        }
        K::NaRmNotLast { op } => na_rm_fault(*op, "the last argument"),
        K::NaRmRepeated { op } => na_rm_fault(*op, "given once"),
        K::NaRmNotAllowed { op, name } => must(
            *op,
            "must be",
            phrase!["written without ", Part::Token(name)],
        ),
        K::NaRmRenamed {
            op,
            value,
            operands,
        } => {
            let operands = logics(operands, place)?;
            let example = match value.kind() {
                ParsedExprKind::Bool(false) => call(*op, operands),
                _ => call(*op, vec![call(Operator::NaRm, operands)]),
            };
            Fault::required(
                Shape::Form,
                Part::Token("na_rm"),
                "must be",
                phrase!["written ", Part::Token("skip_missing")],
            )
            .hint(phrase!["write ", Part::Expr(Box::new(example))])
        }
        K::NaRmNotLogical { op, value } => {
            skip_missing_fault(*op, Part::Expr(Box::new(logic(value, place)?)))
        }
        K::ArgumentNameRequired { op, name, args } => {
            let written = call(*op, logics(args, place)?);
            must(
                Part::Name((*name).to_string()),
                "must be",
                "given by its name, once, after the other arguments",
            )
            .hint(phrase!["write ", Part::Expr(Box::new(written))])
        }
        K::ArgumentRenamed { op, name, to, args } => {
            let written = call(*op, logics(args, place)?);
            must(
                Part::Name((*name).to_string()),
                "must be",
                phrase!["written ", Part::Name((*to).to_string())],
            )
            .hint(phrase!["write ", Part::Expr(Box::new(written))])
        }
        K::ArgumentNameNotAllowed { op, name } => {
            let named = named_arguments(*op).map_or(&[][..], |(names, _)| names);
            let skips = is_na_rm_allowed(*op).then_some("skip_missing");
            let names = operand_names(*op).iter().chain(named).copied().chain(skips);
            let names: Vec<_> = names.map(Part::Token).collect();
            if names.is_empty() {
                let subject = phrase!["each argument of ", *op];
                let found = phrase!["by the name ", Part::Name(name.to_string())];
                return Ok(must(subject, "must be", "given by position").found(found));
            }
            let mut one = Phrase::default();
            for (i, name) in names.iter().enumerate() {
                let before = match i {
                    0 => "",
                    _ if names.len() == 2 => " or ",
                    _ if i + 1 == names.len() => ", or ",
                    _ => ", ",
                };
                one.0.extend([before.into(), name.clone()]);
            }
            must(phrase!["the name of an argument of ", *op], "must be", one)
                .found(Part::Name(name.to_string()))
        }
        K::ArgumentPositionalAfterNamed => must(
            "an argument without a name",
            "must come",
            "before the arguments with names",
        )
        .hint("move it to the front, or write its name before it"),
        K::ArgumentRepeated { name } => must(
            phrase!["the argument ", Part::Token(name)],
            "must be",
            "given once, by its place or by its name",
        ),
        K::ArgumentMissing { op, name } => must(
            phrase!["the argument ", Part::Token(name), " of ", *op],
            "must be",
            "given too",
        ),
        K::InfixRequired { op, args } => {
            let infix = call(*op, logics(args, place)?);
            must(*op, "must be", "written between its two values")
                .hint(phrase!["write ", Part::Expr(Box::new(infix))])
        }
        K::EachPositionalAfterKey => must(
            phrase!["the names of ", Operator::Each],
            "must come",
            phrase!["before its other arguments"],
        )
        .hint(write("each(a, b, exclude = c)")),
        K::EachNameNotString => must(
            phrase!["a name in ", Operator::Each],
            "must be",
            "the name of a column",
        )
        .hint(write("each(a, b)")),
        K::EachKeyUnknown { key } => must(
            phrase!["an argument of ", Operator::Each],
            "must be",
            phrase!["one of ", Part::Token(EACH_ORDER)],
        )
        .found(Part::Name(key.to_string())),
        K::EachKeyOutOfOrder { key } => must(
            phrase![Part::Name(key.to_string()), " of ", Operator::Each],
            "must stand",
            phrase!["in the order ", Part::Token(EACH_ORDER)],
        ),
        K::EachNamesByKey { names } => {
            let names = match logic(names, place)? {
                Logic::Array(items) => items,
                one => [one].into(),
            };
            let each = vec![Logic::String("names".into()), Logic::Array(names)];
            Fault::required(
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
        K::EachValueNotStrings { key, value } => {
            let value = logic(value, place)?;
            let name = match &value {
                Logic::Path(p) => match p.names() {
                    [n] => Some(Logic::String(n.clone())),
                    _ => None,
                },
                _ => None,
            };
            let required = match &**key {
                "exclude" => "the name of a column or a list of names",
                _ => "a string or a list of strings",
            };
            let fault = Fault::required(
                Shape::Form,
                phrase![Part::Name(key.to_string()), " of ", Operator::Each],
                "must be",
                required,
            )
            .found(Part::Expr(Box::new(value)));
            match name {
                Some(name) => fault.hint(phrase!["write ", Part::Expr(Box::new(name))]),
                None => fault,
            }
        }
        K::TypedCallArgumentPositional => Fault::required(
            Shape::Form,
            "an argument of a typed function",
            "must be",
            phrase![
                "given by the name of its parameter, such as ",
                Part::Token("scaled(x = age)")
            ],
        ),
        K::TypedCallNameInvalid { name, .. } => Fault::required(
            Shape::Form,
            Part::Name(name.to_string()),
            "must be",
            "a name of letters, digits, and underscores that starts with a letter",
        ),
        K::IntegerOutOfRange => Fault::required(
            Shape::Form,
            "an integer",
            "must be",
            "from -2,147,483,647 to 2,147,483,647",
        )
        .hint(phrase![
            "for a larger number, write a double, such as ",
            Part::Token("3000000000.0")
        ]),
        K::NegativeZero { is_double } => {
            let zero = if *is_double { "0.0" } else { "0" };
            must("a zero", "must have", "no sign").hint(phrase!["write ", Part::Token(zero)])
        }
        K::DoubleNotFinite => must(
            number,
            "must be",
            "between -1.7976931348623157e308 and 1.7976931348623157e308",
        ),
        K::NameBackticksUnnecessary { name } if &**name == ".result" => dotted_ticked(".result"),
        K::NameBackticksUnnecessary { name } => Fault::required(
            Shape::Form,
            Part::Name(name.to_string()),
            "must be",
            "written without backticks",
        ),
        K::NameBackticksRequired { name } => Fault::required(
            Shape::Form,
            Part::Name(name.to_string()),
            "must be",
            "written in backticks, since it is a word of r8 or holds other characters than letters, digits, and underscores",
        ),
        K::PathNameInvalid { name } => {
            Fault::Read(ReadFault::Path(PathFound::Name(name.to_string())))
        }
        // An error that a later version of the parser adds.
        _ => must("the text", "must be", "an expression of r8"),
    })
}

fn unknown_function(name: &str, place: ExprPlace) -> Fault {
    let known: Vec<&str> = Operator::ALL
        .iter()
        .filter_map(|op| r8_spelling(*op, Form::Function))
        // `map()` and `filter()` read an array, and most places hold none.
        .filter(|f| is_expression_function(f))
        .collect();
    // A name near one that r8 writes otherwise, as `isna` is near `is_na`.
    let renamed = || {
        let key = nearest(name, Operator::ALL.iter().map(|op| op.as_str()))?;
        let op = Operator::ALL.iter().find(|op| op.as_str() == key)?;
        match op {
            Operator::IsNull if place != ExprPlace::Rule => {
                r8_spelling(Operator::IsNa, Form::Function)
            }
            op => r8_spelling(*op, Form::Function),
        }
    };
    Fault::Unknown {
        name: name.to_string(),
        among: Among::Operators,
        known: known.iter().take(8).map(|s| s.to_string()).collect(),
        total: known.len(),
        nearest: nearest(name, known.iter().copied())
            .or_else(renamed)
            .filter(|_| !rtemis_r8_parser::is_without_counterpart(name))
            .map(str::to_string),
    }
}

fn na_rm_fault(op: Operator, expected: impl Into<Phrase>) -> Fault {
    Fault::required(
        Shape::Form,
        phrase![Part::Token("skip_missing"), " of ", op],
        "must be",
        expected,
    )
}

/// The fault of the `skip_missing` of `op`, which is `found`, neither `true` nor
/// `false`.
pub(crate) fn skip_missing_fault(op: Operator, found: impl Into<Phrase>) -> Fault {
    let expected = phrase![Part::Token("true"), " or ", Part::Token("false")];
    na_rm_fault(op, expected).found(found)
}

/// Whether `first` and `>` after it are a type, such as `Array<double>`.
fn is_array_type(first: &ParsedExpr, next_op: Operator) -> bool {
    let is_array = |x: Option<&ParsedExpr>| {
        x.is_some_and(
            |x| matches!(x.kind(), ParsedExprKind::Path(n) if n.len() == 1 && &*n[0].0 == "Array"),
        )
    };
    let is_name =
        |x: Option<&ParsedExpr>| x.is_some_and(|x| matches!(x.kind(), ParsedExprKind::Path(_)));
    matches!(
        first.kind(),
        ParsedExprKind::Call {
            op: Operator::Lt,
            ..
        }
    ) && matches!(next_op, Operator::Gt | Operator::Ge)
        && is_array(first.at(&[0]))
        && is_name(first.at(&[1]))
}

/// `a < b < c`, refused with `a < b && b < c` as its suggestion.
fn chained(first: Logic, op2: Operator, b: Logic, last: Logic) -> Fault {
    let example = call(Operator::And, vec![first, call(op2, vec![b, last])]);
    Fault::required(
        Shape::Form,
        "a comparison of a comparison",
        "must have",
        "parentheses",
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
    Fault::required(
        Shape::Form,
        phrase![
            Part::Expr(Box::new(negation)),
            " as the left operand of ",
            Part::Token(sym)
        ],
        "must have",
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
    Fault::required(
        Shape::Form,
        Part::Token(name),
        "must be",
        "written without backticks",
    )
}
