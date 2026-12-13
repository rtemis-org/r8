//! What a rule's expression gets wrong ([`Fault`]), from which the sentence of
//! a [`super::RuleError`] and the lines Expected and Received of its record
//! are worded.
//!
//! spec: R8/class-system#validation-messages

/// The most names that Expected lists.
const LISTED: usize = 8;

/// Where a name is looked up.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum Among {
    /// The fields in scope of a rule of a value.
    Fields,
    /// The columns of the table whose rows the expression reads.
    Columns,
    /// The columns of the table, which `each()` names by strings.
    NamedColumns,
    /// The columns of a table that a field holds.
    FieldColumns,
    /// The fields of a struct, by its qualified name.
    StructFields(String),
    /// The fields of the variants of an enum, by its qualified name.
    VariantFields(String),
    /// The variants of an enum, by its qualified name.
    Variants(String),
    /// The registered typed functions.
    Functions,
    /// The parameters of a typed function, by its qualified name.
    Parameters(String),
    /// The operators of rules.
    Operators,
    /// The levels of a factor column, by the column's name.
    Levels(String),
}

/// The shape of a fault that is not an unknown name.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Shape {
    /// An operand of a type that its operator does not take.
    Operand,
    /// A number of operands that the operator does not take.
    Arity,
    /// A part of the expression in a form that rules do not read.
    Form,
    /// An operation that its place in the expression does not take.
    Place,
}

/// What a rule's expression gets wrong.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum Fault {
    /// A name that is none of the names where it is looked up.
    Unknown {
        /// The name, as the expression writes it.
        name: String,
        /// Where the name is looked up.
        among: Among,
        /// The names there, which Expected lists; empty where none are listed.
        known: Vec<String>,
        /// The name of `known` nearest to `name`.
        nearest: Option<String>,
    },
    /// A part of the expression other than what its place takes. The sentence
    /// is `subject verb expected, found found; hint`.
    Wrong {
        /// The fault's shape.
        shape: Shape,
        /// The operator, operand, or part that the sentence is about, such as
        /// `` `nchar` ``.
        subject: String,
        /// The verb of the sentence, such as `takes` or `is`.
        verb: &'static str,
        /// What the place takes, such as `a string`.
        expected: String,
        /// What the expression holds, such as `a number`.
        found: Option<String>,
        /// How to write the expression instead.
        hint: Option<String>,
    },
}

impl Fault {
    /// An unknown name among `known`, with the nearest of them.
    pub fn unknown<'a>(
        name: &str,
        among: Among,
        known: impl IntoIterator<Item = &'a str>,
    ) -> Fault {
        let known: Vec<String> = known.into_iter().map(str::to_string).collect();
        let nearest = match among {
            Among::Levels(_) | Among::Operators | Among::Functions => None,
            _ => crate::name::nearest(name, known.iter().map(String::as_str)).map(str::to_string),
        };
        Fault::Unknown {
            name: name.to_string(),
            among,
            known,
            nearest,
        }
    }

    /// A fault of the shape `shape`: `subject verb expected`.
    pub fn wrong(
        shape: Shape,
        subject: impl Into<String>,
        verb: &'static str,
        expected: impl Into<String>,
    ) -> Fault {
        Fault::Wrong {
            shape,
            subject: subject.into(),
            verb,
            expected: expected.into(),
            found: None,
            hint: None,
        }
    }

    /// The fault with what the expression holds.
    pub fn found(mut self, what: impl Into<String>) -> Fault {
        if let Fault::Wrong { found, .. } = &mut self {
            *found = Some(what.into());
        }
        self
    }

    /// The fault with how to write the expression instead; a hint that begins
    /// with `; ` loses it.
    pub fn hint(mut self, text: impl Into<String>) -> Fault {
        let text: String = text.into();
        let text = text.strip_prefix("; ").unwrap_or(&text).to_string();
        if let Fault::Wrong { hint, .. } = &mut self
            && !text.is_empty()
        {
            *hint = Some(text);
        }
        self
    }

    /// The fault with each text of a [`Fault::Wrong`] passed through `f`, such
    /// as a host's writer of types.
    pub fn map_text(self, f: impl Fn(&str) -> String) -> Fault {
        match self {
            Fault::Wrong {
                shape,
                subject,
                verb,
                expected,
                found,
                hint,
            } => Fault::Wrong {
                shape,
                subject: f(&subject),
                verb,
                expected: f(&expected),
                found: found.as_deref().map(&f),
                hint: hint.as_deref().map(&f),
            },
            other => other,
        }
    }

    /// The sentence of the fault.
    pub fn sentence(&self) -> String {
        match self {
            Fault::Unknown {
                name,
                among,
                known,
                nearest,
            } => {
                let near = |of: &str| {
                    nearest
                        .as_ref()
                        .map(|n| format!("; the nearest {of} is `{n}`"))
                        .unwrap_or_default()
                };
                match among {
                    Among::Fields => format!("`{name}` is not a field in scope{}", near("field")),
                    Among::Columns | Among::NamedColumns => {
                        format!("`{name}` is not a column of the table{}", near("column"))
                    }
                    Among::FieldColumns => {
                        format!("`{name}` is not a column of this table{}", near("column"))
                    }
                    Among::StructFields(q) => {
                        format!("`{name}` is not a field of `{q}`{}", near("field"))
                    }
                    Among::VariantFields(q) => format!("no variant of `{q}` has a field `{name}`"),
                    Among::Variants(q) => {
                        format!("`{name}` is not a variant of `{q}`{}", near("variant"))
                    }
                    Among::Functions => format!("`{name}` is not a registered typed function"),
                    Among::Parameters(q) => {
                        format!("`{q}()` has no parameter `{name}`{}", near("parameter"))
                    }
                    Among::Operators => {
                        format!(
                            "`{name}` is not an operator of R8 rules{}",
                            near("operator")
                        )
                    }
                    Among::Levels(c) => {
                        let listed: Vec<String> =
                            known.iter().map(|l| format!("\"{l}\"")).collect();
                        format!(
                            "\"{name}\" is not a level of `{c}`, whose levels are {}",
                            listed.join(", ")
                        )
                    }
                }
            }
            Fault::Wrong {
                subject,
                verb,
                expected,
                found,
                hint,
                ..
            } => {
                let mut s = format!("{subject} {verb} {expected}");
                if let Some(f) = found {
                    s.push_str(&format!(", found {f}"));
                }
                if let Some(h) = hint {
                    s.push_str(&format!("; {h}"));
                }
                s
            }
        }
    }

    /// What the place takes, the line Expected of the fault's item.
    pub fn expected(&self) -> String {
        match self {
            Fault::Unknown { among, known, .. } => {
                let what = match among {
                    Among::Fields => "a field in scope".to_string(),
                    Among::Columns | Among::NamedColumns | Among::FieldColumns => {
                        "a column of the table".to_string()
                    }
                    Among::StructFields(q) => format!("a field of `{q}`"),
                    Among::VariantFields(q) => format!("a field of a variant of `{q}`"),
                    Among::Variants(q) => format!("a variant of `{q}`"),
                    Among::Functions => "a registered typed function".to_string(),
                    Among::Parameters(q) => format!("a parameter of `{q}()`"),
                    Among::Operators => "an operator of R8 rules".to_string(),
                    Among::Levels(c) => format!("a level of `{c}`"),
                };
                if known.is_empty() {
                    return what;
                }
                let quote = |n: &String| match among {
                    Among::Levels(_) => format!("\"{n}\""),
                    _ => format!("`{n}`"),
                };
                let mut listed: Vec<String> = known.iter().take(LISTED).map(quote).collect();
                if known.len() > LISTED {
                    listed.push(format!(
                        "and {}",
                        crate::problem::others(known.len() - LISTED)
                    ));
                }
                format!("{what}: {}", listed.join(", "))
            }
            Fault::Wrong { expected, .. } => expected.clone(),
        }
    }

    /// What the expression holds, the line Received of the fault's item.
    pub fn received(&self) -> String {
        match self {
            Fault::Unknown {
                name,
                among: Among::Levels(_),
                ..
            } => format!("\"{name}\""),
            Fault::Unknown { name, .. } => format!("`{name}`"),
            Fault::Wrong { subject, found, .. } => found.clone().unwrap_or_else(|| subject.clone()),
        }
    }

    /// The name the expression writes and the nearest name, which a rename of
    /// the expression's name gives.
    pub fn nearest(&self) -> Option<(&str, &str)> {
        match self {
            Fault::Unknown { name, nearest, .. } => nearest.as_deref().map(|n| (name.as_str(), n)),
            Fault::Wrong { .. } => None,
        }
    }

    /// The hint after the sentence.
    pub fn hint_text(&self) -> Option<&str> {
        match self {
            Fault::Wrong { hint, .. } => hint.as_deref(),
            Fault::Unknown { .. } => None,
        }
    }

    /// Whether the fault is a name that is no column of the table, which the
    /// host may hold as a variable of its own.
    pub fn is_unknown_column(&self) -> Option<&str> {
        match self {
            Fault::Unknown {
                name,
                among: Among::Columns,
                ..
            } => Some(name),
            _ => None,
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn an_unknown_column_names_the_nearest_and_lists_the_columns() {
        let f = Fault::unknown("wieght", Among::Columns, ["weight", "height", "sex"]);
        assert_eq!(
            f.sentence(),
            "`wieght` is not a column of the table; the nearest column is `weight`"
        );
        assert_eq!(
            f.expected(),
            "a column of the table: `weight`, `height`, `sex`"
        );
        assert_eq!(f.received(), "`wieght`");
    }

    #[test]
    fn a_wrong_operand_states_what_it_takes_and_found() {
        let f = Fault::wrong(Shape::Operand, "`nchar`", "takes", "a string").found("a number");
        assert_eq!(f.sentence(), "`nchar` takes a string, found a number");
        assert_eq!(f.expected(), "a string");
        assert_eq!(f.received(), "a number");
    }

    #[test]
    fn expected_lists_eight_names_and_counts_the_others() {
        let names: Vec<String> = (1..=10).map(|i| format!("c{i}")).collect();
        let f = Fault::unknown("zz", Among::Columns, names.iter().map(String::as_str));
        assert!(
            f.expected().ends_with("`c8`, and 2 others"),
            "{}",
            f.expected()
        );
    }
}
