//! The refusal of a declaration whose check finds problems,
//! `declaration_failed`: one line for each typed problem, worded in the
//! host's syntax, with the expression of a rule at the problem's path.

use super::check::DeclError;
use super::decl::{FunctionDef, RuleDef, TraitDef, VariantDef, VariantKind};
use super::document::TypeDef;
use super::logic::Logic;
use crate::diagnostic::Diagnostic;
use crate::diagnostic::messages::declaration::{DeclarationFailed, WorkflowChanged};
use crate::name::QualifiedName;
use crate::problem::Syntax;

/// The rules of a declaration, from which a problem at a rule's path shows
/// the expression there: the declaration's own rules, at `/rules/<i>`, and
/// those of its variants, at `/variants/<v>/rules/<i>`; and the names of a
/// trait's methods, which a problem at `/methods/<i>` states. A refused
/// declaration's rules move into it ([`crate::registry::Refused`]),
/// so that a declaration without problems keeps its rules alone.
#[derive(Debug, Clone, Default, PartialEq)]
pub struct RulesOf {
    /// The rules of the declaration: a struct, a table, or a function.
    pub rules: Vec<RuleDef>,
    /// The guarantees of a function, at `/ensures/<i>`.
    pub ensures: Vec<RuleDef>,
    /// The variants of an enum; a struct variant holds rules.
    pub variants: Vec<VariantDef>,
    /// The names of a trait's methods; none for a generic, whose name is its
    /// method's.
    pub methods: Vec<String>,
}

impl From<TypeDef> for RulesOf {
    fn from(def: TypeDef) -> RulesOf {
        match def {
            TypeDef::Struct(s) => RulesOf {
                rules: s.rules,
                ..RulesOf::default()
            },
            TypeDef::Table(t) => RulesOf {
                rules: std::sync::Arc::unwrap_or_clone(t).rules,
                ..RulesOf::default()
            },
            TypeDef::Enum(e) => RulesOf {
                variants: e.variants,
                ..RulesOf::default()
            },
        }
    }
}

impl From<FunctionDef> for RulesOf {
    fn from(def: FunctionDef) -> RulesOf {
        RulesOf {
            rules: def.rules,
            ensures: def.ensures,
            ..RulesOf::default()
        }
    }
}

impl From<&TraitDef> for RulesOf {
    fn from(def: &TraitDef) -> RulesOf {
        let methods = def.methods.iter().filter(|_| !def.generic);
        RulesOf {
            methods: methods.map(|m| m.name.to_string()).collect(),
            ..RulesOf::default()
        }
    }
}

/// `(name, problems, rules, syntax) -> refusal`: the refusal
/// `declaration_failed` of the declaration `qname` for its typed
/// `problems`, each worded in `syntax` ([`DeclError::message_in`]), with its
/// code and its path, which the rows of the record's `problems` hold; `None`
/// for no problems. A problem at a rule's path in `rules` shows the
/// expression there, and a name that a rule reads and that is no field in
/// scope, no typed parameter, or no column of the table
/// ([`crate::rules::Fault::variable`]) adds the call `val(name)`. A problem in
/// a trait's method states the method's name. Without `rules`, as for a record,
/// no line shows an expression or a method. Where the first problem is the
/// refusal of an argument, the refusal is that one, under its own code
/// ([`DeclError::own_record`]).
pub fn declaration_refusal(
    qname: &str,
    problems: &[DeclError],
    rules: Option<&RulesOf>,
    syntax: &dyn Syntax,
) -> Option<Diagnostic> {
    if let Some(own) = problems.first()?.own_record(syntax) {
        return Some(own);
    }
    let m = DeclarationFailed {
        qname: qname.to_string(),
        messages: problems.iter().map(|e| e.message_in(syntax)).collect(),
        codes: problems.iter().map(|e| e.code.to_string()).collect(),
        paths: problems.iter().map(|e| e.path.clone()).collect(),
        wheres: problems
            .iter()
            .map(|e| rules.map_or_else(String::new, |r| expression_at(&e.path, r, syntax)))
            .collect(),
        methods: problems
            .iter()
            .map(|e| {
                rules
                    .and_then(|r| method_at(&e.path, r))
                    .unwrap_or_default()
            })
            .collect(),
        variables: problems
            .iter()
            .map(|e| {
                e.fault
                    .as_ref()
                    .and_then(|f| f.variable())
                    .unwrap_or("")
                    .to_string()
            })
            .collect(),
    };
    Some(Diagnostic {
        problems: super::check::problem_rows(problems, syntax),
        ..Diagnostic::message(&m, syntax)
    })
}

/// `(workflow, changed, problems, syntax) -> refusal`: the refusal
/// `workflow_changed` of the workflow `qname`, whose steps do not fit the
/// current declarations of `changed`, for the `problems` that its check found.
pub(crate) fn workflow_changed_refusal(
    qname: &str,
    changed: &[QualifiedName],
    problems: &[DeclError],
    syntax: &dyn Syntax,
) -> Diagnostic {
    let m = WorkflowChanged {
        qname: qname.to_string(),
        changed: changed.iter().map(ToString::to_string).collect(),
        messages: problems.iter().map(|e| e.message_in(syntax)).collect(),
        codes: problems.iter().map(|e| e.code.to_string()).collect(),
        paths: problems.iter().map(|e| e.path.clone()).collect(),
    };
    Diagnostic {
        problems: super::check::problem_rows(problems, syntax),
        ..Diagnostic::message(&m, syntax)
    }
}

/// `(path, rules, syntax) -> text`: the expression of a rule that a
/// problem's `path` names, written in `syntax`, or `""` for a path in no
/// rule. The path is `[/variants/<v>]/rules/<i>/(invariant|when)[/...]`, or
/// `/ensures/<i>/(invariant|when)[/...]` for a guarantee, relative to the declaration. A path that ends at a field read, `.../val`
/// after an operand's position, names the operation that reads the field;
/// a path that ends at an operator, or at another member that is no
/// position, names the operation that holds it.
fn expression_at(path: &str, rules: &RulesOf, syntax: &dyn Syntax) -> String {
    let Some((rule, mut segments)) = rule_at(path, rules) else {
        return String::new();
    };
    let is_position = |s: &str| !s.is_empty() && s.bytes().all(|b| b.is_ascii_digit());
    let n = segments.len();
    if n >= 3 && matches!(segments[n - 1], "val" | "element") && is_position(segments[n - 2]) {
        // The condition of `all()` and `any()` stands in a closure, `1/closure/1`.
        let of_closure = n >= 5 && segments[n - 3] == "closure";
        segments.truncate(if of_closure { n - 5 } else { n - 3 });
    }
    match segments.last() {
        None => return String::new(),
        Some(&last) if !is_position(last) && last != "invariant" && last != "when" => {
            segments.pop();
        }
        Some(_) => {}
    }
    let Some((&part, steps)) = segments.split_first() else {
        return String::new();
    };
    let root = match part {
        "invariant" => Some(&rule.invariant),
        "when" => rule.when.as_ref(),
        _ => None,
    };
    root.and_then(|e| subexpression(e, steps))
        .map_or_else(String::new, |e| crate::rules::text::text_in(&e, syntax))
}

/// The name of the trait's method that `path` is in: `/methods/<i>[/...]`.
fn method_at(path: &str, rules: &RulesOf) -> Option<String> {
    let i = path.strip_prefix("/methods/")?.split('/').next()?;
    rules.methods.get(i.parse::<usize>().ok()?).cloned()
}

/// The rule that `path` names in `rules`, and the segments of the path from
/// its member `invariant` or `when` on; `None` for a path in no rule.
fn rule_at<'r, 'p>(path: &'p str, rules: &'r RulesOf) -> Option<(&'r RuleDef, Vec<&'p str>)> {
    let segments: Vec<&str> = path.strip_prefix('/')?.split('/').collect();
    let index = |s: &str| s.parse::<usize>().ok();
    let (own, rest): (&[RuleDef], &[&str]) = match segments.as_slice() {
        ["variants", v, rest @ ..] => match &rules.variants.get(index(v)?)?.kind {
            VariantKind::Struct { rules, .. } => (rules, rest),
            _ => return None,
        },
        rest @ ["ensures", ..] => (&rules.ensures, rest),
        rest => (&rules.rules, rest),
    };
    match rest {
        ["rules" | "ensures", i, part, ..] if *part == "invariant" || *part == "when" => {
            Some((own.get(index(i)?)?, rest[2..].to_vec()))
        }
        _ => None,
    }
}

/// The subexpression of `e` at `steps`, each a call's operator followed by
/// an operand's position, an array's position, or `val` followed by a
/// position of a field path, whose name it gives as a string.
fn subexpression(e: &Logic, steps: &[&str]) -> Option<Logic> {
    let index = |s: Option<&&str>| s?.parse::<usize>().ok();
    match (e, steps) {
        (_, []) => Some(e.clone()),
        (Logic::Call { op, args }, [token, rest @ ..])
            if *token == crate::problem::pointer_token(op.as_str()) =>
        {
            subexpression(args.get(index(rest.first())?)?, rest.get(1..)?)
        }
        (Logic::Closure(c), ["closure", "1", rest @ ..]) => subexpression(c.body(), rest),
        (Logic::Array(items), [i, rest @ ..]) => subexpression(items.get(index(Some(i))?)?, rest),
        (Logic::Element(_), ["element"]) | (Logic::Source(_), ["source"]) => Some(e.clone()),
        (Logic::Path(p), ["val", i]) => {
            Some(Logic::String(p.names().get(index(Some(i))?)?.clone()))
        }
        _ => None,
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::ir::logic::{FieldPath, Operator};
    use crate::name::Name;
    use crate::problem::r::RSyntax;

    fn field(name: &str) -> Logic {
        Logic::Path(FieldPath::new(&[name]).expect("a path"))
    }

    fn call(op: &str, args: Vec<Logic>) -> Logic {
        Logic::Call {
            op: Operator::parse(op).expect("an operator"),
            args: args.into(),
        }
    }

    fn rule(invariant: Logic, when: Option<Logic>) -> RuleDef {
        RuleDef {
            id: None,
            invariant,
            when,
            description: None,
            inherited_from: None,
        }
    }

    /// `a < b && b < c`, with `when` of `a > 0`.
    fn rules() -> Vec<RuleDef> {
        vec![rule(
            call(
                "and",
                vec![
                    call("<", vec![field("a"), field("b")]),
                    call("<", vec![field("b"), field("c")]),
                ],
            ),
            Some(call(">", vec![field("a"), Logic::Integer(0)])),
        )]
    }

    fn at(path: &str, rules: &RulesOf) -> String {
        expression_at(path, rules, &RSyntax)
    }

    /// The two rules of the expression that a problem shows: a path that
    /// ends at an operator names that operation, `rule_type at
    /// /rules/0/invariant/===` showing `k == "B"`; a path that ends at a
    /// field read names the operation that reads it.
    #[test]
    fn a_path_shows_the_operation_at_an_operator_and_the_operation_that_reads_a_field() {
        let rs = rules();
        let r = RulesOf {
            rules: rs.clone(),
            ..RulesOf::default()
        };
        let whole = crate::rules::text::text_in(&rs[0].invariant, &RSyntax);
        let second = "b < c";
        // A path that ends at an operator.
        assert_eq!(at("/rules/0/invariant/and", &r), whole);
        // A guarantee's, in a list of its own.
        assert_eq!(at("/ensures/0/invariant/and", &r), "");
        let g = RulesOf {
            ensures: rs.clone(),
            ..RulesOf::default()
        };
        assert_eq!(at("/ensures/0/invariant/and", &g), whole);
        assert_eq!(at("/rules/0/invariant/and/1/<", &r), second);
        // A path that ends at a field read.
        assert_eq!(at("/rules/0/invariant/and/1/</0/val", &r), second);
        assert_eq!(at("/rules/0/invariant/and/0/</1/val", &r), "a < b");
        // A path that ends at an operand's position, and at the rule's parts.
        assert_eq!(at("/rules/0/invariant/and/1", &r), second);
        assert_eq!(at("/rules/0/invariant", &r), whole);
        assert_eq!(at("/rules/0/when/>/0/val", &r), "a > 0L");
        // A member that is no position, after an operand, names that operand.
        assert_eq!(at("/rules/0/invariant/and/1/na_rm", &r), second);
        // Paths in no rule, or past the expression.
        for path in [
            "/name",
            "/rules/1/invariant",
            "/rules/0/description",
            "/rules/0/invariant/or/0",
            "/rules/0/invariant/and/2",
            "/fields/0/rules/0/invariant",
        ] {
            assert_eq!(at(path, &r), "", "{path}");
        }

        // `k === "B"`, as the golden file of R's messages shows it.
        let eq = vec![rule(
            call("===", vec![field("k"), Logic::String("B".into())]),
            None,
        )];
        let r = RulesOf {
            rules: eq.clone(),
            ..RulesOf::default()
        };
        assert_eq!(at("/rules/0/invariant/===", &r), "k == \"B\"");
        assert_eq!(at("/rules/0/when", &r), "");
    }

    #[test]
    fn a_variant_shows_its_own_rules() {
        let rs = rules();
        let variants = [
            VariantDef {
                name: Name::new("Unit").expect("a name"),
                description: String::new(),
                kind: VariantKind::Unit,
            },
            VariantDef {
                name: Name::new("Pair").expect("a name"),
                description: String::new(),
                kind: VariantKind::Struct {
                    fields: Vec::new(),
                    rules: rs.clone(),
                },
            },
        ];
        let r = RulesOf {
            variants: variants.into(),
            ..RulesOf::default()
        };
        assert_eq!(at("/variants/1/rules/0/invariant/and/1/<", &r), "b < c");
        assert_eq!(at("/variants/0/rules/0/invariant", &r), "");
        assert_eq!(at("/rules/0/invariant", &r), "");
    }

    /// A type refused for its problems gives its rules back in the registry's
    /// outcome, from which the refusal shows the expression at each problem's
    /// path; a type without problems is registered with its rules, and the
    /// outcome holds none.
    #[test]
    fn a_refused_type_gives_back_its_rules_for_the_refusal() {
        let def = |name: &str, rules: Vec<RuleDef>| {
            TypeDef::Struct(crate::ir::StructDef {
                name: Name::new(name).expect("a name"),
                description: String::new(),
                version: 1,
                fields: Vec::new(),
                extends: None,
                rules,
                extensions: Default::default(),
            })
        };
        let registry = crate::registry::Registry::new();
        let ns = Name::new("pkg").expect("a name");
        let out = registry
            .declare_type_for(&ns, "", def("S", rules()))
            .expect("a check");
        assert!(!out.problems.is_empty());
        let refused = out.refused.as_ref().expect("the refused type");
        assert_eq!(refused.name.to_string(), "pkg::S");
        assert_eq!(refused.rules.rules, rules());
        let d = out.refusal(&RSyntax).expect("the refusal");
        let text = d.headline + &d.detail.unwrap_or_default();
        assert!(text.contains("Declaration of `pkg::S` failed"), "{text}");
        assert!(text.contains("\n  in `"), "{text}");
        let out = registry
            .declare_type(&ns, def("T", Vec::new()))
            .expect("a check");
        assert!(out.refused.is_none() && out.refusal(&RSyntax).is_none());
    }

    /// Each problem is one line of its message in the host's syntax, its
    /// code, and its path, then the expression at its path; without the
    /// rules, no line shows an expression.
    #[test]
    fn the_refusal_lists_each_typed_problem_with_its_expression() {
        let rs = rules();
        let r = RulesOf {
            rules: rs.clone(),
            ..RulesOf::default()
        };
        let problems = [
            DeclError::not_read("at line 1"),
            DeclError::of_kind(
                "/rules/0/invariant/and/1/<",
                crate::ir::decl_error::DeclErrorKind::DuplicateRuleId { id: "R".into() },
            ),
        ];
        let d = declaration_refusal("pkg::S", &problems, Some(&r), &RSyntax).expect("a refusal");
        assert_eq!(d.code, "declaration_failed");
        let text = d.headline.clone() + &d.detail.clone().unwrap_or_default();
        assert!(text.contains("Declaration of `pkg::S` failed"), "{text}");
        assert!(
            text.contains("the declaration does not read: at line 1 [declaration_not_read]"),
            "{text}"
        );
        assert!(text.contains("\n  in `b < c`"), "{text}");
        let d = declaration_refusal("pkg::S", &problems, None, &RSyntax).expect("a refusal");
        let text = d.headline + &d.detail.unwrap_or_default();
        assert!(!text.contains("  in `"), "{text}");
        // A problem in a trait's method states the method.
        let of = RulesOf {
            methods: vec!["fit".into(), "score".into()],
            ..RulesOf::default()
        };
        let at = |path| [DeclError::not_read_at(path, "no type")];
        let text = |path| {
            let d =
                declaration_refusal("pkg::T", &at(path), Some(&of), &RSyntax).expect("a refusal");
            d.headline + &d.detail.unwrap_or_default()
        };
        assert!(text("/methods/1/params/0").ends_with("\n  in the method `score`"));
        assert!(!text("/tag").contains("method"));
    }
}
