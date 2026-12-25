//! A workflow of R: the body of a function, R's parse tree, to the tree of
//! lines that the core reads (`rtemis_r8::ir::build::Body`). The walk states
//! each form and what each name names where the function was made, and judges
//! nothing: the core refuses what no step holds and words each refusal. No line
//! is evaluated. R looks up the names and evaluates the constants, each once:
//! the calls of R8's words, such as `rule()` and `val()`, and a constructor,
//! `c()`, or `list()` whose arguments are values.

use extendr_api::prelude::*;
use extendr_ffi::backports::get_closure_env;
use extendr_ffi::{CAR, CDR, R_BaseEnv, R_compute_identical, Rboolean, SEXP, SEXPTYPE};
use rtemis_r8::diagnostic::Diagnostic;
use rtemis_r8::diagnostic::messages::declaration::{
    QuestionOutsideWorkflow, WorkflowAttributesLost, WorkflowDeclaredAgain, WorkflowNotRun,
    WorkflowRechecked,
};
use rtemis_r8::diagnostic::records::RecordHolder;
use rtemis_r8::identity::{Digest, ReachedKind, workflow_digest};
use rtemis_r8::ir::build::{
    Body, ConstantKind, ConstantSpec, DefaultValue, Form, Found, GivenArgument, Line, Observed,
    OtherForm, UnheldConstant, WorkflowSpec, check_workflow_call, condition_failed,
    condition_reads, workflow,
};
use rtemis_r8::ir::{CalcDef, DeclError, Logic};
use rtemis_r8::name::{Name, QualifiedName};
use rtemis_r8::problem::RSyntax;
use rtemis_r8::registry::Recheck;
use rtemis_r8::workflow_text::{HeldWorkflow, Unheld, unheld_line, unheld_mermaid, unheld_text};

use crate::builders::{
    Raised, body_spec, namespace_spec, refused_call, rules_spec, text_spec, type_spec, type_value,
};
use crate::declare::{ok_or_return, records_declared, refused, registry, registry_to_change};
use crate::diagnostic::received_of;
use crate::fieldtype::{deparse, field_type, in_dialect, is_atomic, logic, symbol_name};
use crate::irde::from_r;
use crate::params::{
    Reader, capture, constant_kind, constant_value, is_symbol, missing, pairs, params_list,
    qualified_name, try_eval,
};
use crate::reader::{member, one_string};
use crate::rview::{
    RView, attr, attr_string, inherits, is_null, list_elt, nil, sexptype, string_elt, strings,
    sym_class, sym_names, sym_r8_enum, sym_r8_function, sym_r8_method, sym_r8_name, sym_r8_trait,
    sym_r8_variant, sym_r8_workflow, symbol_of, xlen,
};
use crate::signature::defaults_of;
use crate::table::refusal;
use crate::words::{Called, TYPES, called, is_function, own_words, value_of, with_arguments};

type Constant = ConstantSpec<RView<'static>>;

/// The operators of R's parser that compute, compare, or combine values.
const OPERATORS: [&str; 20] = [
    "+", "-", "*", "/", "^", ":", "==", "!=", "<", ">", "<=", ">=", "&", "&&", "|", "||", "!", "~",
    "?", "<<-",
];

/// The pipes that R's parser keeps as operators.
const PIPES: [&str; 4] = ["%>%", "%<>%", "%T>%", "%$%"];

/// The walk of the body of one function.
struct Walk {
    /// The functions that the body calls, looked up where the function was made.
    r: Reader,
    /// R8's namespace.
    ns: SEXP,
    /// `list()` of base R.
    base_list: Option<Robj>,
    /// The names of the parameters and of the lines, which no lookup of an
    /// object reads: a lookup forces a promise or an active binding.
    own: Vec<String>,
    /// The line that the walk reads, the place of R's refusal of a constant.
    at: SEXP,
    /// The refusal that R raises for the first part of the body that has one:
    /// a word of R8 that finds another function, or a constant that R8 refuses.
    refused: Option<Robj>,
}

/// Whether `f` and `g` are one function, as `identical()` compares closures.
fn same(f: SEXP, g: SEXP) -> bool {
    f == g || unsafe { R_compute_identical(f, g, 16) } != Rboolean::FALSE
}

/// The name of an assignment's target, `None` for a part of a value.
fn target_name(x: SEXP) -> Option<String> {
    match sexptype(x) {
        SEXPTYPE::SYMSXP => Some(symbol_name(x)),
        SEXPTYPE::STRSXP => one_string(x),
        _ => None,
    }
}

/// The target and the value of an assignment, which R's parser writes with
/// `<-` or `=`, `->` as `<-`.
fn assignment(e: SEXP) -> Option<(SEXP, SEXP)> {
    let head = (sexptype(e) == SEXPTYPE::LANGSXP).then(|| unsafe { CAR(e) })?;
    let args = pairs(unsafe { CDR(e) });
    match args.as_slice() {
        [(_, to), (_, value)] if is_symbol(head, "<-") || is_symbol(head, "=") => {
            Some((*to, *value))
        }
        _ => None,
    }
}

/// The names that the assignments in `e` give, at any depth.
fn assigned(e: SEXP, out: &mut Vec<String>) {
    if sexptype(e) != SEXPTYPE::LANGSXP {
        return;
    }
    if let Some((to, _)) = assignment(e) {
        out.extend(target_name(to));
    }
    for (_, a) in pairs(e) {
        assigned(a, out);
    }
}

/// The words of R8 that write a constant, beside the type constructors.
const CONSTANTS: [&str; 4] = ["calc", "each", "rule", "val"];

/// The function of R8 that the head `head` of a call names, by itself or as
/// `R8::name`.
fn own_word(head: SEXP) -> Option<String> {
    match qualified_name(head) {
        Some([package, _, name]) => (package == "R8").then_some(name),
        None => (sexptype(head) == SEXPTYPE::SYMSXP).then(|| symbol_name(head)),
    }
}

/// `(expression, whether R evaluates it, names) -> name`: the first of `names`
/// that the evaluation of `e` reads. `rule()` and `calc()` keep their
/// expressions, whose names are columns, but for the arguments of `val()` and
/// `each()`.
fn first_read(e: SEXP, evaluated: bool, names: &[String]) -> Option<String> {
    if sexptype(e) == SEXPTYPE::SYMSXP {
        return Some(symbol_name(e)).filter(|n| evaluated && names.contains(n));
    }
    if sexptype(e) != SEXPTYPE::LANGSXP {
        return None;
    }
    let head = unsafe { CAR(e) };
    let word = own_word(head).unwrap_or_default();
    let evaluated = match word.as_str() {
        "rule" | "calc" => false,
        "val" | "each" => true,
        _ => evaluated,
    };
    // The name after `$` or `@` is a field's, and `::` names a package's object;
    // `quote()` reads nothing.
    let read = match word.as_str() {
        "$" | "@" => 1,
        "::" | ":::" | "quote" => 0,
        _ => usize::MAX,
    };
    let args = pairs(unsafe { CDR(e) }).into_iter().take(read);
    (args.map(|(_, a)| a).filter(|a| *a != missing())).find_map(|a| first_read(a, evaluated, names))
}

/// The kind of the values of the vector `x` without a class, which `c()`
/// coerces beside another; `None` where each is `NA`, which takes any kind.
fn combined_kind(x: SEXP) -> Option<ConstantKind> {
    match sexptype(x) {
        SEXPTYPE::LGLSXP => {
            let known = |i| unsafe { *extendr_ffi::LOGICAL(x).add(i) } != i32::MIN;
            (0..xlen(x)).any(known).then_some(ConstantKind::Logical)
        }
        _ if is_atomic(x) && xlen(x) > 0 => constant_kind(x),
        _ => None,
    }
}

/// The R value of a form that is one, `None` for any other.
fn r_value(form: &Form<Constant>) -> Option<SEXP> {
    match form {
        Form::Constant(ConstantSpec::Null) => Some(nil()),
        Form::Constant(ConstantSpec::Value { value, .. })
        | Form::List(_, Some(ConstantSpec::Value { value, .. })) => match value {
            RView::Whole(v) => Some(*v),
            _ => None,
        },
        _ => None,
    }
}

/// The kinds of the values of a form that `c()` combines.
fn kinds_of(form: &Form<Constant>) -> Vec<ConstantKind> {
    match form {
        Form::Constant(ConstantSpec::Value { kinds, .. }) if !kinds.is_empty() => kinds.clone(),
        form => r_value(form).and_then(combined_kind).into_iter().collect(),
    }
}

/// The parameters of a function without types, each with its default in R's
/// code; those of a primitive as `args()` gives them.
fn plain(f: SEXP) -> Found {
    let args = call!("args", unsafe { Robj::from_sexp(f) });
    let formals = args.and_then(|a| call!("formals", a)).unwrap_or_default();
    let of = |(n, d): (String, SEXP)| (n, (d != missing()).then(|| deparse(d)));
    Found::Plain((pairs(unsafe { formals.get() }).into_iter().map(of)).collect())
}

/// What the object `x` is to a workflow, by the class and the names that R8
/// gives it.
fn found_of(x: SEXP) -> Found {
    let name = |of: SEXP| QualifiedName::parse(&one_string(attr(x, of))?).ok();
    let known = if inherits(x, "r8_function") {
        name(sym_r8_function()).map(Found::Function)
    } else if inherits(x, "r8_generic") {
        name(sym_r8_trait()).and_then(|trait_name| {
            let method = one_string(attr(x, sym_r8_method()))?;
            Some(Found::Generic { trait_name, method })
        })
    } else if inherits(x, "r8_type") {
        name(sym_r8_name()).map(Found::Type)
    } else if inherits(x, "r8_variant_constructor") {
        let variant = one_string(attr(x, sym_r8_variant())).and_then(|v| Name::new(&v).ok());
        name(sym_r8_enum())
            .zip(variant)
            .map(|(q, v)| Found::Variant(q, v))
    } else if inherits(x, "r8_workflow") {
        name(sym_r8_workflow()).map(Found::Workflow)
    } else {
        None
    };
    known.unwrap_or_else(|| match is_function(x) {
        true => plain(x),
        false => Found::Object,
    })
}

impl Walk {
    /// The lines of `e`: those in its braces, or `e` alone.
    fn lines(&mut self, e: SEXP) -> Vec<Line<Constant>> {
        if sexptype(e) == SEXPTYPE::LANGSXP && is_symbol(unsafe { CAR(e) }, "{") {
            let lines = pairs(unsafe { CDR(e) });
            return lines.into_iter().map(|(_, l)| self.line(l)).collect();
        }
        vec![self.line(e)]
    }

    fn line(&mut self, e: SEXP) -> Line<Constant> {
        let (name, value) = match assignment(e) {
            Some((to, value)) => match target_name(to) {
                Some(name) => (Some(name), value),
                None => {
                    let text = deparse(e);
                    let form = Form::Other(OtherForm::Replacement(text.clone()));
                    let name = None;
                    return Line { name, form, text };
                }
            },
            None => (None, e),
        };
        let outer = std::mem::replace(&mut self.at, e);
        let form = self.form(value);
        self.at = outer;
        let text = deparse(value);
        Line { name, form, text }
    }

    fn form(&mut self, e: SEXP) -> Form<Constant> {
        match sexptype(e) {
            SEXPTYPE::SYMSXP if e == missing() => Form::Other(OtherForm::EmptyArgument),
            SEXPTYPE::SYMSXP => {
                let name = symbol_name(e);
                // A step or a parameter of the name comes before any object.
                let found = match self.own.contains(&name) {
                    true => Found::Nothing,
                    false => self.named(value_of(e, self.r.env)),
                };
                Form::Name(name, found)
            }
            SEXPTYPE::LANGSXP => self.call_form(e),
            // An object that code put into the body, as `bquote()` does.
            _ => Form::Constant(self.literal(e).unwrap_or_else(|| self.constant(e))),
        }
    }

    /// What a value found by its name is.
    fn named(&mut self, x: Option<Robj>) -> Found {
        x.map_or(Found::Nothing, |x| {
            let found = found_of(unsafe { x.get() });
            self.r.kept.push(x);
            found
        })
    }

    fn call_form(&mut self, e: SEXP) -> Form<Constant> {
        let head = unsafe { CAR(e) };
        let args = pairs(unsafe { CDR(e) });
        if let Some(name) = own_word(head)
            && (CONSTANTS.contains(&&*name) || TYPES.contains(&&*name))
        {
            return Form::Constant(self.word(e));
        }
        let word = match sexptype(head) {
            SEXPTYPE::SYMSXP => symbol_name(head),
            _ => String::new(),
        };
        let other = match (word.as_str(), args.as_slice()) {
            ("{", _) => return Form::Block(self.lines(e)),
            ("(", [(_, inner)]) => return Form::Block(vec![self.line(*inner)]),
            ("<-" | "=", _) => return Form::Block(vec![self.line(e)]),
            ("$", [(_, of), (_, field)]) if target_name(*field).is_some() => {
                let field = target_name(*field).unwrap_or_default();
                return Form::Member(Box::new(self.form(*of)), field);
            }
            ("if", [(_, condition), (_, then), rest @ ..]) => {
                return Form::If {
                    condition: self.condition(*condition),
                    then: Box::new(self.form(*then)),
                    otherwise: rest.first().map(|(_, o)| Box::new(self.form(*o))),
                };
            }
            ("::" | ":::" | "@", _) => {
                let x = self.object(e);
                // A variant without fields is a value.
                if let Some(v) = x.as_ref().map(|x| unsafe { x.get() })
                    && crate::value::is_value(v)
                {
                    self.r.kept.extend(x);
                    return Form::Constant(self.constant(v));
                }
                return Form::Name(deparse(e), self.named(x));
            }
            ("[" | "[[" | "$", _) => OtherForm::Index,
            ("for" | "while" | "repeat" | "break" | "next", _) => OtherForm::Loop,
            ("function", _) => OtherForm::Function,
            ("return", _) => OtherForm::Return,
            (op, _) if PIPES.contains(&op) => OtherForm::Pipe,
            (op, _) => {
                if let Some(constant) = self.literal(e) {
                    return Form::Constant(constant);
                }
                if !(OPERATORS.contains(&op) || op.starts_with('%') && op.ends_with('%')) {
                    return self.call(e, head, args);
                }
                OtherForm::Operator(op.to_string())
            }
        };
        Form::Other(other)
    }

    /// The call `e` of `head`, or the list that `list()` of base R writes.
    fn call(&mut self, e: SEXP, head: SEXP, args: Vec<(String, SEXP)>) -> Form<Constant> {
        let args: Vec<_> = (args.into_iter())
            .map(|(name, a)| GivenArgument {
                name: (!name.is_empty()).then_some(name),
                form: self.argument(a),
                text: deparse(a),
            })
            .collect();
        let f = self.r.called_function(head);
        let list = self.base_list.as_ref().map(|l| unsafe { l.get() });
        if is_symbol(head, "list") && f.is_some() && f == list {
            let whole = self.of_values(e, &args, unsafe { R_BaseEnv });
            return Form::List(args, whole);
        }
        Form::Call {
            function: match sexptype(head) {
                SEXPTYPE::SYMSXP => symbol_name(head),
                _ => deparse(head),
            },
            found: self.callee(head, f),
            args,
        }
    }

    /// What the head `head` of a call names, where `f` is the function that R
    /// finds for it.
    fn callee(&mut self, head: SEXP, f: Option<SEXP>) -> Found {
        if sexptype(head) != SEXPTYPE::SYMSXP {
            let x = match f {
                Some(f) => Some(unsafe { Robj::from_sexp(f) }),
                None => self.object(head),
            };
            return match x {
                Some(x) if self.is_question(unsafe { x.get() }) => Found::Question,
                // The name of a package's object that the package lacks.
                None if qualified_name(head).is_some() => Found::Nothing,
                None => Found::Object,
                x => self.named(x),
            };
        }
        if is_symbol(head, "question") {
            let own = value_of(head, self.ns).unwrap_or_default();
            // The refusal names the argument that holds the body.
            let found = called("workflow$fn", "fn", head, unsafe { own.get() }, self.r.env);
            if let Called::Refused(refusal) = found {
                self.refused.get_or_insert(refusal);
            }
            return Found::Question;
        }
        f.map_or(Found::Nothing, found_of)
    }

    fn is_question(&self, f: SEXP) -> bool {
        let own = value_of(
            unsafe { extendr_ffi::Rf_install(c"question".as_ptr()) },
            self.ns,
        );
        own.is_some_and(|own| same(f, unsafe { own.get() }))
    }

    /// The object that `pkg::name` or the variant that `Enum@Variant` names;
    /// `None` for another expression, which the walk evaluates in no part.
    fn object(&mut self, e: SEXP) -> Option<Robj> {
        if qualified_name(e).is_some() {
            return try_eval(e, self.r.env);
        }
        let args = (sexptype(e) == SEXPTYPE::LANGSXP && is_symbol(unsafe { CAR(e) }, "@"))
            .then(|| pairs(unsafe { CDR(e) }))?;
        let of = args.first().map(|(_, of)| *of)?;
        let own = sexptype(of) == SEXPTYPE::SYMSXP && self.own.contains(&symbol_name(of));
        let of = match sexptype(of) {
            SEXPTYPE::SYMSXP if !own => value_of(of, self.r.env),
            SEXPTYPE::LANGSXP if qualified_name(of).is_some() => try_eval(of, self.r.env),
            _ => None,
        }?;
        of.inherits("r8_enum_type")
            .then(|| try_eval(e, self.r.env))?
    }

    /// The constant that R's code writes: `NULL`, a number with its sign, a
    /// text, a logical, or `c()` of these.
    fn literal(&mut self, e: SEXP) -> Option<Constant> {
        match constant_value(&mut self.r, e).0 {
            DefaultValue::Null => Some(ConstantSpec::Null),
            DefaultValue::Constant {
                value: value @ RView::Whole(v),
                kinds,
            } => Some(ConstantSpec::Value {
                value,
                kinds,
                one: xlen(v) == 1,
                of: None,
                received: received_of(v),
            }),
            _ => None,
        }
    }

    /// An argument of a call or an item of a list: the call of a constructor or
    /// of `c()` whose own arguments are values is a constant there.
    fn argument(&mut self, a: SEXP) -> Form<Constant> {
        let form = self.form(a);
        let Form::Call { found, args, .. } = &form else {
            return form;
        };
        let head = unsafe { CAR(a) };
        let combines = is_symbol(head, "c") && self.r.called_function(head) == Some(self.r.base_c);
        if !combines && !matches!(found, Found::Type(_) | Found::Variant(..)) {
            return form;
        }
        let values: Vec<SEXP> = args.iter().filter_map(|a| r_value(&a.form)).collect();
        // `c()` drops the class of a date beside a value of another class.
        let class = |v: &SEXP| strings(attr(*v, sym_class()));
        let values: Vec<SEXP> = values.into_iter().filter(|v| !is_null(*v)).collect();
        if combines && values.windows(2).any(|v| class(&v[0]) != class(&v[1])) {
            return form;
        }
        let all = match combines {
            true => args.iter().flat_map(|a| kinds_of(&a.form)).collect(),
            false => Vec::new(),
        };
        match self.of_values(a, args, self.r.env) {
            // `c()` coerces the kinds of its values to one, which the core refuses.
            Some(ConstantSpec::Value {
                value,
                one,
                of,
                received,
                ..
            }) => Form::Constant(ConstantSpec::Value {
                value,
                kinds: all,
                one,
                of,
                received,
            }),
            Some(constant) => Form::Constant(constant),
            None => form,
        }
    }

    /// The constant that the call `e` gives in `env` where each of its
    /// arguments `args` is a value; `None` for another call.
    fn of_values(
        &mut self,
        e: SEXP,
        args: &[GivenArgument<Constant>],
        env: SEXP,
    ) -> Option<Constant> {
        let values: Vec<SEXP> = (args.iter())
            .map(|a| r_value(&a.form))
            .collect::<Option<_>>()?;
        let call = with_arguments(e, &values);
        Some(self.evaluated(unsafe { call.get() }, e, env))
    }

    /// The constant that the call `e` of a word of R8 gives.
    fn word(&mut self, e: SEXP) -> Constant {
        if let Some(name) = first_read(e, true, &self.own) {
            return ConstantSpec::Unheld(UnheldConstant::Reads(name));
        }
        match own_words("workflow$fn", e, self.r.env, self.ns) {
            Ok(None) => self.evaluated(e, e, self.r.env),
            Ok(Some(own)) => self.evaluated(unsafe { own.get() }, e, self.r.env),
            Err(refusal) => {
                self.refused.get_or_insert(refusal);
                ConstantSpec::Null
            }
        }
    }

    /// The constant that `call` gives in `env`, evaluated once, which the body
    /// writes as `written`. A refusal of R8's, such as that of `rule()`, is
    /// raised as it is; another error is the core's to word.
    fn evaluated(&mut self, call: SEXP, written: SEXP, env: SEXP) -> Constant {
        let out = self.r.run("constant", &[call, env, self.at]);
        if inherits(out, "condition") {
            let refusal = unsafe { Robj::from_sexp(out) };
            self.refused.get_or_insert(refusal);
            return ConstantSpec::Null;
        }
        match one_string(out) {
            Some(condition) => ConstantSpec::Failed {
                text: deparse(written),
                condition,
            },
            None => self.constant(list_elt(out, 0)),
        }
    }

    /// What the object `x` is as a constant.
    fn constant(&mut self, x: SEXP) -> Constant {
        if is_null(x) {
            return ConstantSpec::Null;
        }
        let read = |e: crate::irde::Error| e.problem_at("");
        if inherits(x, "r8_rule") {
            return ConstantSpec::Rule(from_r(x).map_err(read));
        }
        if inherits(x, "r8_each") {
            return ConstantSpec::Each(from_r(member(x, "expr")).map_err(read));
        }
        if inherits(x, "r8_calc") {
            let ty = Some(member(x, "type")).filter(|t| !is_null(*t));
            let names = Some(member(x, "names")).filter(|n| !is_null(*n));
            let names = names.map(|n| strings(n).into_iter().flatten().map(|n| n.into()).collect());
            let calc = from_r(member(x, "expr")).map_err(read).and_then(|expr| {
                let ty = ty.map(field_type).transpose();
                let ty = ty.map_err(|e| DeclError::of_build("/type", e))?;
                Ok(CalcDef { expr, ty, names })
            });
            return ConstantSpec::Calc(calc);
        }
        if inherits(x, "r8_type") || inherits(x, "r8_field_type") {
            return ConstantSpec::Type(field_type(x));
        }
        let of = crate::value::type_name(x).and_then(|q| QualifiedName::parse(&q).ok());
        let received = received_of(x);
        // A part of R's code has the class that `class()` gives it.
        let of_code = match sexptype(x) {
            SEXPTYPE::SYMSXP => "name",
            SEXPTYPE::LANGSXP => "call",
            _ => "expression",
        };
        let class = (received.class.clone()).unwrap_or_else(|| of_code.to_string());
        let held = ["Date", "POSIXct", "factor", "r8_civil_datetime"];
        let plain = !unsafe { Robj::from_sexp(x) }.is_object();
        let vector = plain && (is_atomic(x) || sexptype(x) == SEXPTYPE::VECSXP);
        let unheld = if is_function(x) {
            UnheldConstant::Function
        } else if inherits(x, "data.frame") || inherits(x, "r8_table") {
            UnheldConstant::Table
        } else if of.is_some() || vector || held.iter().any(|c| inherits(x, c)) {
            return ConstantSpec::Value {
                value: RView::Whole(x),
                kinds: Vec::new(),
                one: of.is_some() || xlen(x) == 1 && sexptype(x) != SEXPTYPE::VECSXP,
                of,
                received,
            };
        } else {
            UnheldConstant::Object(class)
        };
        ConstantSpec::Unheld(unheld)
    }

    /// The condition of an `if`, read as `rule()` reads its expression.
    fn condition(&mut self, e: SEXP) -> std::result::Result<Logic, DeclError> {
        if let Some(name) = first_read(e, false, &self.own) {
            return Err(condition_reads(&name));
        }
        let read = |e| logic(e).map_err(|e| DeclError::of_build("", e));
        if in_dialect(e) {
            return read(e);
        }
        let env = self.r.env;
        let out = self.r.run("condition", &[e, env, self.at]);
        if inherits(out, "condition") {
            let refusal = unsafe { Robj::from_sexp(out) };
            self.refused.get_or_insert(refusal);
            return Ok(Logic::Null);
        }
        match one_string(out) {
            Some(condition) => Err(condition_failed(deparse(e), condition)),
            None => read(list_elt(out, 0)),
        }
    }
}

/// `call -> what R binds`: declares the workflow of a call of `new_workflow()`
/// (`rtemis_r8::ir::build::workflow()`) and registers it with the claim of its
/// namespace. The types of its parameters are evaluated after the core accepts
/// the parts before them, such as the name and the namespace.
///
/// @param call List: The call, as `workflow_call()` observes it.
/// @param reader List: The helpers that `param_reader()` gives.
/// @return List: `qname`, the workflow's qualified name; `namespace`; and
///   `params`, an `r8_params`; or the first refusal, as an `r8_refused` list or
///   the condition that R raised at it, or the interrupt that ended the reading.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_new_workflow(call: Robj, reader: Robj) -> extendr_api::Result<Robj> {
    let (call, reader) = unsafe { (call.get(), reader.get()) };
    let of = |key: &str| member(call, key);
    let mut raised = Raised::new();
    let return_type = of("return_type");
    let mut spec = WorkflowSpec {
        name: one_string(of("name")),
        namespace: namespace_spec(of("namespace")),
        function: body_spec(of("fn"), nil(), nil()),
        params: &[],
        body: Body::new(Vec::new()),
        return_type: (!is_null(return_type))
            .then(|| type_spec(return_type, "/return_type", &mut raised, type_value)),
        rules: rules_spec(of("rules"), "/rules", &mut raised),
        description: text_spec(of("description")),
    };
    let name = match check_workflow_call(&spec) {
        Ok(name) => name,
        Err(refusals) => return Ok(refused_call("", &refusals, &raised, &[call])),
    };
    let scope = of("scope");
    let mut c = match capture(of("formals"), scope, reader, true, type_value) {
        Ok(c) => c,
        Err(interrupt) => return Ok(interrupt),
    };
    raised.append(&mut c.raised);
    let body = of("body");
    let mut own: Vec<String> = (pairs(of("formals")).into_iter()).map(|(n, _)| n).collect();
    assigned(body, &mut own);
    let mut walk = Walk {
        r: Reader::new(scope, reader, &[body]),
        ns: unsafe { get_closure_env(member(reader, "arg")) },
        base_list: try_eval(
            unsafe { extendr_ffi::Rf_install(c"list".as_ptr()) },
            unsafe { R_BaseEnv },
        ),
        own,
        at: body,
        refused: None,
    };
    let lines = walk.lines(body);
    if let Some(interrupt) = walk.r.interrupt {
        return Ok(unsafe { Robj::from_sexp(interrupt) });
    }
    spec.params = &c.spec;
    spec.body = Body::new(lines);
    let package = spec.namespace.package.clone().unwrap_or_default();
    let qname = name.to_string();
    let snapshot = crate::declare::snapshot()?;
    let built = workflow(spec, Observed::R, &*snapshot);
    // A refusal of the parts before the body comes before R's of a part of it.
    let in_body = |e: &DeclError| e.path.starts_with("/steps");
    if let Some(refused) = walk.refused
        && built
            .as_ref()
            .err()
            .and_then(|e| e.first())
            .is_none_or(in_body)
    {
        return Ok(refused);
    }
    let built = match built {
        Ok(built) => built,
        Err(refusals) => {
            let given = c.given();
            let given = [call, unsafe { given.get() }];
            return Ok(refused_call(&qname, &refusals, &raised, &given));
        }
    };
    let boundary = rtemis_r8::ir::build::Boundary {
        positional: built.decl.positional,
        closed: false,
    };
    let digest = workflow_digest(&built.decl).to_string();
    let refusal =
        crate::declare::declare_workflow_for(&name.namespace, &package, built.decl, snapshot)?;
    if !is_null(unsafe { refusal.get() }) {
        return Ok(refusal);
    }
    crate::conversion::note_all(built.conversions);
    Ok(list!(
        qname = qname,
        namespace = name.namespace.to_string(),
        digest = digest,
        params = params_list(&c, boundary)
    )
    .into())
}

/// The declaration record of a registered workflow, with those of the session's
/// own declarations that it reaches (`Registry::workflow_record()`), or `NULL`.
///
/// @param qname Character: The workflow's qualified name.
/// @return Raw: The record.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_workflow_record(qname: &str) -> Robj {
    let q = QualifiedName::parse(qname).ok();
    let record = q.and_then(|q| registry().workflow_record(&q));
    record.map_or_else(Robj::default, |bytes| Robj::from(bytes.as_slice()))
}

/// Declares the record of a workflow that another session gave
/// (`Registry::declare_workflow_record()`).
///
/// @param record Raw: The record.
/// @return `NULL`, or the `r8_refused` list of the first problem.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_declare_workflow_record(record: &[u8]) -> extendr_api::Result<Robj> {
    let entries = match rtemis_r8::record::decode(record) {
        Ok(entries) => entries,
        Err(e) => return Ok(refusal(&RecordHolder::Workflow.record(&e, &RSyntax))),
    };
    records_declared(registry_to_change().declare_workflow_record(entries))
}

/// The packages that provide what a workflow reaches and the session lacks
/// (`Registry::workflow_packages()`).
///
/// @param qname Character: The workflow's qualified name.
/// @param digest Character: The digest that the object carries.
/// @return List: `packages`, and `names`, the qualified name of a declaration
///   of each, both empty for an object that `r8_workflow_use()` refuses by its
///   digest; `NULL` for a workflow that the session has not registered.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_workflow_packages(qname: &str, digest: &str) -> Robj {
    let q = QualifiedName::parse(qname).ok();
    let lacking = match Digest::parse(digest) {
        Some(copy) => q.and_then(|q| registry().workflow_packages(&q, &copy)),
        None => Some(Vec::new()),
    };
    let Some(lacking) = lacking else {
        return Robj::default();
    };
    let packages: Vec<&str> = lacking.iter().map(|(p, _)| p.as_str()).collect();
    let names: Vec<String> = lacking.iter().map(|(_, n)| n.to_string()).collect();
    list!(packages = packages, names = names).into()
}

/// What the use of a workflow says: the message of the declarations that
/// changed after it was declared and that its steps fit
/// (`Registry::recheck_workflow()`), and the refusal of the use,
/// `workflow_attributes_lost`, `workflow_declared_again`, `workflow_changed`, or
/// `workflow_not_run`.
///
/// @param qname Character: The workflow's qualified name.
/// @param digest Character: The digest of the declaration that made the object,
///   `""` for an object that carries none.
/// @param package Character: The package that made the object, `""` for none.
/// @return List: `messages`, the records of the messages, and `refusal`, the
///   `r8_refused` list; `NULL` for a workflow that the session has not
///   registered.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_workflow_use(qname: &str, digest: &str, package: &str) -> extendr_api::Result<Robj> {
    let Ok(q) = QualifiedName::parse(qname) else {
        return Ok(Robj::default());
    };
    let Some(copy) = Digest::parse(digest) else {
        let lost = WorkflowAttributesLost {
            qname: qname.to_string(),
        };
        return Ok(list!(
            messages = List::new(0),
            refusal = refusal(&Diagnostic::message(&lost, &RSyntax))
        )
        .into());
    };
    let checked = registry_to_change().recheck_workflow(&q, &copy);
    let found = ok_or_return!(checked, refused);
    let mut messages: Vec<Robj> = Vec::new();
    let qname = qname.to_string();
    let not_run = WorkflowNotRun {
        qname: qname.clone(),
    };
    let said = match found {
        None => return Ok(Robj::default()),
        Some(Recheck::Another) => {
            let package = (!package.is_empty()).then(|| package.to_string());
            let m = WorkflowDeclaredAgain { qname, package };
            Some(Diagnostic::message(&m, &RSyntax))
        }
        Some(Recheck::Refused(refused)) => refused.refusal(&RSyntax),
        Some(Recheck::Changed(changed)) if !changed.is_empty() => {
            let kind = |k| match k {
                ReachedKind::Type => "type",
                ReachedKind::Function | ReachedKind::Generic => "function",
                ReachedKind::Trait => "trait",
            };
            let m = WorkflowRechecked {
                qname,
                changed: changed.iter().map(|r| r.name.to_string()).collect(),
                kinds: changed.iter().map(|r| kind(r.kind).to_string()).collect(),
            };
            let d = Diagnostic::message(&m, &RSyntax);
            messages.push(crate::diagnostic::record_r(&d).into());
            None
        }
        Some(_) => None,
    };
    let said = said.unwrap_or_else(|| Diagnostic::message(&not_run, &RSyntax));
    Ok(list!(
        messages = List::from_values(messages),
        refusal = refusal(&said)
    )
    .into())
}

/// The qualified name of the workflow object `x`, and the workflow that it
/// stands for, read against the registry or the object's own record
/// (`HeldWorkflow::of()`). Nothing is registered.
fn held(x: SEXP) -> Option<(QualifiedName, Result<HeldWorkflow, Unheld>)> {
    let q = QualifiedName::parse(&attr_string(x, sym_r8_workflow())?).ok()?;
    let digest = attr_string(x, symbol_of("r8_digest")).and_then(|d| Digest::parse(&d));
    let record = unsafe { Robj::from_sexp(attr(x, symbol_of("r8_record"))) };
    let held = HeldWorkflow::of(registry(), &q, digest.as_ref(), record.as_raw_slice());
    Some((q, held))
}

/// The one-line text of the workflow object `x` (`HeldWorkflow::line()`), and
/// its header alone where its steps are not known; `None` for an object without
/// a workflow's name.
pub(crate) fn workflow_line(x: SEXP, width: usize) -> Option<String> {
    let (q, held) = held(x)?;
    Some(match held {
        Ok(w) => w.line(&RSyntax, width),
        Err(_) => unheld_line(&q, &RSyntax),
    })
}

/// The text of a workflow (`rtemis_r8::workflow_text::HeldWorkflow::text()`),
/// or, where its steps are not known, its header, the names of its parameters,
/// and the reason (`rtemis_r8::workflow_text::unheld_text()`). Nothing is
/// registered.
///
/// @param x The workflow.
/// @param defaults Character: As `r8_generic_text()` takes them.
/// @param full Logical: If `TRUE`, every line of each step.
/// @param width Integer: The width of the console.
/// @return List: The parts of an `r8_text`; `NULL` for an object without a
///   workflow's name.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_workflow_text(x: Robj, defaults: Robj, full: bool, width: i32) -> Robj {
    let Some((q, held)) = held(unsafe { x.get() }) else {
        return Robj::default();
    };
    let d = defaults_of(&defaults);
    let width = usize::try_from(width).unwrap_or(80).max(20);
    let text = match held {
        Ok(w) => w.text(&d, full, &RSyntax, width),
        Err(why) => {
            let names = attr(unsafe { defaults.get() }, sym_names());
            let names = (0..xlen(names)).filter_map(|i| string_elt(names, i));
            let names = names.map(|n| n.into_owned()).collect();
            unheld_text(&q, names, &d, why, &RSyntax, width)
        }
    };
    crate::text::text_to_r(&text).into()
}

/// The Mermaid flowchart of a workflow
/// (`rtemis_r8::workflow_text::HeldWorkflow::mermaid()`), or, where its steps are
/// not known, one node with the reason. Nothing is registered.
///
/// @param x The workflow.
/// @return Character: The flowchart; `NULL` for an object without a workflow's
///   name.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_workflow_mermaid(x: Robj) -> Robj {
    let Some((q, held)) = held(unsafe { x.get() }) else {
        return Robj::default();
    };
    match held {
        Ok(w) => w.mermaid(&RSyntax).into(),
        Err(why) => unheld_mermaid(&q, why, &RSyntax).into(),
    }
}

/// The refusal of `question()` outside a workflow, `question_outside_workflow`.
///
/// @return The `r8_refused` list.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_question_refusal() -> Robj {
    refusal(&Diagnostic::message(&QuestionOutsideWorkflow {}, &RSyntax))
}

extendr_module! {
    mod workflow;
    fn r8_new_workflow;
    fn r8_workflow_record;
    fn r8_declare_workflow_record;
    fn r8_workflow_packages;
    fn r8_workflow_use;
    fn r8_workflow_text;
    fn r8_workflow_mermaid;
    fn r8_question_refusal;
}
