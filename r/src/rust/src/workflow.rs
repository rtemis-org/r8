//! A workflow of R: the body of a function, R's parse tree, to the tree of
//! lines that the core reads (`rtemis_r8::ir::build::Body`). The walk states
//! each form and what each name names where the function was made, and judges
//! nothing: the core refuses what no step holds and words each refusal. No line
//! is evaluated. R evaluates the constants alone and looks up the names.

use extendr_api::prelude::*;
use extendr_ffi::backports::get_closure_env;
use extendr_ffi::{CAR, CDR, R_BaseEnv, R_compute_identical, Rboolean, SEXP, SEXPTYPE};
use rtemis_r8::diagnostic::Diagnostic;
use rtemis_r8::diagnostic::messages::declaration::{QuestionOutsideWorkflow, WorkflowNotRun};
use rtemis_r8::ir::DeclError;
use rtemis_r8::ir::build::{
    Body, ConstantSpec, DefaultValue, Form, Found, GivenArgument, Line, Observed, OtherForm,
    WorkflowSpec, check_workflow_call, workflow,
};
use rtemis_r8::name::{Name, QualifiedName};
use rtemis_r8::problem::RSyntax;

use crate::builders::{
    Raised, body_spec, namespace_spec, refused_call, rules_spec, text_spec, type_spec, type_value,
};
use crate::diagnostic::received_of;
use crate::fieldtype::{deparse, logic, symbol_name};
use crate::params::{
    Reader, capture, constant_value, is_symbol, missing, pairs, params_list, qualified_name,
    try_eval,
};
use crate::reader::{member, one_string};
use crate::rview::{
    RView, attr, inherits, is_null, nil, sexptype, sym_r8_enum, sym_r8_function, sym_r8_method,
    sym_r8_name, sym_r8_trait, sym_r8_variant, sym_r8_workflow, xlen,
};
use crate::table::refusal;
use crate::words::{Called, called, is_function, value_of};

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
    /// The refusal of the first word of R8 that finds another function.
    masked: Option<Robj>,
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
        Line {
            name,
            form: self.form(value),
            text: deparse(value),
        }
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
            _ => self
                .literal(e)
                .map_or(Form::Name(deparse(e), Found::Object), Form::Constant),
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
                    condition: logic(*condition).map_err(|e| DeclError::of_build("", e)),
                    then: Box::new(self.form(*then)),
                    otherwise: rest.first().map(|(_, o)| Box::new(self.form(*o))),
                };
            }
            ("::" | ":::" | "@", _) => {
                let x = self.object(e);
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
                form: self.form(a),
                text: deparse(a),
            })
            .collect();
        let f = self.r.called_function(head);
        let list = self.base_list.as_ref().map(|l| unsafe { l.get() });
        if is_symbol(head, "list") && f.is_some() && f == list {
            let whole = self.whole(e, &args);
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
            let found = called("workflow", "fn", head, unsafe { own.get() }, self.r.env);
            if let Called::Refused(masked) = found {
                self.masked.get_or_insert(masked);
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

    /// The value of the call `e` of `list()` whose items `items` are each a
    /// value.
    fn whole(&mut self, e: SEXP, items: &[GivenArgument<Constant>]) -> Option<Constant> {
        let is_value = |form: &Form<Constant>| match form {
            Form::Constant(ConstantSpec::Null | ConstantSpec::Value { .. }) => true,
            Form::List(_, whole) => whole.is_some(),
            _ => false,
        };
        if !items.iter().all(|i| is_value(&i.form)) {
            return None;
        }
        let list = try_eval(e, unsafe { R_BaseEnv })?;
        let v = unsafe { list.get() };
        self.r.kept.push(list);
        Some(ConstantSpec::Value {
            value: RView::Whole(v),
            kinds: Vec::new(),
            one: false,
            of: None,
            received: received_of(v),
        })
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
        masked: None,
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
    // A refusal of the parts before the body comes before that of a word in it.
    let in_body = |e: &DeclError| e.path.starts_with("/steps");
    if let Some(masked) = walk.masked
        && built
            .as_ref()
            .err()
            .and_then(|e| e.first())
            .is_none_or(in_body)
    {
        return Ok(masked);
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
    let refusal =
        crate::declare::declare_workflow_for(&name.namespace, &package, built.decl, snapshot)?;
    if !is_null(unsafe { refusal.get() }) {
        return Ok(refusal);
    }
    Ok(list!(
        qname = qname,
        namespace = name.namespace.to_string(),
        params = params_list(&c, boundary)
    )
    .into())
}

/// The refusal of a call of a workflow, `workflow_not_run`.
///
/// @param qname Character: The workflow's qualified name.
/// @return The `r8_refused` list.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_workflow_run_refusal(qname: &str) -> Robj {
    let qname = qname.to_string();
    refusal(&Diagnostic::message(&WorkflowNotRun { qname }, &RSyntax))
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
    fn r8_workflow_run_refusal;
    fn r8_question_refusal;
}
