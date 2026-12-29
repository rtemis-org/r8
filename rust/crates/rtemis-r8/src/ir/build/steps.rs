//! The check of the steps of a typed workflow: what they call, the arguments
//! that they give, and the parameters and the steps that they read.
//!
//! The reader of a body ([`super::body`]) and this check find a fault by the
//! same functions and refuse it as the same [`Fault`], so a declaration that a
//! document or a record holds has the refusals of one that a host writes.

use super::body::{
    Faults, Form, GivenArgument, Target, callee_target, generic_method, matched, no_source,
};
use super::body_fault::{
    BodyFault as Fault, Given, IfSide, NoSource, NoStep, Place, Requires, Written,
};
use super::produced::{Facts, MapOver, Misfit, Side, given as argument_of};
use super::source_fit::{NoOperand, no_flag, no_operand};
use super::workflow::unheld_value;
use crate::ir::check::{DeclError, value_type_problems, workflow_constant_error};
use crate::ir::fit::{Connection, connection, items};
use crate::ir::{
    Action, Argument, Branch, CalcDef, Callee, Constant, FieldPath, FieldType, IrDocument,
    LiteralRef, Output, ProgramFault, ProgramInput, StepCall, StepValue, WorkflowDef,
    is_secret_variable,
};
use crate::name::Name;
use crate::name::QualifiedName;
use crate::registry::takes_a_file;
use crate::rules::TypeLookup;
use crate::validate::{RuleCache, validate_field_access};

/// `(workflow, its document, lookup, path) -> problems`: the refusals of the
/// steps of `def`, declared at `path`, against the declarations of `lookup`:
/// those of the first of four phases that has one, the steps' names, what they
/// call, their arguments, and how these fit what the earlier steps give, with
/// the workflow's result.
pub(crate) fn check_steps(
    def: &WorkflowDef,
    doc: &IrDocument,
    lookup: &dyn TypeLookup,
    path: &str,
) -> Vec<DeclError> {
    let mut c = Steps {
        def,
        doc,
        lookup,
        params: def.params.iter().map(|p| p.name()).collect(),
        names: def.steps.iter().map(|s| Some(s.name.as_str())).collect(),
        facts: Facts::of_params(def, lookup),
        faults: Faults::default(),
    };
    c.names(path);
    if c.faults.0.is_empty() {
        c.each_action(path, Steps::callee);
    }
    if c.faults.0.is_empty() {
        c.each_action(path, Steps::action);
        c.earlier(path);
    }
    if c.faults.0.is_empty() {
        for (i, step) in def.steps.iter().enumerate() {
            c.each_action_of(i, path, Steps::columns);
            c.each_action_of(i, path, Steps::connections);
            c.earlier_fields(i, path);
            c.facts.add(step.name.as_str(), &step.value);
        }
        c.result(path);
    }
    c.faults.0
}

struct Steps<'a> {
    def: &'a WorkflowDef,
    doc: &'a IrDocument,
    lookup: &'a dyn TypeLookup,
    params: Vec<&'a str>,
    names: Vec<Option<&'a str>>,
    /// What the parameters give, and the steps before the one checked.
    facts: Facts<'a>,
    faults: Faults,
}

/// The sides of the value of a step, each with its path below the value.
fn sides(value: &StepValue) -> Vec<(&'static str, &Branch)> {
    match value {
        StepValue::Always(_) => Vec::new(),
        StepValue::If {
            then, otherwise, ..
        } => std::iter::once(("/then", then))
            .chain(otherwise.iter().map(|o| ("/otherwise", o)))
            .collect(),
    }
}

impl<'a> Steps<'a> {
    fn at(&self, i: usize) -> Place {
        Place {
            line: i + 1,
            name: self.names[i].map(String::from),
        }
    }

    /// The first phase: at least one step, each with a name that is no
    /// parameter's and no earlier step's.
    fn names(&mut self, path: &str) {
        if self.names.is_empty() {
            self.faults.push(&format!("{path}/steps"), Fault::Empty);
        }
        for (i, step) in self.def.steps.iter().enumerate() {
            let (line, name) = (i + 1, step.name.to_string());
            let first = self.names[..i].iter().position(|n| *n == self.names[i]);
            let fault = if self.params.contains(&name.as_str()) {
                Fault::NameOfParameter { line, name }
            } else if let Some(first) = first {
                let first = first + 1;
                Fault::NameRepeated { line, name, first }
            } else {
                continue;
            };
            self.faults.push(&format!("{path}/steps/{i}/name"), fault);
        }
    }

    /// Runs `check` over the action of each step and of each side of its
    /// condition, with the step's position and the action's path.
    fn each_action(&mut self, path: &str, check: fn(&mut Self, usize, &'a Action, &str)) {
        (0..self.def.steps.len()).for_each(|i| self.each_action_of(i, path, check));
    }

    fn each_action_of(
        &mut self,
        i: usize,
        path: &str,
        check: fn(&mut Self, usize, &'a Action, &str),
    ) {
        let value = &self.def.steps[i].value;
        let path = format!("{path}/steps/{i}/value");
        if let StepValue::Always(a) = value {
            check(self, i, a, &path);
        }
        for (side, branch) in sides(value) {
            if let Branch::Action(a) = branch {
                check(self, i, a, &format!("{path}{side}"));
            }
        }
    }

    /// The fourth phase, which reads what the earlier steps give: the function
    /// of a map takes its arguments, a map over items calls a function, and each
    /// constant that names columns of an argument, or reads them, fits the
    /// columns that this has. A table that an `if` gives is refused where each
    /// of its sides is, since the call may stand under the same condition.
    fn columns(&mut self, i: usize, action: &'a Action, path: &str) {
        let Action::Call(c) = action else { return };
        let Ok(t) = callee_target(&c.callee, self.lookup) else {
            return;
        };
        if t.is_map() {
            self.further(i, &t.function, c, path);
        }
        for (j, (name, a)) in c.args.iter().enumerate() {
            let Argument::Constant(constant) = a else {
                continue;
            };
            let path = format!("{path}/args/{j}/value/constant");
            if t.is_map() && &**name == "f" {
                if self.mapped_over(c) == MapOver::Items {
                    let takes = Requires::Words("a typed function");
                    let given =
                        "a calc() value; declare one with new_function(), and give its name";
                    self.kind(i, &t.function, name, takes, given, &path);
                }
                continue;
            }
            let param = t.params.iter().find(|p| p.name == &**name);
            let Some(of) = param.and_then(|p| p.columns_of) else {
                continue;
            };
            let Some(Argument::Source(table)) = argument_of(c, of) else {
                continue;
            };
            let misfits: Option<Vec<_>> = (self.facts.source(table).sides.iter())
                .map(|s| s.columns.misfit(constant, &self.facts, self.lookup))
                .collect();
            let Some(why) = misfits.and_then(|m| m.into_iter().next()) else {
                continue;
            };
            let path = match &why {
                Misfit::Expression { path: at, .. } => format!("{path}{at}"),
                Misfit::Unknown { .. } | Misfit::Source { .. } => path,
            };
            if let Misfit::Source { source, of } = why {
                let why = NoOperand::Unfit(Box::new(of));
                self.operand(i, &t.function, name, &source, why, &path);
                continue;
            }
            let fault = Fault::Columns {
                at: self.at(i),
                function: t.function.clone(),
                param: name.to_string(),
                table: table.names().iter().map(|n| n.to_string()).collect(),
                why,
            };
            self.faults.push(&path, fault);
        }
    }

    /// The fourth phase, for what an action reads: each field and each column is
    /// one that the value has, and each value may satisfy the type of the
    /// parameter that takes it. An argument that a map gives its function for each
    /// item is an item of `x`.
    fn connections(&mut self, i: usize, action: &'a Action, path: &str) {
        let c = match action {
            Action::Question(q) => {
                if let Some(p) = &q.show {
                    self.fields(i, p, &format!("{path}/show"));
                }
                return;
            }
            Action::Program(program) => {
                for (at, input, p) in program.sources() {
                    let path = format!("{path}{at}");
                    if self.fields(i, p, &path) {
                        self.secret(i, &input, p, &path);
                        self.program_input(i, input, p, &path);
                    }
                }
                return;
            }
            Action::Call(c) => c,
        };
        let Ok(t) = callee_target(&c.callee, self.lookup) else {
            return;
        };
        self.read(i, &t, &c.args, path);
        if !t.is_map() {
            return;
        }
        let Some(Argument::Function(f)) = argument_of(c, "f") else {
            return;
        };
        let Ok(f) = callee_target(&Callee::Function(f.clone()), self.lookup) else {
            return;
        };
        for (j, (name, a)) in c.args.iter().enumerate() {
            let path = format!("{path}/args/{j}/value");
            match a {
                Argument::Named(named) => self.read(i, &f, named, &path),
                Argument::Source(p) if &**name == "x" => {
                    let item = f.params.first().and_then(|p| Some((p.name, p.ty?)));
                    if let Some((param, ty)) = item {
                        self.connection(i, &f.function, param, ty, p, true, &path);
                    }
                }
                _ => {}
            }
        }
    }

    /// The parameters and the steps that the arguments `args` of a call of `t`
    /// read.
    fn read(&mut self, i: usize, t: &Target<'a>, args: &'a [(Box<str>, Argument)], path: &str) {
        for (j, (name, a)) in args.iter().enumerate() {
            let path = format!("{path}/args/{j}/value");
            if let Argument::Constant(c) = a {
                let path = format!("{path}/constant");
                for p in c.sources() {
                    let sides = self.facts.source(p).sides;
                    let skipping = c.skipping_by(p);
                    let wrong = sides
                        .iter()
                        .find_map(|side| no_operand(side).or_else(|| no_flag(side, skipping?)));
                    if self.fields(i, p, &path)
                        && let Some(why) = wrong
                    {
                        self.operand(i, &t.function, name, p, why, &path);
                    }
                }
            }
            let Argument::Source(p) = a else { continue };
            let param = t.params.iter().find(|p| p.name == &**name);
            if self.fields(i, p, &path)
                && let Some(ty) = param.and_then(|p| p.ty)
            {
                self.connection(i, &t.function, name, ty, p, false, &path);
            }
        }
    }

    /// Refuses the value of `p` in an expression for `param` of `function`.
    fn operand(
        &mut self,
        i: usize,
        function: &str,
        param: &str,
        p: &FieldPath,
        why: NoOperand,
        path: &str,
    ) {
        let ty = (self.facts.source(p).sides.into_iter()).find_map(|s| s.ty);
        let fault = Fault::Operand {
            at: self.at(i),
            function: function.to_string(),
            param: param.to_string(),
            source: p.clone(),
            is_param: self.params.contains(&p.first()),
            ty: ty.map(Box::new),
            why,
        };
        self.faults.push(path, fault);
    }

    /// Refuses the value of `p` for `param` of `function`, of the type `want`,
    /// where it never satisfies it; where `item` holds, an item of the value.
    #[allow(clippy::too_many_arguments)]
    fn connection(
        &mut self,
        i: usize,
        function: &str,
        param: &str,
        want: &FieldType,
        p: &'a FieldPath,
        item: bool,
        path: &str,
    ) {
        let lookup = self.lookup;
        let takes_a_file = !item && takes_a_file(function, param);
        let never = |side: &Side<'a>| {
            let ty = side.ty.as_ref();
            let ty = if item { ty.and_then(items) } else { ty };
            ty.is_some_and(|t| {
                !(takes_a_file && matches!(t, FieldType::File { .. }))
                    && connection(lookup, t, want) == Connection::Never
            })
        };
        if let Some(mut given) = self.misfit(Some(i), p, never) {
            if let Some(ty) = items(&given.ty).filter(|_| item) {
                given.ty = ty.clone();
            }
            let fault = Fault::Mismatch {
                at: self.at(i),
                function: function.to_string(),
                param: param.to_string(),
                takes: Box::new(want.clone()),
                given: Box::new(given),
                item,
            };
            self.faults.push(path, fault);
        }
    }

    /// Refuses the value of a `sensitive` field for a variable of a program, whose value the
    /// record of the run holds.
    fn secret(&mut self, i: usize, input: &ProgramInput, p: &FieldPath, path: &str) {
        let ProgramInput::Variable(name) = input else {
            return;
        };
        let is_sensitive = self.facts.source(p).sides.iter().any(|s| s.sensitive);
        if is_sensitive && !is_secret_variable(name) {
            let (name, at) = (name.to_string(), self.at(i));
            let why = ProgramFault::Secret {
                name,
                sensitive: true,
            };
            self.faults.push(path, Fault::Program { at, why });
        }
    }

    /// Refuses the value of `p` where its type is none that `input` takes.
    fn program_input(&mut self, i: usize, input: ProgramInput, p: &'a FieldPath, path: &str) {
        let never = |side: &Side<'a>| side.ty.as_ref().is_some_and(|t| !input.takes(t));
        if let Some(given) = self.misfit(Some(i), p, never) {
            let (at, given) = (self.at(i), Box::new(given));
            self.faults
                .push(path, Fault::ProgramInput { at, input, given });
        }
    }

    /// The results by name that the value of `p` is, for the step `reader` or
    /// the workflow's result, by the sides that [`Steps::misfit`] refuses.
    fn results(&self, reader: Option<usize>, p: &FieldPath) -> Option<&'a [(Name, Output)]> {
        let sides = self.facts.source(p).sides;
        let all = sides.iter().all(|s| s.results.is_some());
        let conditional =
            reader.is_some_and(|i| matches!(self.def.steps[i].value, StepValue::If { .. }));
        (sides.iter().find_map(|s| s.results)).filter(|_| all || !conditional)
    }

    /// Refuses the results `outputs` of the step that `p` names, of which the
    /// step `reader`, or the workflow's result, reads `name` or the whole.
    fn no_result(
        &mut self,
        reader: Option<usize>,
        p: &FieldPath,
        outputs: &[(Name, Output)],
        name: Option<&str>,
        path: &str,
    ) {
        let fault = Fault::Results {
            at: reader.map(|i| self.at(i)),
            step: p.first().to_string(),
            name: name.map(String::from),
            names: outputs.iter().map(|(l, _)| l.to_string()).collect(),
        };
        self.faults.push(path, fault);
    }

    /// Refuses the first name of `p` after a parameter or a step that is no
    /// field, no column, and no result of the value before it, and several
    /// results read as one value; whether neither is so, or may be.
    fn fields(&mut self, i: usize, p: &'a FieldPath, path: &str) -> bool {
        for n in 1..=p.names().len() {
            let of = p.first_names(n);
            let next = p.names().get(n).map(|n| &**n);
            if let Some(outputs) = self.results(Some(i), &of)
                && !(outputs.iter()).any(|(label, _)| Some(label.as_str()) == next)
            {
                self.no_result(Some(i), p, outputs, next, path);
                return false;
            }
            let Some(name) = next.map(str::to_string) else {
                break;
            };
            let lacks = |s: &Side<'a>| self.facts.without(s, &name).is_some();
            let Some(given) = self.misfit(Some(i), &of, lacks) else {
                continue;
            };
            let sides = self.facts.source(&of).sides;
            let side = sides.iter().find(|s| s.ty.as_ref() == Some(&given.ty));
            let names = side.and_then(|s| self.facts.without(s, &name));
            let fault = Fault::Field {
                at: self.at(i),
                is_table: side.is_some_and(|s| s.columns.is_known()),
                names: names.unwrap_or_default(),
                name,
                of: Box::new(given),
            };
            self.faults.push(path, fault);
            return false;
        }
        true
    }

    /// The fields that a side of the step `i` reads of an earlier step.
    fn earlier_fields(&mut self, i: usize, path: &str) {
        for (side, branch) in sides(&self.def.steps[i].value) {
            if let Branch::Earlier(p) = branch {
                self.fields(i, p, &format!("{path}/steps/{i}/value{side}"));
            }
        }
    }

    /// Refuses a last step of several results, one whose value never satisfies the
    /// `return_type`, and one that a run can leave out where the type is no option.
    fn result(&mut self, path: &str) {
        let last = self.def.steps.last().map(|s| s.name.as_str());
        if let Some(own) = last.and_then(|n| FieldPath::new(&[n]).ok())
            && let Some(outputs) = self.results(None, &own)
        {
            let path = format!("{path}/steps/{}", self.def.steps.len() - 1);
            return self.no_result(None, &own, outputs, None, &path);
        }
        let (Some(want), Some(last)) = (&self.def.return_type, self.def.steps.last()) else {
            return;
        };
        let lookup = self.lookup;
        let never = |side: &Side<'a>| {
            (side.ty.as_ref()).is_some_and(|t| connection(lookup, t, want) == Connection::Never)
        };
        let Ok(own) = FieldPath::new(&[last.name.as_str()]) else {
            return;
        };
        if let Some(given) = self.misfit(None, &own, never) {
            let fault = Fault::Result {
                takes: Box::new(want.clone()),
                given: Box::new(given),
            };
            self.faults.push(&format!("{path}/return_type"), fault);
        } else if self.facts.source(&own).absent && !matches!(want, FieldType::Option { .. }) {
            let step = last.name.to_string();
            let fault = Fault::ResultAbsent { step };
            self.faults.push(&format!("{path}/return_type"), fault);
        }
    }

    /// `(reader, path, test) -> value`: the value of `p` that the step `reader`,
    /// or the workflow's result, cannot take, since `fails` holds for it. A step
    /// that an `if` gives has a value for each side. The reader that every run
    /// reaches takes each of them, so one that fails is refused; a reader under a
    /// condition of its own may run for the sides that do not fail, so it is
    /// refused where every side fails.
    fn misfit(
        &self,
        reader: Option<usize>,
        p: &FieldPath,
        fails: impl Fn(&Side<'a>) -> bool,
    ) -> Option<Given> {
        let sides = self.facts.source(p).sides;
        let failing = sides.iter().find(|s| fails(s))?;
        let conditional =
            reader.is_some_and(|i| matches!(self.def.steps[i].value, StepValue::If { .. }));
        let all = sides.iter().all(&fails);
        if conditional && !all {
            return None;
        }
        Some(Given {
            path: p.names().iter().map(|n| n.to_string()).collect(),
            is_param: self.params.contains(&p.first()),
            ty: failing.ty.clone()?,
            side: if all { None } else { self.side_of(p, &fails) },
        })
    }

    /// The side of the `if` of the step `p` that gives a value for which `fails`
    /// holds, for a step alone.
    fn side_of(&self, p: &FieldPath, fails: &impl Fn(&Side<'a>) -> bool) -> Option<IfSide> {
        let step = self.def.steps.iter().find(|s| s.name.as_str() == p.first());
        let StepValue::If {
            then, otherwise, ..
        } = &step.filter(|_| p.names().len() == 1)?.value
        else {
            return None;
        };
        let gives = |b: &'a Branch| self.facts.branch(b).sides.iter().any(fails);
        match otherwise {
            _ if gives(then) => Some(IfSide::Then),
            Some(o) if gives(o) => Some(IfSide::Otherwise),
            _ => None,
        }
    }

    /// The second phase: each call is one that a step can make.
    fn callee(&mut self, i: usize, action: &'a Action, path: &str) {
        if let Action::Call(c) = action
            && let Err(why) = callee_target(&c.callee, self.lookup)
        {
            let function = match &c.callee {
                Callee::Variant(q, v) => format!("{q}@{v}"),
                c => c.qualified_name().to_string(),
            };
            let fault = Fault::Callee {
                at: self.at(i),
                function: Written::Qualified(function),
                mapped: false,
                why,
            };
            self.faults.push(&format!("{path}/callee"), fault);
        }
    }

    /// The third phase, for a side that is an earlier step.
    fn earlier(&mut self, path: &str) {
        for (i, step) in self.def.steps.iter().enumerate() {
            for (side, branch) in sides(&step.value) {
                if let Branch::Earlier(p) = branch {
                    self.source(i, p, &format!("{path}/steps/{i}/value{side}"));
                }
            }
        }
    }

    /// The third phase, for an action.
    fn action(&mut self, i: usize, action: &'a Action, path: &str) {
        match action {
            Action::Question(q) => {
                self.ty(i, &q.ty, &format!("{path}/type"));
                if let Some(p) = &q.show {
                    self.source(i, p, &format!("{path}/show"));
                }
            }
            Action::Program(program) => {
                for (below, why) in program.faults() {
                    let at = self.at(i);
                    self.faults
                        .push(&format!("{path}{below}"), Fault::Program { at, why });
                }
                for (below, o) in program.outputs() {
                    self.ty(i, &o.ty, &format!("{path}{below}/type"));
                }
                for (below, _, p) in program.sources() {
                    self.source(i, p, &format!("{path}{below}"));
                }
            }
            // The phase before refuses a callee without a target.
            Action::Call(c) => {
                if let Ok(t) = callee_target(&c.callee, self.lookup) {
                    self.call(i, &t, c, path);
                }
            }
        }
    }

    fn call(&mut self, i: usize, t: &Target<'a>, c: &'a StepCall, path: &str) {
        let at = self.at(i);
        matched(t, &at, &given(&c.args), path, None, &mut self.faults);
        for (j, (name, a)) in c.args.iter().enumerate() {
            let path = format!("{path}/args/{j}/value");
            if t.is_map() && &**name == "f" {
                self.mapped(i, &t.function, a, &path);
            } else {
                let ty = t.params.iter().find(|p| p.name == &**name);
                self.argument(i, &t.function, name, ty.and_then(|p| p.ty), a, &path);
            }
        }
    }

    /// The argument `f` of the map `map`: a typed function that a step can call,
    /// or a calc() value, which a map over a table takes.
    fn mapped(&mut self, i: usize, map: &str, a: &'a Argument, path: &str) {
        let (function, why) = match a {
            Argument::Function(q) => {
                let callee = Callee::Function(q.clone());
                let Err(why) = callee_target(&callee, self.lookup) else {
                    return;
                };
                let other = matches!(why, NoStep::Undeclared(_))
                    && (self.lookup.find(q).is_some() || generic_method(q, self.lookup).is_some());
                let why = if other { NoStep::NotMapped } else { why };
                let why = why.of_mapped(self.lookup);
                (Written::Qualified(q.to_string()), why)
            }
            Argument::Source(p) => {
                let last = p.names().last().map_or("", |n| &**n);
                (Written::Host(last.to_string()), NoStep::NoFunction)
            }
            Argument::Constant(c @ Constant::Calc(_)) => {
                return self.constant(i, map, "f", None, c, &format!("{path}/constant"));
            }
            Argument::Constant(_) | Argument::Named(_) => {
                let takes = Requires::Words("a typed function");
                return self.kind(i, map, "f", takes, "a constant", path);
            }
        };
        let fault = Fault::Callee {
            at: self.at(i),
            function,
            mapped: true,
            why,
        };
        self.faults.push(path, fault);
    }

    /// What the call `c` of `map` is over, where the values of its `x` agree.
    fn mapped_over(&self, c: &StepCall) -> MapOver {
        let x = self.facts.argument(c, "x");
        let mut over = x.iter().map(|x| x.mapped_over(self.lookup));
        let first = over.next().unwrap_or(MapOver::Unknown);
        if over.all(|o| o == first) {
            first
        } else {
            MapOver::Unknown
        }
    }

    /// The arguments that the call `c` of `map` gives its function through
    /// `args`, matched with the parameters after the first, which takes the
    /// item. An `args` that a parameter or a step gives is known at the run.
    fn further(&mut self, i: usize, map: &str, c: &'a StepCall, path: &str) {
        let of = |n: &str| c.args.iter().position(|a| &*a.0 == n);
        let Some(Argument::Function(f)) = of("f").map(|j| &c.args[j].1) else {
            return;
        };
        let Ok(t) = callee_target(&Callee::Function(f.clone()), self.lookup) else {
            return;
        };
        let (named, path): (&'a [_], _) = match of("args").map(|j| (j, &c.args[j].1)) {
            Some((j, Argument::Named(named))) => (named, format!("{path}/args/{j}/value")),
            Some(_) => return,
            None => (&[], path.to_string()),
        };
        let over = self.mapped_over(c);
        if over == MapOver::Table && !named.is_empty() {
            let fault = Fault::ArgsOfTable {
                at: self.at(i),
                map: map.to_string(),
                function: t.function.clone(),
                params: named.iter().map(|(n, _)| n.to_string()).collect(),
            };
            return self.faults.push(&path, fault);
        }
        let Some(item) = t.params.first() else {
            return;
        };
        let mut args = vec![unwritten(item.name)];
        args.extend(given(named));
        matched(&t, &self.at(i), &args, &path, Some(over), &mut self.faults);
        for (j, (name, a)) in named.iter().enumerate() {
            let ty = t.params.iter().find(|p| p.name == &**name);
            let path = format!("{path}/args/{j}/value");
            self.argument(i, &t.function, name, ty.and_then(|p| p.ty), a, &path);
        }
    }

    /// The argument `a` of `function` for the parameter `param` of the type
    /// `ty`, `None` for an argument of `...` and a parameter without a type.
    fn argument(
        &mut self,
        i: usize,
        function: &str,
        param: &str,
        ty: Option<&FieldType>,
        a: &Argument,
        path: &str,
    ) {
        match a {
            Argument::Source(p) => self.source(i, p, path),
            Argument::Constant(c) => {
                let path = format!("{path}/constant");
                for p in c.sources() {
                    self.source(i, p, &path);
                }
                let given = match c {
                    Constant::Value { .. } => None,
                    Constant::Rule(_) => Some("a rule() value"),
                    Constant::Calc(_) => Some("a calc() value"),
                    Constant::Each(_) => Some("an each() value"),
                    Constant::Type(_) => Some("a type"),
                    Constant::List(_) => Some("a list"),
                };
                match (ty, given) {
                    (Some(t), Some(given)) => {
                        let takes = Requires::Type(Box::new(t.clone()));
                        self.kind(i, function, param, takes, given, &path);
                    }
                    _ => self.constant(i, function, param, ty, c, &path),
                }
            }
            Argument::Function(q) => {
                let (at, name) = (self.at(i), q.name.to_string());
                let why = NoSource::Function;
                self.faults.push(path, Fault::Source { at, name, why });
            }
            Argument::Named(_)
                if matches!(function, "R8::map" | "R8::map_columns") && param == "args" => {}
            Argument::Named(_) => {
                let takes =
                    Requires::Words("a parameter, an earlier step, a field of one, or a constant");
                let given = "the arguments of a function";
                self.kind(i, function, param, takes, given, path);
            }
        }
    }

    fn kind(
        &mut self,
        i: usize,
        function: &str,
        param: &str,
        takes: Requires,
        given: &'static str,
        path: &str,
    ) {
        let fault = Fault::Kind {
            at: self.at(i),
            function: function.to_string(),
            param: param.to_string(),
            takes,
            given: given.into(),
        };
        self.faults.push(path, fault);
    }

    /// The constant `c` for `param` of `function`: a value satisfies its stated type, then
    /// the type `ty` of the parameter where it has one, which differs from the
    /// stated one where the callee was declared again.
    fn constant(
        &mut self,
        i: usize,
        function: &str,
        param: &str,
        ty: Option<&FieldType>,
        c: &Constant,
        path: &str,
    ) {
        match c {
            Constant::Value { ty: stated, value } => {
                if !self.ty(i, stated, &format!("{path}/type")) {
                    return;
                }
                for t in std::iter::once(stated).chain(ty.filter(|t| *t != stated)) {
                    let view = LiteralRef::new(value);
                    let found = validate_field_access(view, t, self.lookup, &mut RuleCache::new());
                    if found.is_empty() {
                        continue;
                    }
                    let at = format!("{path}/value");
                    let found = found.into_iter();
                    (self.faults.0).extend(found.map(|e| workflow_constant_error(&at, param, e)));
                    return;
                }
                if let Some(why) = unheld_value(stated, value, self.lookup) {
                    let fault = Fault::Constant {
                        at: self.at(i),
                        function: function.to_string(),
                        param: param.to_string(),
                        why,
                    };
                    self.faults.push(path, fault);
                }
            }
            Constant::Calc(CalcDef { ty: Some(t), .. }) | Constant::Type(t) => {
                self.ty(i, t, &format!("{path}/type"));
            }
            Constant::List(items) => {
                for (k, (_, item)) in items.iter().enumerate() {
                    let path = format!("{path}/items/{k}/constant");
                    self.constant(i, function, param, None, item, &path);
                }
            }
            Constant::Rule(_) | Constant::Calc(_) | Constant::Each(_) => {}
        }
    }

    /// Whether the type `ty` at `path` passes the checks of a parameter's type
    /// and names declared types alone; its refusals otherwise.
    fn ty(&mut self, i: usize, ty: &FieldType, path: &str) -> bool {
        let found = value_type_problems(self.doc, ty, path);
        if !found.is_empty() {
            self.faults.0.extend(found);
            return false;
        }
        let before = self.faults.0.len();
        let mut named: Vec<&QualifiedName> = Vec::new();
        ty.collect_named_types(true, &mut named);
        for q in named {
            if self.lookup.find(q).is_none() {
                let (at, name) = (self.at(i), q.to_string());
                self.faults.push(path, Fault::TypeUndeclared { at, name });
            }
        }
        self.faults.0.len() == before
    }

    fn source(&mut self, i: usize, p: &FieldPath, path: &str) {
        let name = p.first().to_string();
        if let Some(why) = no_source(i, &name, &self.params, &self.names) {
            let at = self.at(i);
            self.faults.push(path, Fault::Source { at, name, why });
        }
    }
}

/// The arguments `args` as [`matched`] reads them, by their names alone.
fn given(args: &[(Box<str>, Argument)]) -> Vec<GivenArgument<()>> {
    args.iter().map(|(n, _)| unwritten(n)).collect()
}

/// The argument `name`, whose value has no text of a host.
fn unwritten(name: &str) -> GivenArgument<()> {
    GivenArgument {
        name: Some(name.to_string()),
        form: Form::Constant(()),
        text: "...".to_string(),
    }
}

#[cfg(test)]
mod tests;
