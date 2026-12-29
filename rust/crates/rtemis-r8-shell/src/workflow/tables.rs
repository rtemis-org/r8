//! The arguments of a step that calls one of r8's functions of tables, such as `filter()`.
//!
//! Each argument is read as its parameter takes it, as in a call outside a workflow: a bare
//! name in a condition, a calculation, or a list of columns is a column, and elsewhere a
//! parameter or a step of the workflow. The core matches the arguments to the parameters, so
//! that one without a parameter is read as a constant or a name.

use rtemis_r8::ir::build::UnheldConstant;
use rtemis_r8::ir::{CalcDef, FieldPath};
use rtemis_r8::rules::{SessionValue, SessionValues, from_parsed};
use rtemis_r8_lang::Entry;
use rtemis_r8_run::tables::TABLE_FUNCTIONS;

use super::*;
use crate::arrays::expression_of;
use crate::calculation::{marked_names, over_rows};
use crate::call::{Takes, condition_of_rule, entries_of_calcs, first_position, is_rule, of_r8};
use crate::files;
use crate::select::each_of;

/// `(function, session) -> what it names`: that of the name of r8's function `function` in the
/// body of a workflow.
pub(super) fn found(function: &str, session: &Session) -> Found {
    if !TABLE_FUNCTIONS.contains(&function) && function != "write_table" {
        return Found::HostFunction;
    }
    let name = of_r8(function);
    match session.declared(&name) {
        Some((_, _, Some(method))) => Found::Generic {
            method: method.to_string(),
            trait_name: name,
        },
        Some(_) => Found::Function(name),
        None => Found::HostFunction,
    }
}

/// The rule of the condition `invariant`.
pub(super) fn rule(invariant: Logic) -> RuleDef {
    RuleDef {
        id: None,
        invariant,
        when: None,
        description: None,
        inherited_from: None,
    }
}

impl<'a> Walk<'a, '_> {
    /// The arguments `written` of a call of `function`, one of [`TABLE_FUNCTIONS`], whose first
    /// parameter takes the value before `|>` where `is_piped` holds.
    pub(super) fn arguments_of_table(
        &self,
        function: &str,
        written: &[Argument],
        is_piped: bool,
    ) -> Result<Vec<GivenArgument<Constant<'a>>>, Refusal> {
        let name = of_r8(function);
        let (params, positional, _) = self.session.declared(&name).expect("declared");
        let mut places = first_position(params, is_piped)..positional.unwrap_or(params.len());
        let of = |a: &Argument| {
            let p = match a.name() {
                Some(n) => params.iter().find(|p| p.name() == n.name()),
                None => places.next().and_then(|i| params.get(i)),
            };
            let form = match p {
                Some(p) => self.argument_of_table(function, p, a.value())?,
                None => self.value(a.value())?,
            };
            Ok(GivenArgument {
                name: a.name().map(|n| n.name().to_string()),
                form,
                text: self.written(a.value().span()),
            })
        };
        written.iter().map(of).collect()
    }

    /// The argument `v` as the parameter `p` of `function` takes it.
    fn argument_of_table(&self, function: &str, p: &ParamDef, v: &Value) -> Read<'a> {
        let (name, takes) = (p.name(), Takes::of(p));
        if matches!(takes, Takes::Unread) || !files::is_carried(function, p) {
            return Err(refuse::unread(name, v.span()));
        }
        let v = match takes {
            Takes::Entries => entries_of_calcs(v).unwrap_or(v),
            _ => v,
        };
        let refused = |at| {
            let (expected, example) = takes.form(name).expect("form");
            refuse::argument(name, at, expected, example)
        };
        match (&takes, v.kind()) {
            (_, ValueKind::Nothing) => self.value(v),
            (Takes::Condition, ValueKind::List(_) | ValueKind::Record(_)) => Err(refused(v.span())),
            (Takes::Condition, _) => self.over_columns(name, v, ExprPlace::Filter, |l| {
                ConstantSpec::Rule(l.map(rule))
            }),
            (Takes::Entries, ValueKind::Record(entries)) => {
                let entry = |e: &Entry| {
                    let v = e.value();
                    let column = e.name().map(|n| n.name());
                    let form = match (v.kind(), column) {
                        (ValueKind::Nothing, Some(c)) => {
                            return Err(refuse::no_calculation(c, v.span(), false));
                        }
                        (ValueKind::Nothing | ValueKind::List(_) | ValueKind::Record(_), _) => {
                            return Err(refused(v.span()));
                        }
                        _ => self.over_columns(name, v, ExprPlace::Calculation, |l| {
                            ConstantSpec::Calc(l.map(|expr| CalcDef {
                                expr,
                                ty: None,
                                names: None,
                            }))
                        })?,
                    };
                    Ok(self.item(column, form, v))
                };
                let entries = entries.iter().map(entry).collect::<Result<_, _>>()?;
                Ok(Form::List(entries, None))
            }
            (Takes::Entries, _) => Err(refused(v.span())),
            (Takes::Column { many: true }, ValueKind::List(items)) => {
                let item = |v| Ok(self.item(None, self.column(name, true, v)?, v));
                let items = items
                    .iter()
                    .map(item)
                    .collect::<Result<Vec<_>, Refusal>>()?;
                Ok(self.names_of_columns(items))
            }
            (Takes::Column { many }, _) => match self.column(name, *many, v)? {
                // One name is the list of it, so that both spellings are one declaration.
                form @ Form::Constant(ConstantSpec::Value { .. }) if *many => {
                    Ok(self.names_of_columns(vec![self.item(None, form, v)]))
                }
                form => Ok(form),
            },
            (Takes::Strings, ValueKind::Expression(e))
                if matches!(e.kind(), ParsedExprKind::String(_)) =>
            {
                Ok(self.list(vec![self.item(None, self.value(v)?, v)]))
            }
            // `of = {crp_high: crp}`, whose names of columns stand bare.
            (Takes::Facts, ValueKind::Record(entries)) if name == "of" => {
                let entry = |e: &Entry| {
                    let form = match e.value().kind() {
                        ValueKind::Expression(of) => match bare_column(of) {
                            Some(column) => self.text_constant(&column),
                            None => self.expression(of)?,
                        },
                        _ => self.value(e.value())?,
                    };
                    Ok(self.item(e.name().map(|n| n.name()), form, e.value()))
                };
                let entries = entries.iter().map(entry).collect::<Result<_, Refusal>>()?;
                Ok(Form::List(entries, None))
            }
            _ => self.value(v),
        }
    }

    fn item(
        &self,
        name: Option<&str>,
        form: Form<Constant<'a>>,
        v: &Value,
    ) -> GivenArgument<Constant<'a>> {
        GivenArgument {
            name: name.map(str::to_string),
            form,
            text: self.written(v.span()),
        }
    }

    /// The list of `items`, each a name of a column or an `each()`: one constant where each is a
    /// name, so that a parameter without a type takes them as an array of strings.
    fn names_of_columns(&self, items: Vec<GivenArgument<Constant<'a>>>) -> Form<Constant<'a>> {
        match self.list(items) {
            Form::List(items, None) => Form::List(self.lists_of_one(items), None),
            Form::List(items, Some(whole)) if !items.is_empty() => Form::Constant(whole),
            list => list,
        }
    }

    /// Each value of `items` as the list of it, the type that the core gives a name of a column
    /// beside an `each()`.
    fn lists_of_one(
        &self,
        items: Vec<GivenArgument<Constant<'a>>>,
    ) -> Vec<GivenArgument<Constant<'a>>> {
        let of = |a: GivenArgument<Constant<'a>>| {
            let form = match a.form {
                Form::Constant(ConstantSpec::Value { value, .. }) if value.literal().is_some() => {
                    let one = value.literal().cloned().into_iter().collect();
                    Form::Constant(self.constant(Literal::List(one), false))
                }
                form => form,
            };
            GivenArgument { form, ..a }
        };
        items.into_iter().map(of).collect()
    }

    fn text_constant(&self, text: &str) -> Form<Constant<'a>> {
        Form::Constant(self.constant(Literal::Character(text.into()), true))
    }

    /// The constant that `of` makes of `v`, an expression over the columns of a table for the
    /// parameter `name`.
    fn over_columns(
        &self,
        name: &str,
        v: &Value,
        place: ExprPlace,
        of: impl Fn(Result<Logic, DeclError>) -> Constant<'a>,
    ) -> Read<'a> {
        let read;
        // A step keeps the condition of `rule()` alone.
        if is_rule(v) && condition_of_rule(v).is_none() {
            let (expected, example) = Takes::Condition.form(name).expect("form");
            return Err(refuse::argument(name, v.span(), expected, example));
        }
        let v = condition_of_rule(v).unwrap_or(v);
        let written = match v.kind() {
            ValueKind::Expression(e) => Some(e),
            ValueKind::Call(c) => c.expression(),
            _ => None,
        };
        let e = match written {
            Some(e) => e,
            None => {
                read = expression_of(v, self.text, place)?;
                &read
            }
        };
        if let Some((op, _, column)) = over_rows(e) {
            let column = self.written(column);
            return Err(refuse::every_row(op, &column, true, name, v.span()));
        }
        if let Some((op, name, at)) = flag_of(e) {
            return Err(refuse::flag_in_step(op, &name, at));
        }
        let mut names = Vec::new();
        marked_names(e, &mut names);
        if let Some(name) = names.iter().find(|n| !self.is_own(n)) {
            return Ok(Form::Constant(of(Err(session_value_read(
                self.line, self.step, name,
            )))));
        }
        Ok(Form::Constant(of(Ok(from_parsed(e, place, self)?))))
    }

    /// Whether `name` is a parameter or a step of the workflow.
    fn is_own(&self, name: &str) -> bool {
        self.own.iter().any(|n| n == name)
    }

    /// The constant of the names of columns that reads `x`, a name with the mark `@`: no value
    /// of a parameter or a step is known before the run, and no step reads the session's.
    fn marked(
        &self,
        x: &ParsedExpr,
        of: impl Fn(Result<Logic, DeclError>) -> Constant<'a>,
    ) -> Constant<'a> {
        let ParsedExprKind::SessionValue(names) = x.kind() else {
            unreachable!("`@`")
        };
        let name = &*names[0].0;
        if self.is_own(name) {
            return ConstantSpec::Unheld(UnheldConstant::Reads(name.to_string()));
        }
        of(Err(session_value_read(self.line, self.step, name)))
    }

    /// The column that `v`, an argument for the parameter `name` or an item of its list, names,
    /// or the `each()` that selects several where `many` holds.
    fn column(&self, name: &str, many: bool, v: &Value) -> Read<'a> {
        if let Some(e) = each_of(v).filter(|_| many) {
            return Ok(Form::Constant(match e.session_value() {
                Some(x) => self.marked(x, ConstantSpec::Each),
                None => ConstantSpec::Each(Ok(self.session.logic(e, ExprPlace::Calculation)?)),
            }));
        }
        if let ValueKind::Expression(e) = v.kind() {
            match e.kind() {
                ParsedExprKind::String(_) => return self.expression(e),
                ParsedExprKind::SessionValue(_) => {
                    return Ok(Form::Constant(self.marked(e, ConstantSpec::Each)));
                }
                ParsedExprKind::Path(_) => {
                    return match bare_column(e) {
                        Some(column) => Ok(self.text_constant(&column)),
                        None => Err(refuse::name_without_backticks(
                            &self.written(v.span()),
                            v.span(),
                            None,
                        )),
                    };
                }
                _ => {}
            }
        }
        let (expected, example) = Takes::Column { many }.form(name).expect("form");
        let found = matches!(v.kind(), ValueKind::Expression(_)).then(|| self.written(v.span()));
        Err(refuse::not_columns(
            name,
            v.span(),
            expected,
            found,
            example,
        ))
    }
}

/// The first name of `e` that gives the `skip_missing` of a call: the function, the name, and
/// its place.
fn flag_of(e: &ParsedExpr) -> Option<(Operator, String, SourceSpan)> {
    if let ParsedExprKind::Call { op, args } = e.kind()
        && let [of] = &**args
        && let ParsedExprKind::SkipMissing(items) = of.kind()
        && let Some(flag) = items.last()
        && let ParsedExprKind::SessionValue(names) | ParsedExprKind::Path(names) = flag.kind()
    {
        return Some((*op, names[0].0.to_string(), flag.span()));
    }
    e.operands().iter().find_map(flag_of)
}

/// `@min_age` in an expression of a step is a value of the workflow, which the run gives.
impl SessionValues for Walk<'_, '_> {
    fn value(&self, path: &[&str]) -> Option<SessionValue> {
        let path = FieldPath::new(path)
            .ok()
            .filter(|p| self.is_own(p.first()))?;
        Some(SessionValue::Source(path))
    }

    fn names(&self) -> Vec<&str> {
        self.own.iter().map(String::as_str).collect()
    }
}

/// The name of the column that `e` is, a bare name.
fn bare_column(e: &ParsedExpr) -> Option<String> {
    match e.kind() {
        ParsedExprKind::Path(names) if names.len() == 1 => Some(names[0].0.to_string()),
        _ => None,
    }
}
