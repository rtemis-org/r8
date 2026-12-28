//! The writer of the forms of the IR: each type of the IR as its form, each
//! default in the document form of its type ([`Literal::to_tree`]) against
//! the lookup of the writer ([`super::Mirrored::to_form`]).

use super::forms::{
    ArgumentForm, BranchForm, CalcForm, CalleeForm, ColumnForm, ColumnName, CommandForm,
    ConstantForm, ConstantItemForm, DocumentForm, EnumForm, FieldForm, FieldTypeForm, FunctionForm,
    ImplForm, ImplMethodForm, LabeledOutputForm, MethodForm, OutputForm, ParamDefForm, ParamForm,
    PathForm, ProgramArgumentForm, ProgramForm, ProgramResultForm, QuestionForm, RequiredFieldForm,
    ReturnTypeForm, RuleForm, StepArgumentForm, StepCallForm, StepForm, StepValueForm, StructForm,
    TableForm, TraitForm, TypeForm, TypedImplMethodForm, VariableForm, VariantForm,
    VariantKindForm, WorkflowForm,
};
use super::self_describing::forms;
use crate::ir::{
    Action, Argument, Branch, Callee, ColumnDef, Constant, EnumDef, FieldDef, FieldType,
    FunctionDef, ImplDef, ImplMethod, IrDocument, Literal, LiteralError, MethodDef, Output,
    ParamDef, ProgramArgument, ProgramResult, ProgramStep, QuestionDef, RequiredField, ReturnType,
    Step, StepCall, StepValue, StructDef, TableDef, TraitDef, TypeDef, VariantKind, WorkflowDef,
};
use crate::rules::TypeLookup;
use crate::tree::Tree;

/// The writer of forms.
pub(crate) struct Lift<'a> {
    /// The types that the defaults write against.
    pub lookup: &'a dyn TypeLookup,
    /// A default that does not write against the lookup, such as one of an
    /// enum absent from it, writes as `null`: the form that the hashes of
    /// declarations read ([`crate::canonical`]).
    pub lenient: bool,
}

type Lifted<T> = Result<T, LiteralError>;

impl Lift<'_> {
    pub(crate) fn document(&self, d: &IrDocument) -> Lifted<DocumentForm> {
        Ok(DocumentForm {
            ir_version: d.ir_version,
            namespace: d.namespace.clone(),
            types: d
                .types
                .iter()
                .map(|t| self.type_def(t))
                .collect::<Lifted<_>>()?,
            traits: d
                .traits
                .iter()
                .map(|t| self.trait_def(t))
                .collect::<Lifted<_>>()?,
            impls: d
                .impls
                .iter()
                .map(|x| self.impl_def(x))
                .collect::<Lifted<_>>()?,
            functions: (d.functions.iter())
                .map(|f| self.function(f))
                .collect::<Lifted<_>>()?,
            workflows: (d.workflows.iter())
                .map(|f| self.workflow(f))
                .collect::<Lifted<_>>()?,
        })
    }

    pub(crate) fn type_def(&self, t: &TypeDef) -> Lifted<TypeForm> {
        Ok(match t {
            TypeDef::Struct(s) => TypeForm::Struct(self.struct_def(s)?),
            TypeDef::Enum(e) => TypeForm::Enum(self.enum_def(e)?),
            TypeDef::Table(t) => TypeForm::Table(self.table_def(t)?),
        })
    }

    pub(crate) fn struct_def(&self, s: &StructDef) -> Lifted<StructForm> {
        Ok(StructForm {
            name: s.name.clone(),
            description: s.description.clone(),
            version: s.version,
            fields: self.fields(&s.fields)?,
            extends: s.extends.clone(),
            rules: s.rules.iter().map(RuleForm::of).collect(),
            extensions: forms(&s.extensions),
        })
    }

    pub(crate) fn enum_def(&self, e: &EnumDef) -> Lifted<EnumForm> {
        Ok(EnumForm {
            name: e.name.clone(),
            description: e.description.clone(),
            tag: e.tag.clone(),
            version: e.version,
            variants: (e.variants.iter())
                .map(|v| {
                    Ok(VariantForm {
                        name: v.name.clone(),
                        description: v.description.clone(),
                        kind: match &v.kind {
                            VariantKind::Unit => VariantKindForm::Unit,
                            VariantKind::Struct { fields, rules } => VariantKindForm::Struct {
                                fields: self.fields(fields)?,
                                rules: rules.iter().map(RuleForm::of).collect(),
                            },
                            VariantKind::Newtype { of } => {
                                VariantKindForm::Newtype { of: of.clone() }
                            }
                        },
                    })
                })
                .collect::<Lifted<_>>()?,
            extensions: forms(&e.extensions),
        })
    }

    pub(crate) fn table_def(&self, t: &TableDef) -> Lifted<TableForm> {
        Ok(TableForm {
            name: t.name.clone(),
            description: t.description.clone(),
            version: t.version,
            columns: t
                .columns
                .iter()
                .map(|c| self.column(c))
                .collect::<Lifted<_>>()?,
            open: t.open,
            rules: t.rules.iter().map(RuleForm::of).collect(),
            extensions: forms(&t.extensions),
        })
    }

    fn fields(&self, fields: &[FieldDef]) -> Lifted<Vec<FieldForm>> {
        fields.iter().map(|f| self.field(f)).collect()
    }

    pub(crate) fn field(&self, f: &FieldDef) -> Lifted<FieldForm> {
        Ok(FieldForm {
            name: f.name.clone(),
            ty: self.field_type(&f.ty)?,
            default: self.default(&f.default, &f.ty)?,
            description: f.description.clone(),
            sensitive: f.sensitive,
            unit: f.unit.clone(),
            resolve: f.resolve.clone(),
            inherited_from: f.inherited_from.clone(),
            extensions: f.extensions.as_deref().map(|m| Box::new(forms(m))),
        })
    }

    pub(crate) fn column(&self, c: &ColumnDef) -> Lifted<ColumnForm> {
        let f = &c.field;
        Ok(ColumnForm {
            name: ColumnName(f.name.clone()),
            ty: self.field_type(&f.ty)?,
            default: self.default(&f.default, &f.ty)?,
            description: f.description.clone(),
            sensitive: f.sensitive,
            unit: f.unit.clone(),
            unique: c.unique,
            required: c.required,
            extensions: f.extensions.as_deref().map(|m| Box::new(forms(m))),
        })
    }

    /// The document form of the default `d` of a field or a parameter of
    /// type `ty`.
    fn default(&self, d: &Option<Box<Literal>>, ty: &FieldType) -> Lifted<Option<Box<Tree>>> {
        let Some(l) = d else { return Ok(None) };
        match l.to_tree(ty, self.lookup) {
            Ok(t) => Ok(Some(Box::new(t))),
            Err(_) if self.lenient => Ok(Some(Box::new(Tree::Null))),
            Err(e) => Err(e),
        }
    }

    pub(crate) fn field_type(&self, t: &FieldType) -> Lifted<FieldTypeForm> {
        let inner = |t: &FieldType| self.field_type(t).map(Box::new);
        Ok(match t {
            FieldType::Logical => FieldTypeForm::Logical,
            FieldType::Integer(x) => FieldTypeForm::Integer(x.clone()),
            FieldType::Position => FieldTypeForm::Position,
            FieldType::Double(x) => FieldTypeForm::Double(x.clone()),
            FieldType::Character(x) => FieldTypeForm::Character(x.clone()),
            FieldType::Raw => FieldTypeForm::Raw,
            FieldType::Date => FieldTypeForm::Date,
            FieldType::Posixct {
                zone,
                round_to_microsecond,
            } => FieldTypeForm::Posixct {
                zone: zone.clone(),
                round_to_microsecond: *round_to_microsecond,
            },
            FieldType::PosixctOpen {
                round_to_microsecond,
            } => FieldTypeForm::PosixctOpen {
                round_to_microsecond: *round_to_microsecond,
            },
            FieldType::CivilDatetime => FieldTypeForm::CivilDatetime,
            FieldType::Factor {
                levels,
                ordered,
                missing,
            } => FieldTypeForm::Factor {
                levels: levels.clone(),
                ordered: *ordered,
                missing: *missing,
            },
            FieldType::FactorOpen { ordered, missing } => FieldTypeForm::FactorOpen {
                ordered: *ordered,
                missing: *missing,
            },
            FieldType::Matrix {
                element,
                nrow,
                ncol,
            } => FieldTypeForm::Matrix {
                element: inner(element)?,
                nrow: *nrow,
                ncol: *ncol,
            },
            FieldType::Array { element, dim } => FieldTypeForm::Array {
                element: inner(element)?,
                dim: dim.clone(),
            },
            FieldType::SparseMatrix {
                element,
                nrow,
                ncol,
            } => FieldTypeForm::SparseMatrix {
                element: inner(element)?,
                nrow: *nrow,
                ncol: *ncol,
            },
            FieldType::MatrixOf { of } => FieldTypeForm::MatrixOf { of: of.clone() },
            FieldType::Table {
                columns,
                open,
                rules,
            } => FieldTypeForm::Table {
                columns: columns
                    .iter()
                    .map(|c| self.column(c))
                    .collect::<Lifted<_>>()?,
                open: *open,
                rules: rules.iter().map(RuleForm::of).collect(),
            },
            FieldType::TableOf { of } => FieldTypeForm::TableOf { of: of.clone() },
            FieldType::SemiStructured => FieldTypeForm::SemiStructured,
            FieldType::File {
                format,
                secondary_files,
            } => FieldTypeForm::File {
                format: format.clone(),
                secondary_files: secondary_files.clone(),
            },
            FieldType::Directory { must_contain } => FieldTypeForm::Directory {
                must_contain: must_contain.clone(),
            },
            FieldType::HostClass {
                host,
                package,
                class,
                system,
            } => FieldTypeForm::HostClass {
                host: host.clone(),
                package: package.clone(),
                class: class.clone(),
                system: *system,
            },
            FieldType::Vec {
                element,
                min_length,
                max_length,
                unique,
            } => FieldTypeForm::Vec {
                element: inner(element)?,
                min_length: *min_length,
                max_length: *max_length,
                unique: *unique,
            },
            FieldType::Option { inner: t } => FieldTypeForm::Option { inner: inner(t)? },
            FieldType::BtreeMap { value, keys } => FieldTypeForm::BtreeMap {
                value: inner(value)?,
                keys: keys.clone(),
            },
            FieldType::IndexMap { value, keys } => FieldTypeForm::IndexMap {
                value: inner(value)?,
                keys: keys.clone(),
            },
            FieldType::Named { name } => FieldTypeForm::Named { name: name.clone() },
            FieldType::Dyn { r#trait } => FieldTypeForm::Dyn {
                r#trait: r#trait.clone(),
            },
            FieldType::Subtype { of } => FieldTypeForm::Subtype { of: of.clone() },
        })
    }

    fn params(&self, params: &[ParamDef]) -> Lifted<Vec<ParamDefForm>> {
        params.iter().map(|p| self.param(p)).collect()
    }

    /// The form of a parameter. The default of a parameter without a type,
    /// which no reader builds, writes as a value of `type_semi_structured()`.
    pub(crate) fn param(&self, p: &ParamDef) -> Lifted<ParamDefForm> {
        let q = match p {
            ParamDef::Name(n) => return Ok(ParamDefForm::Name(n.clone())),
            ParamDef::Full(q) => q,
        };
        Ok(ParamDefForm::Full(ParamForm {
            name: q.name.clone(),
            dispatch: q.dispatch,
            ty: q.ty.as_ref().map(|t| self.field_type(t)).transpose()?,
            default: self.default(
                &q.default,
                q.ty.as_ref().unwrap_or(&FieldType::SemiStructured),
            )?,
            host_default: q.host_default.clone(),
            decided_default: q.decided_default,
            compute: q.compute.clone(),
            description: q.description.clone(),
            columns_of: q.columns_of.clone(),
        }))
    }

    fn return_type(&self, r: &Option<ReturnType>) -> Lifted<Option<ReturnTypeForm>> {
        r.as_ref()
            .map(|r| match r {
                ReturnType::SelfType(m) => Ok(ReturnTypeForm::SelfType(*m)),
                ReturnType::Type(t) => Ok(ReturnTypeForm::Type(Box::new(self.field_type(t)?))),
            })
            .transpose()
    }

    pub(crate) fn method(&self, m: &MethodDef) -> Lifted<MethodForm> {
        Ok(MethodForm {
            name: m.name.clone(),
            description: m.description.clone(),
            params: self.params(&m.params)?,
            positional: m.positional,
            return_type: self.return_type(&m.return_type)?,
            stochastic: m.stochastic,
            has_default_impl: m.has_default_impl,
            rules: m.rules.iter().map(RuleForm::of).collect(),
            ensures: m.ensures.iter().map(RuleForm::of).collect(),
        })
    }

    pub(crate) fn required_field(&self, r: &RequiredField) -> Lifted<RequiredFieldForm> {
        Ok(RequiredFieldForm {
            name: r.name.clone(),
            ty: self.field_type(&r.ty)?,
            description: r.description.clone(),
        })
    }

    pub(crate) fn trait_def(&self, t: &TraitDef) -> Lifted<TraitForm> {
        Ok(TraitForm {
            name: t.name.clone(),
            description: t.description.clone(),
            methods: t
                .methods
                .iter()
                .map(|m| self.method(m))
                .collect::<Lifted<_>>()?,
            required_fields: (t.required_fields.iter())
                .map(|r| self.required_field(r))
                .collect::<Lifted<_>>()?,
            supertraits: t.supertraits.clone(),
            tag: t.tag.clone(),
            generic: t.generic,
            extra_type_params: t.extra_type_params,
        })
    }

    pub(crate) fn function(&self, f: &FunctionDef) -> Lifted<FunctionForm> {
        Ok(FunctionForm {
            name: f.name.clone(),
            description: f.description.clone(),
            version: f.version,
            params: self.params(&f.params)?,
            positional: f.positional,
            return_type: self.return_type(&f.return_type)?,
            rules: f.rules.iter().map(RuleForm::of).collect(),
            ensures: f.ensures.iter().map(RuleForm::of).collect(),
            typed: f.typed,
            stochastic: f.stochastic,
            on: f.on.clone(),
        })
    }

    pub(crate) fn impl_def(&self, x: &ImplDef) -> Lifted<ImplForm> {
        Ok(ImplForm {
            r#trait: x.r#trait.clone(),
            type_args: x.type_args.clone(),
            target: x.target.clone(),
            tag_value: x.tag_value.clone(),
            methods: (x.methods.iter())
                .map(|m| match m {
                    ImplMethod::Name(n) => Ok(ImplMethodForm::Name(n.clone())),
                    ImplMethod::Typed(t) => Ok(ImplMethodForm::Typed(TypedImplMethodForm {
                        name: t.name.clone(),
                        return_type: self.field_type(&t.return_type)?,
                    })),
                })
                .collect::<Lifted<_>>()?,
        })
    }

    pub(crate) fn workflow(&self, w: &WorkflowDef) -> Lifted<WorkflowForm> {
        Ok(WorkflowForm {
            name: w.name.clone(),
            description: w.description.clone(),
            params: self.params(&w.params)?,
            positional: w.positional,
            return_type: (w.return_type.as_ref())
                .map(|t| self.field_type(t))
                .transpose()?,
            rules: w.rules.iter().map(RuleForm::of).collect(),
            steps: (w.steps.iter())
                .map(|s| self.step(s))
                .collect::<Lifted<_>>()?,
        })
    }

    fn step(&self, s: &Step) -> Lifted<StepForm> {
        Ok(StepForm {
            name: s.name.clone(),
            value: match &s.value {
                StepValue::Always(Action::Call(c)) => StepValueForm::Call(self.step_call(c)?),
                StepValue::Always(Action::Question(q)) => {
                    StepValueForm::Question(self.question(q)?)
                }
                StepValue::Always(Action::Program(p)) => StepValueForm::Program(self.program(p)?),
                StepValue::If {
                    condition,
                    then,
                    otherwise,
                } => StepValueForm::If {
                    condition: condition.to_tree(),
                    then: self.branch(then)?,
                    otherwise: (otherwise.as_ref()).map(|b| self.branch(b)).transpose()?,
                },
            },
        })
    }

    fn branch(&self, b: &Branch) -> Lifted<BranchForm> {
        Ok(match b {
            Branch::Action(Action::Call(c)) => BranchForm::Call(self.step_call(c)?),
            Branch::Action(Action::Question(q)) => BranchForm::Question(self.question(q)?),
            Branch::Action(Action::Program(p)) => BranchForm::Program(self.program(p)?),
            Branch::Earlier(p) => BranchForm::Earlier {
                path: PathForm(p.clone()),
            },
        })
    }

    fn step_call(&self, c: &StepCall) -> Lifted<StepCallForm> {
        let name = c.callee.qualified_name().clone();
        Ok(StepCallForm {
            callee: match &c.callee {
                Callee::Function(_) => CalleeForm::Function { name },
                Callee::Generic(_) => CalleeForm::Generic { name },
                Callee::Struct(_) => CalleeForm::Struct { name },
                Callee::Variant(_, variant) => CalleeForm::Variant {
                    name,
                    variant: variant.clone(),
                },
            },
            args: self.arguments(&c.args)?,
        })
    }

    fn question(&self, q: &QuestionDef) -> Lifted<QuestionForm> {
        Ok(QuestionForm {
            ty: self.field_type(&q.ty)?,
            show: q.show.clone().map(PathForm),
        })
    }

    fn program(&self, p: &ProgramStep) -> Lifted<ProgramForm> {
        let argument = |a: &ProgramArgument| match a {
            ProgramArgument::Text(text) => ProgramArgumentForm::Text { text: text.clone() },
            ProgramArgument::Source(p) => ProgramArgumentForm::Source {
                path: PathForm(p.clone()),
            },
        };
        let output = |o: &Output| -> Lifted<OutputForm> {
            Ok(OutputForm {
                name: o.name.clone(),
                ty: self.field_type(&o.ty)?,
            })
        };
        Ok(ProgramForm {
            stdin: p.stdin.clone().map(PathForm),
            commands: (p.commands.iter())
                .map(|c| CommandForm {
                    program: c.program.clone(),
                    args: c.args.iter().map(argument).collect(),
                    env: (c.env.iter())
                        .map(|(name, value)| VariableForm {
                            name: name.clone(),
                            value: argument(value),
                        })
                        .collect(),
                    pass_env: c.pass_env.clone(),
                })
                .collect(),
            result: match &p.result {
                ProgramResult::Written(o) => ProgramResultForm::Written(output(o)?),
                ProgramResult::Printed(o) => ProgramResultForm::Printed(output(o)?),
                ProgramResult::Several(outputs) => ProgramResultForm::Several {
                    outputs: (outputs.iter())
                        .map(|(label, o)| {
                            let OutputForm { name, ty } = output(o)?;
                            let label = label.clone();
                            Ok(LabeledOutputForm { label, name, ty })
                        })
                        .collect::<Lifted<_>>()?,
                },
            },
        })
    }

    fn arguments(&self, args: &[(Box<str>, Argument)]) -> Lifted<Vec<StepArgumentForm>> {
        (args.iter())
            .map(|(name, a)| {
                Ok(StepArgumentForm {
                    name: name.clone(),
                    value: match a {
                        Argument::Source(p) => ArgumentForm::Source {
                            path: PathForm(p.clone()),
                        },
                        Argument::Constant(c) => ArgumentForm::Constant {
                            constant: self.constant(c)?,
                        },
                        Argument::Function(q) => ArgumentForm::Function { name: q.clone() },
                        Argument::Named(args) => ArgumentForm::Named {
                            args: self.arguments(args)?,
                        },
                    },
                })
            })
            .collect()
    }

    fn constant(&self, c: &Constant) -> Lifted<ConstantForm> {
        Ok(match c {
            Constant::Value { ty, value } => ConstantForm::Value {
                ty: self.field_type(ty)?,
                value: match value.to_tree(ty, self.lookup) {
                    Err(_) if self.lenient => Tree::Null,
                    t => t?,
                },
            },
            Constant::Rule(r) => ConstantForm::Rule {
                rule: RuleForm::of(r),
            },
            Constant::Calc(c) => ConstantForm::Calc(CalcForm {
                expr: c.expr.to_tree(),
                ty: c.ty.as_ref().map(|t| self.field_type(t)).transpose()?,
                names: c.names.clone(),
            }),
            Constant::Each(e) => ConstantForm::Each { expr: e.to_tree() },
            Constant::Type(t) => ConstantForm::Type {
                ty: self.field_type(t)?,
            },
            Constant::List(items) => ConstantForm::List {
                items: (items.iter())
                    .map(|(name, c)| {
                        Ok(ConstantItemForm {
                            name: name.clone(),
                            constant: self.constant(c)?,
                        })
                    })
                    .collect::<Lifted<_>>()?,
            },
        })
    }
}
