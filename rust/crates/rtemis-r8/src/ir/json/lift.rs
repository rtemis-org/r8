//! The writer of the forms of the IR: each type of the IR as its form, each
//! default in the document form of its type ([`Literal::to_tree`]) against
//! the lookup of the writer ([`super::Mirrored::to_form`]).
//! spec: R8/class-system#ir-document

use super::forms::{
    ColumnForm, ColumnName, DocumentForm, EnumForm, FieldForm, FieldTypeForm, FunctionForm,
    ImplForm, ImplMethodForm, MethodForm, ParamDefForm, ParamForm, RequiredFieldForm,
    ReturnTypeForm, RuleForm, StructForm, TableForm, TraitForm, TypeForm, TypedImplMethodForm,
    VariantForm, VariantKindForm,
};
use super::self_describing::forms;
use crate::ir::{
    ColumnDef, EnumDef, FieldDef, FieldType, FunctionDef, ImplDef, ImplMethod, IrDocument, Literal,
    LiteralError, MethodDef, ParamDef, RequiredField, ReturnType, StructDef, TableDef, TraitDef,
    TypeDef, VariantKind,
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
}
