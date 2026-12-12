//! The first phase of a read: the forms of a document lowered to the typed
//! IR, each default set aside with its place and its type for the second
//! phase ([`super::resolve`]).
//! spec: R8/class-system#ir-document

use super::forms::{
    ColumnForm, DocumentForm, FieldForm, FieldTypeForm, FunctionForm, ImplForm, ImplMethodForm,
    MethodForm, ParamDefForm, RequiredFieldForm, ReturnTypeForm, TraitForm, TypeForm,
    VariantKindForm,
};
use crate::ir::check::{param_default_error, too_deep_error, type_fits};
use crate::ir::{
    ColumnDef, DeclError, EnumDef, FieldDef, FieldType, FunctionDef, ImplDef, ImplMethod,
    IrDocument, MethodDef, Param, ParamDef, RequiredField, ReturnType, StructDef, TableDef,
    TraitDef, TypeDef, TypedImplMethod, VariantDef, VariantKind,
};
use crate::tree::Tree;
use crate::validate::MAX_NESTING;

/// A default of a document: the second phase builds its literal by its type.
pub(super) struct Pending {
    /// The position of the document in the documents read.
    pub doc: usize,
    /// The JSON Pointer of the default within its document.
    pub path: String,
    /// The name of the field, the column, or the parameter.
    pub name: Box<str>,
    /// The type of the field, the column, or the parameter.
    pub ty: FieldType,
    /// The default as the document writes it.
    pub tree: Tree,
}

/// The lowering of one document: its defaults go to `pending`, and the
/// problems that the lowering finds to `problems`, each with the position of
/// its document.
pub(super) struct Lower<'a> {
    /// The position of the document in the documents read.
    pub doc: usize,
    /// The defaults read, in the order of the document.
    pub pending: &'a mut Vec<Pending>,
    /// The problems found.
    pub problems: &'a mut Vec<(usize, DeclError)>,
}

impl Lower<'_> {
    /// The typed IR of the document `d`.
    pub fn document(&mut self, d: DocumentForm) -> IrDocument {
        IrDocument {
            ir_version: d.ir_version,
            namespace: d.namespace,
            types: (d.types.into_iter().enumerate())
                .map(|(i, t)| self.type_def(t, &format!("/types/{i}")))
                .collect(),
            traits: (d.traits.into_iter().enumerate())
                .map(|(i, t)| self.trait_def(t, &format!("/traits/{i}")))
                .collect(),
            impls: (d.impls.into_iter().enumerate())
                .map(|(i, x)| self.impl_def(x, &format!("/impls/{i}")))
                .collect(),
            functions: (d.functions.into_iter().enumerate())
                .map(|(i, f)| self.function(f, &format!("/functions/{i}")))
                .collect(),
        }
    }

    fn type_def(&mut self, t: TypeForm, path: &str) -> TypeDef {
        match t {
            TypeForm::Struct(s) => TypeDef::Struct(StructDef {
                name: s.name,
                description: s.description,
                version: s.version,
                fields: self.fields(s.fields, &format!("{path}/fields")),
                extends: s.extends,
                rules: s.rules,
                migrations: s.migrations,
                aliases: s.aliases,
                extensions: s.extensions,
            }),
            TypeForm::Enum(e) => TypeDef::Enum(EnumDef {
                name: e.name,
                description: e.description,
                tag: e.tag,
                version: e.version,
                variants: (e.variants.into_iter().enumerate())
                    .map(|(i, v)| {
                        let vpath = format!("{path}/variants/{i}");
                        VariantDef {
                            name: v.name,
                            description: v.description,
                            kind: match v.kind {
                                VariantKindForm::Unit => VariantKind::Unit,
                                VariantKindForm::Struct { fields, rules } => VariantKind::Struct {
                                    fields: self.fields(fields, &format!("{vpath}/fields")),
                                    rules,
                                },
                                VariantKindForm::Newtype { of } => VariantKind::Newtype { of },
                            },
                        }
                    })
                    .collect(),
                migrations: e.migrations,
                aliases: e.aliases,
                extensions: e.extensions,
            }),
            TypeForm::Table(t) => TypeDef::Table(TableDef {
                name: t.name,
                description: t.description,
                version: t.version,
                columns: (t.columns.into_iter().enumerate())
                    .map(|(i, c)| self.column(c, &format!("{path}/columns/{i}")))
                    .collect(),
                open: t.open,
                rules: t.rules,
                migrations: t.migrations,
                aliases: t.aliases,
                extensions: t.extensions,
            }),
        }
    }

    fn fields(&mut self, fields: Vec<FieldForm>, path: &str) -> Vec<FieldDef> {
        (fields.into_iter().enumerate())
            .map(|(i, f)| self.field(f, &format!("{path}/{i}")))
            .collect()
    }

    /// The field of `f` at `path`. A field whose type nests deeper than
    /// [`MAX_NESTING`] levels, where the declaration check reads neither its
    /// type nor its defaults, is `too_deep` at its type where its type or
    /// the field holds a default.
    fn field(&mut self, f: FieldForm, path: &str) -> FieldDef {
        let type_path = format!("{path}/type");
        let start = self.pending.len();
        let ty = self.field_type(f.ty, &type_path);
        self.default(&f.default, &ty, f.name.as_str(), path);
        self.guard(&ty, start, &type_path);
        FieldDef {
            name: f.name,
            ty,
            default: f.default,
            description: f.description,
            sensitive: f.sensitive,
            unit: f.unit,
            resolve: f.resolve,
            inherited_from: f.inherited_from,
            extensions: f.extensions,
        }
    }

    fn column(&mut self, c: ColumnForm, path: &str) -> ColumnDef {
        let type_path = format!("{path}/type");
        let start = self.pending.len();
        let ty = self.field_type(c.ty, &type_path);
        self.default(&c.default, &ty, c.name.0.as_str(), path);
        self.guard(&ty, start, &type_path);
        ColumnDef {
            field: FieldDef {
                name: c.name.0,
                ty,
                default: c.default,
                description: c.description,
                sensitive: c.sensitive,
                unit: c.unit,
                resolve: None,
                inherited_from: None,
                extensions: c.extensions,
            },
            unique: c.unique,
            required: c.required,
        }
    }

    /// Sets aside the default `d` of `name`, of type `ty`, declared at
    /// `path`.
    fn default(&mut self, d: &Option<Box<Tree>>, ty: &FieldType, name: &str, path: &str) {
        if let Some(t) = d {
            self.pending.push(Pending {
                doc: self.doc,
                path: format!("{path}/default"),
                name: name.into(),
                ty: ty.clone(),
                tree: (**t).clone(),
            });
        }
    }

    /// Reports `too_deep` at `type_path` for a type `ty` that nests too deep
    /// and holds one of the defaults set aside since `start`, which leave the
    /// second phase.
    fn guard(&mut self, ty: &FieldType, start: usize, type_path: &str) {
        if self.pending.len() > start && !type_fits(ty, MAX_NESTING) {
            self.pending.truncate(start);
            self.problems.push((self.doc, too_deep_error(type_path)));
        }
    }

    fn field_type(&mut self, t: FieldTypeForm, path: &str) -> FieldType {
        let inner = |me: &mut Self, t: Box<FieldTypeForm>, member: &str| {
            Box::new(me.field_type(*t, &format!("{path}/{member}")))
        };
        match t {
            FieldTypeForm::Logical => FieldType::Logical,
            FieldTypeForm::Integer(x) => FieldType::Integer(x),
            FieldTypeForm::Position => FieldType::Position,
            FieldTypeForm::Double(x) => FieldType::Double(x),
            FieldTypeForm::Character(x) => FieldType::Character(x),
            FieldTypeForm::Raw => FieldType::Raw,
            FieldTypeForm::Date => FieldType::Date,
            FieldTypeForm::Posixct {
                zone,
                round_to_microsecond,
            } => FieldType::Posixct {
                zone,
                round_to_microsecond,
            },
            FieldTypeForm::PosixctOpen {
                round_to_microsecond,
            } => FieldType::PosixctOpen {
                round_to_microsecond,
            },
            FieldTypeForm::CivilDatetime => FieldType::CivilDatetime,
            FieldTypeForm::Factor {
                levels,
                ordered,
                missing,
            } => FieldType::Factor {
                levels,
                ordered,
                missing,
            },
            FieldTypeForm::FactorOpen { ordered, missing } => {
                FieldType::FactorOpen { ordered, missing }
            }
            FieldTypeForm::Matrix {
                element,
                nrow,
                ncol,
            } => FieldType::Matrix {
                element: inner(self, element, "element"),
                nrow,
                ncol,
            },
            FieldTypeForm::Array { element, dim } => FieldType::Array {
                element: inner(self, element, "element"),
                dim,
            },
            FieldTypeForm::SparseMatrix {
                element,
                nrow,
                ncol,
            } => FieldType::SparseMatrix {
                element: inner(self, element, "element"),
                nrow,
                ncol,
            },
            FieldTypeForm::MatrixOf { of } => FieldType::MatrixOf { of },
            FieldTypeForm::Table {
                columns,
                open,
                rules,
            } => FieldType::Table {
                columns: (columns.into_vec().into_iter().enumerate())
                    .map(|(i, c)| self.column(c, &format!("{path}/columns/{i}")))
                    .collect(),
                open,
                rules,
            },
            FieldTypeForm::TableOf { of } => FieldType::TableOf { of },
            FieldTypeForm::Json => FieldType::Json,
            FieldTypeForm::HostClass {
                host,
                package,
                class,
                system,
            } => FieldType::HostClass {
                host,
                package,
                class,
                system,
            },
            FieldTypeForm::Vec {
                element,
                min_length,
                max_length,
                unique,
            } => FieldType::Vec {
                element: inner(self, element, "element"),
                min_length,
                max_length,
                unique,
            },
            FieldTypeForm::Option { inner: t } => FieldType::Option {
                inner: inner(self, t, "inner"),
            },
            FieldTypeForm::BtreeMap { value, keys } => FieldType::BtreeMap {
                value: inner(self, value, "value"),
                keys,
            },
            FieldTypeForm::IndexMap { value, keys } => FieldType::IndexMap {
                value: inner(self, value, "value"),
                keys,
            },
            FieldTypeForm::Named { name } => FieldType::Named { name },
            FieldTypeForm::Dyn { r#trait } => FieldType::Dyn { r#trait },
            FieldTypeForm::Subtype { of } => FieldType::Subtype { of },
        }
    }

    fn params(&mut self, params: Vec<ParamDefForm>, path: &str) -> Vec<ParamDef> {
        (params.into_iter().enumerate())
            .map(|(i, p)| self.param(p, &format!("{path}/params/{i}")))
            .collect()
    }

    /// The parameter of `p` at `path`. A default of a parameter without a
    /// type is `param_default`, since a default is a value of its type.
    fn param(&mut self, p: ParamDefForm, path: &str) -> ParamDef {
        let q = match p {
            ParamDefForm::Name(n) => return ParamDef::Name(n),
            ParamDefForm::Full(q) => q,
        };
        let ty = q.ty.map(|t| self.field_type(t, &format!("{path}/type")));
        match &ty {
            Some(t) => self.default(&q.default, t, &q.name, path),
            None if q.default.is_some() => self.problems.push((
                self.doc,
                param_default_error(&format!("{path}/default"), &q.name),
            )),
            None => {}
        }
        ParamDef::Full(Param {
            name: q.name,
            dispatch: q.dispatch,
            ty,
            default: q.default,
            host_default: q.host_default,
            decided_default: q.decided_default,
            compute: q.compute,
            description: q.description,
            columns_of: q.columns_of,
        })
    }

    fn return_type(&mut self, r: Option<ReturnTypeForm>, path: &str) -> Option<ReturnType> {
        r.map(|r| match r {
            ReturnTypeForm::SelfType(m) => ReturnType::SelfType(m),
            ReturnTypeForm::Type(t) => ReturnType::Type(Box::new(
                self.field_type(*t, &format!("{path}/return_type")),
            )),
        })
    }

    fn method(&mut self, m: MethodForm, path: &str) -> MethodDef {
        MethodDef {
            name: m.name,
            description: m.description,
            params: self.params(m.params, path),
            positional: m.positional,
            return_type: self.return_type(m.return_type, path),
            stochastic: m.stochastic,
            has_default_impl: m.has_default_impl,
            rules: m.rules,
        }
    }

    fn required_field(&mut self, r: RequiredFieldForm, path: &str) -> RequiredField {
        RequiredField {
            name: r.name,
            ty: self.field_type(r.ty, &format!("{path}/type")),
            description: r.description,
        }
    }

    fn trait_def(&mut self, t: TraitForm, path: &str) -> TraitDef {
        TraitDef {
            name: t.name,
            description: t.description,
            methods: (t.methods.into_iter().enumerate())
                .map(|(i, m)| self.method(m, &format!("{path}/methods/{i}")))
                .collect(),
            required_fields: (t.required_fields.into_iter().enumerate())
                .map(|(i, r)| self.required_field(r, &format!("{path}/required_fields/{i}")))
                .collect(),
            supertraits: t.supertraits,
            tag: t.tag,
            generic: t.generic,
            extra_type_params: t.extra_type_params,
        }
    }

    fn function(&mut self, f: FunctionForm, path: &str) -> FunctionDef {
        FunctionDef {
            name: f.name,
            description: f.description,
            params: self.params(f.params, path),
            positional: f.positional,
            return_type: self.return_type(f.return_type, path),
            rules: f.rules,
            typed: f.typed,
            stochastic: f.stochastic,
            on: f.on,
        }
    }

    fn impl_def(&mut self, x: ImplForm, path: &str) -> ImplDef {
        ImplDef {
            r#trait: x.r#trait,
            type_args: x.type_args,
            target: x.target,
            tag_value: x.tag_value,
            methods: (x.methods.into_iter().enumerate())
                .map(|(i, m)| match m {
                    ImplMethodForm::Name(n) => ImplMethod::Name(n),
                    ImplMethodForm::Typed(t) => ImplMethod::Typed(TypedImplMethod {
                        name: t.name,
                        return_type: self
                            .field_type(t.return_type, &format!("{path}/methods/{i}/return_type")),
                    }),
                })
                .collect(),
        }
    }
}
