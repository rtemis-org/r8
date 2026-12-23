//! The lowering of the forms of a document to the typed IR, each default
//! read by its type ([`Literal::from_tree`]) against the lookup of the
//! lowering ([`super::read_document`], [`super::Mirrored::from_form`]).
//! spec: R8/class-system#ir-document

use std::collections::BTreeMap;

use super::forms::Extensions;
use super::forms::{
    ColumnForm, DocumentForm, EnumForm, FieldForm, FieldTypeForm, FunctionForm, ImplForm,
    ImplMethodForm, MethodForm, ParamDefForm, RequiredFieldForm, ReturnTypeForm, RuleForm,
    StructForm, TableForm, TraitForm, TypeForm, VariantKindForm,
};
use super::self_describing::Refusal;
use crate::ir::check::{
    default_invalid_error, extension_value_invalid_error, param_default_error, too_deep_error,
    type_fits,
};
use crate::ir::{
    ColumnDef, DeclError, EnumDef, FieldDef, FieldType, FunctionDef, ImplDef, ImplMethod,
    IrDocument, Literal, Logic, MethodDef, Param, ParamDef, RequiredField, ReturnType, RuleDef,
    StructDef, TableDef, TraitDef, TypeDef, TypedImplMethod, VariantDef, VariantKind,
    field_default,
};
use crate::rules::TypeLookup;
use crate::tree::Tree;
use crate::validate::MAX_NESTING;

/// The lowering of the forms of one document. Each default reads against
/// `lookup`; without one, the lowering gives the declarations without their
/// defaults, which are the lookup of a second lowering of the same forms.
pub(super) struct Lower<'a> {
    /// The position of the document in the documents read.
    pub doc: usize,
    /// The types that the defaults read against.
    pub lookup: Option<&'a dyn TypeLookup>,
    /// The problems found, each with the position of its document.
    pub problems: &'a mut Vec<(usize, DeclError)>,
    /// The number of defaults that the forms hold, read so far.
    pub seen: usize,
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

    pub(super) fn type_def(&mut self, t: TypeForm, path: &str) -> TypeDef {
        match t {
            TypeForm::Struct(s) => TypeDef::Struct(self.struct_def(s, path)),
            TypeForm::Enum(e) => TypeDef::Enum(self.enum_def(e, path)),
            TypeForm::Table(t) => TypeDef::Table(self.table_def(t, path)),
        }
    }

    pub(super) fn struct_def(&mut self, s: StructForm, path: &str) -> StructDef {
        StructDef {
            name: s.name,
            description: s.description,
            version: s.version,
            fields: self.fields(s.fields, &format!("{path}/fields")),
            extends: s.extends,
            rules: self.rules(s.rules, path),
            extensions: self.extensions(s.extensions, path),
        }
    }

    pub(super) fn enum_def(&mut self, e: EnumForm, path: &str) -> EnumDef {
        EnumDef {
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
                                rules: self.rules(rules, &vpath),
                            },
                            VariantKindForm::Newtype { of } => VariantKind::Newtype { of },
                        },
                    }
                })
                .collect(),
            extensions: self.extensions(e.extensions, path),
        }
    }

    pub(super) fn table_def(&mut self, t: TableForm, path: &str) -> TableDef {
        TableDef {
            name: t.name,
            description: t.description,
            version: t.version,
            columns: (t.columns.into_iter().enumerate())
                .map(|(i, c)| self.column(c, &format!("{path}/columns/{i}")))
                .collect(),
            open: t.open,
            rules: self.rules(t.rules, path),
            extensions: self.extensions(t.extensions, path),
        }
    }

    /// The rules of `rules`, of the scope at `path` (`{path}/rules`), each
    /// expression read by [`crate::rules::read()`]: a form outside the dialect
    /// is a problem at its JSON Pointer, and the expression reads as `null`.
    /// spec: R8/class-system#rules
    fn rules(&mut self, rules: Vec<RuleForm>, path: &str) -> Vec<RuleDef> {
        self.rules_at(rules, path, "rules")
    }

    /// The rules of the member `list`, `rules` or `ensures`, of the scope at
    /// `path`.
    fn rules_at(&mut self, rules: Vec<RuleForm>, path: &str, list: &str) -> Vec<RuleDef> {
        (rules.into_iter().enumerate())
            .map(|(i, r)| RuleDef {
                id: r.id,
                invariant: self.logic(&r.invariant, (path, list, i, "invariant")),
                when: (r.when.as_ref()).map(|w| self.logic(w, (path, list, i, "when"))),
                description: r.description,
                inherited_from: r.inherited_from,
            })
            .collect()
    }

    /// The expression of the document tree `t`, the member `member` of the
    /// rule `i` of the list `list` of the scope at `scope`, its refusals the document's problems;
    /// a refusal's JSON Pointer is written as text only for a problem.
    fn logic(
        &mut self,
        t: &crate::tree::Tree,
        (scope, list, i, member): (&str, &str, usize, &str),
    ) -> Logic {
        crate::rules::read(t, "").unwrap_or_else(|errors| {
            for e in errors {
                let path = format!("{scope}/{list}/{i}/{member}{}", e.path);
                self.problems.push((self.doc, DeclError::of_rule(e, path)));
            }
            Logic::Null
        })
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
    pub(super) fn field(&mut self, f: FieldForm, path: &str) -> FieldDef {
        let type_path = format!("{path}/type");
        let start = (self.seen, self.problems.len());
        let ty = self.field_type(f.ty, &type_path);
        let default = self.default(f.default, &ty, f.name.as_str(), path);
        let deep = self.guard(&ty, start, &type_path);
        FieldDef {
            name: f.name,
            default: if deep {
                None
            } else {
                field_default(default, &ty)
            },
            ty,
            description: f.description,
            sensitive: f.sensitive,
            unit: f.unit,
            resolve: f.resolve,
            inherited_from: f.inherited_from,
            extensions: (f.extensions).map(|m| Box::new(self.extensions(*m, path))),
        }
    }

    pub(super) fn column(&mut self, c: ColumnForm, path: &str) -> ColumnDef {
        let type_path = format!("{path}/type");
        let start = (self.seen, self.problems.len());
        let ty = self.field_type(c.ty, &type_path);
        let default = self.default(c.default, &ty, c.name.0.as_str(), path);
        let deep = self.guard(&ty, start, &type_path);
        ColumnDef {
            field: FieldDef {
                name: c.name.0,
                default: if deep {
                    None
                } else {
                    field_default(default, &ty)
                },
                ty,
                description: c.description,
                sensitive: c.sensitive,
                unit: c.unit,
                resolve: None,
                inherited_from: None,
                extensions: (c.extensions).map(|m| Box::new(self.extensions(*m, path))),
            },
            unique: c.unique,
            required: c.required,
        }
    }

    /// The literals of the extensions `m` of the declaration at `path`. A
    /// value without a literal is `extension_value_invalid` at its place
    /// within `{path}/extensions`, and the extension is left out.
    /// spec: R8/class-system#free-form-values
    fn extensions(&mut self, m: Extensions, path: &str) -> BTreeMap<String, Literal> {
        let mut out = BTreeMap::new();
        for (key, value) in m {
            match value.literal() {
                Ok(l) => {
                    out.insert(key, l);
                }
                Err(Refusal(within, why)) => {
                    let token = crate::problem::pointer_token(&key);
                    let at = format!("{path}/extensions/{token}{within}");
                    let e = extension_value_invalid_error(&at, &key, &why);
                    self.problems.push((self.doc, e));
                }
            }
        }
        out
    }

    /// The literal of the default `d` of `name`, of type `ty`, declared at
    /// `path`, read against the lookup; `None` without a lookup, and for a
    /// default that does not read, which is `default_invalid` at its place
    /// and at the place within it.
    fn default(
        &mut self,
        d: Option<Box<Tree>>,
        ty: &FieldType,
        name: &str,
        path: &str,
    ) -> Option<Box<Literal>> {
        let t = d?;
        self.seen += 1;
        match Literal::from_tree(&t, ty, self.lookup?) {
            Ok(l) => Some(Box::new(l)),
            Err(e) => {
                let at = format!("{path}/default{}", e.pointer());
                self.problems
                    .push((self.doc, default_invalid_error(&at, name, &e.to_string())));
                None
            }
        }
    }

    /// Whether `ty` nests too deep and holds a default, or its field does,
    /// read since `start`: `too_deep` at `type_path` takes the place of the
    /// problems of those defaults.
    fn guard(&mut self, ty: &FieldType, start: (usize, usize), type_path: &str) -> bool {
        let (seen, found) = start;
        if self.seen == seen || type_fits(ty, MAX_NESTING) {
            return false;
        }
        let mut i = 0;
        self.problems.retain(|(_, e)| {
            i += 1;
            i <= found || e.code != "default_invalid"
        });
        self.problems.push((self.doc, too_deep_error(type_path)));
        true
    }

    pub(super) fn field_type(&mut self, t: FieldTypeForm, path: &str) -> FieldType {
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
                rules: self.rules(rules.into_vec(), path).into_boxed_slice(),
            },
            FieldTypeForm::TableOf { of } => FieldType::TableOf { of },
            FieldTypeForm::SemiStructured => FieldType::SemiStructured,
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
    pub(super) fn param(&mut self, p: ParamDefForm, path: &str) -> ParamDef {
        let q = match p {
            ParamDefForm::Name(n) => return ParamDef::Name(n),
            ParamDefForm::Full(q) => q,
        };
        let ty = q.ty.map(|t| self.field_type(t, &format!("{path}/type")));
        let default = match &ty {
            Some(t) => self.default(q.default, t, &q.name, path),
            None if q.default.is_some() => {
                self.problems.push((
                    self.doc,
                    param_default_error(&format!("{path}/default"), &q.name),
                ));
                None
            }
            None => None,
        };
        ParamDef::Full(Param {
            name: q.name,
            dispatch: q.dispatch,
            ty,
            default,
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

    pub(super) fn method(&mut self, m: MethodForm, path: &str) -> MethodDef {
        MethodDef {
            name: m.name,
            description: m.description,
            params: self.params(m.params, path),
            positional: m.positional,
            return_type: self.return_type(m.return_type, path),
            stochastic: m.stochastic,
            has_default_impl: m.has_default_impl,
            rules: self.rules(m.rules, path),
            ensures: self.rules_at(m.ensures, path, "ensures"),
        }
    }

    pub(super) fn required_field(&mut self, r: RequiredFieldForm, path: &str) -> RequiredField {
        RequiredField {
            name: r.name,
            ty: self.field_type(r.ty, &format!("{path}/type")),
            description: r.description,
        }
    }

    pub(super) fn trait_def(&mut self, t: TraitForm, path: &str) -> TraitDef {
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

    pub(super) fn function(&mut self, f: FunctionForm, path: &str) -> FunctionDef {
        FunctionDef {
            name: f.name,
            description: f.description,
            version: f.version,
            params: self.params(f.params, path),
            positional: f.positional,
            return_type: self.return_type(f.return_type, path),
            rules: self.rules(f.rules, path),
            ensures: self.rules_at(f.ensures, path, "ensures"),
            typed: f.typed,
            stochastic: f.stochastic,
            on: f.on,
        }
    }

    pub(super) fn impl_def(&mut self, x: ImplForm, path: &str) -> ImplDef {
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
