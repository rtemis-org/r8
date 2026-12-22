//! The host-neutral checks of a package's compiled exports (`R8Exports`):
//! the method of its trait that an impl entry names, with its signature, the
//! impl declarations that the entries make, and the codec of
//! a Rust-stored type against its type's declaration.
//!
//! A host binding reads the table's pointers and owns the registry; it
//! passes the rows and the codec tables here.

use crate::abi::Codec;
use crate::diagnostic::Diagnostic;
use crate::diagnostic::messages::r_package::{DeclarationsDifferExports, FunctionDifference};
use crate::impl_signature::SignatureMismatch;
use crate::ir::dispatch::tuple_text;
use crate::ir::{
    FieldDef, FieldType, ImplDef, ImplKey, ImplMethod, MethodDef, ParamDef, TraitDef, TypeDef,
    TypeRef, TypedImplMethod, VariantKind,
};
use crate::name::{MethodName, Name, QualifiedName};
use crate::problem::Syntax;
use crate::rules::{DocumentSet, TypeLookup};

/// One impl entry of an exports table, its strings read.
#[derive(Debug, Clone, PartialEq)]
pub struct ImplRow {
    /// The qualified trait name.
    pub trait_name: String,
    /// The type the trait is implemented for, its first dispatched position,
    /// then the trait's other positions.
    pub positions: Vec<TypeRef>,
    /// The method's name, as the trait declares it or as its identifier in
    /// the hosts other than R ([`MethodName::host_identifier`]).
    pub method: String,
    /// The method's signature, as the compiled code states it.
    pub signature: MethodDef,
    /// The type that the method returns, when it is narrower than its trait
    /// declares.
    pub return_type: Option<FieldType>,
}

/// The positions of an impl as a message writes them: a single type bare,
/// several in parentheses.
fn target_text(positions: &[TypeRef]) -> String {
    match positions {
        [one] => format!("`{one}`"),
        many => format!("({})", tuple_text(many)),
    }
}

impl ImplRow {
    /// The impl's positions as a message writes them.
    fn target(&self) -> String {
        target_text(&self.positions)
    }

    /// The key of the row's impl, for the exports table of `package`.
    pub fn impl_key(&self, package: &str) -> Result<ImplKey, String> {
        let Some((target, type_args)) = self.positions.split_first() else {
            return Err(format!(
                "the impl function `{}` of `{}` of `{package}` names no type that it is for",
                self.method, self.trait_name
            ));
        };
        let r#trait = QualifiedName::parse(&self.trait_name).map_err(|e| {
            format!(
                "the trait name `{}` of an impl entry of `{package}`: {e}",
                self.trait_name
            )
        })?;
        Ok(ImplKey {
            r#trait,
            target: target.clone(),
            type_args: type_args.to_vec(),
        })
    }
}

/// Reads each row's method as the one its trait declares: the method of that
/// name, or the one whose identifier in the hosts other than R it is, such as
/// `labels<-` for `with_labels`. The trait is declared. [`check_signatures`]
/// compares the parameters and the result.
pub fn resolve_methods(
    rows: &mut [ImplRow],
    set: &DocumentSet,
    package: &str,
) -> Result<(), String> {
    for r in rows {
        let Some(declared) = QualifiedName::parse(&r.trait_name).ok().and_then(|q| {
            set.namespace(&q.namespace)?
                .traits
                .iter()
                .find(|t| t.name == q.name)
        }) else {
            return Err(format!(
                "`{package}` implements `{}`, which is not registered",
                r.trait_name
            ));
        };
        let method = declared
            .methods
            .iter()
            .find(|m| m.name.as_str() == r.method)
            .or_else(|| {
                declared
                    .methods
                    .iter()
                    .find(|m| m.name.host_identifier() == r.method)
            });
        match method {
            None => {
                return Err(format!(
                    "`{package}` implements the method `{}` of `{}`, which declares no such method",
                    r.method, r.trait_name
                ));
            }
            Some(m) => r.method = m.name.to_string(),
        }
    }
    Ok(())
}

/// How the registered declaration of a type or a trait compares with the
/// package's compiled one.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum DeclarationStatus {
    /// The two agree.
    Same,
    /// The two differ.
    Differs,
    /// No declaration of the name is registered.
    Missing,
}

impl DeclarationStatus {
    /// `self` -> its name: `"same"`, `"differs"`, or `"missing"`.
    pub fn name(self) -> &'static str {
        match self {
            DeclarationStatus::Same => "same",
            DeclarationStatus::Differs => "differs",
            DeclarationStatus::Missing => "missing",
        }
    }

    /// `equal`, whether the registered declaration equals the compiled one,
    /// or `None` for no registered declaration -> the status.
    fn of(equal: Option<bool>) -> DeclarationStatus {
        match equal {
            None => DeclarationStatus::Missing,
            Some(true) => DeclarationStatus::Same,
            Some(false) => DeclarationStatus::Differs,
        }
    }
}

/// A type or a trait of a package's compiled exports, compared with the
/// registered declaration of its name.
#[derive(Debug, Clone, PartialEq)]
pub struct ComparedDeclaration {
    /// The qualified name.
    pub name: String,
    /// How the two compare.
    pub status: DeclarationStatus,
    /// Whether the exports carry a codec of the type.
    pub codec: bool,
}

/// The parent that a declaration extends.
fn parent_of(t: &TypeDef) -> Option<&QualifiedName> {
    match t {
        TypeDef::Struct(s) => s.extends.as_ref(),
        TypeDef::Enum(_) | TypeDef::Table(_) => None,
    }
}

/// `types` and `traits`, the declarations of a package's exports in the
/// namespace `ns`, `codecs`, the qualified names of its codecs, and
/// `registered` -> each declaration compared with the registered one, the
/// types first. A type compares by its declaration hash and by its parent,
/// which the hash excludes, and a trait by its hash. The compiled hashes read
/// `registered` with `types` in place of its types of the same names, and the
/// registered hashes read `registered` alone.
pub fn compare_declarations(
    ns: &Name,
    types: &[TypeDef],
    traits: &[TraitDef],
    codecs: &[String],
    registered: &DocumentSet,
) -> Vec<ComparedDeclaration> {
    use crate::identity::{declaration_hash, trait_hash};
    let mut overlay = registered.clone();
    for t in types {
        overlay.put_type(ns, t.clone());
    }
    let named = |name: &Name| QualifiedName {
        namespace: ns.clone(),
        name: name.clone(),
    };
    let of_types = types.iter().map(|t| {
        let q = named(t.name());
        let equal = registered.find(&q).map(|r| {
            parent_of(r) == parent_of(t)
                && declaration_hash(&q, registered) == declaration_hash(&q, &overlay)
        });
        let name = q.to_string();
        ComparedDeclaration {
            codec: codecs.contains(&name),
            status: DeclarationStatus::of(equal),
            name,
        }
    });
    let of_traits = traits.iter().map(|t| {
        let q = named(&t.name);
        let equal = (registered.trait_of(&q)).map(|r| trait_hash(r) == trait_hash(t));
        ComparedDeclaration {
            name: q.to_string(),
            status: DeclarationStatus::of(equal),
            codec: false,
        }
    });
    of_types.chain(of_traits).collect()
}

/// `package`, `compared`, the declarations of its exports
/// ([`compare_declarations()`]), none for a package without exports, and
/// `rust_stored`, the qualified names of the types that the package declares
/// with their values stored in Rust -> the refusal
/// `declarations_differ_exports`, or `None` where the two agree: every
/// declaration of the exports is registered and equal, a type has a codec
/// where its values are stored in Rust, and no other type has one.
pub fn declarations_refused(
    package: &str,
    compared: &[ComparedDeclaration],
    rust_stored: &[String],
    s: &dyn Syntax,
) -> Option<Diagnostic> {
    let names = |keep: &dyn Fn(&ComparedDeclaration) -> bool| -> Vec<String> {
        (compared.iter().filter(|c| keep(c)))
            .map(|c| c.name.clone())
            .collect()
    };
    let m = DeclarationsDifferExports {
        pkg: package.to_string(),
        undeclared: names(&|c| c.status == DeclarationStatus::Missing),
        differing: names(&|c| c.status == DeclarationStatus::Differs),
        codec_not_rust: names(&|c| {
            c.codec && c.status != DeclarationStatus::Missing && !rust_stored.contains(&c.name)
        }),
        rust_without_codec: (rust_stored.iter())
            .filter(|n| !compared.iter().any(|c| c.codec && c.name == **n))
            .cloned()
            .collect(),
    };
    let agree = [
        &m.undeclared,
        &m.differing,
        &m.codec_not_rust,
        &m.rust_without_codec,
    ]
    .iter()
    .all(|v| v.is_empty());
    (!agree).then(|| Diagnostic::message(&m, s))
}

/// A method whose signature differs from its trait's declaration.
#[derive(Debug, Clone, PartialEq)]
pub struct SignatureProblem {
    /// The trait, and the impl's positions as a message writes them.
    pub r#trait: String,
    /// The impl's positions, as a message writes them.
    pub target: String,
    /// The method of the trait.
    pub method: String,
    /// The differences.
    pub differences: Vec<crate::impl_signature::SignatureMismatch>,
    /// The method as the compiled code has it, with the declared name of its
    /// first parameter.
    pub signature: MethodDef,
}

/// The rows whose signatures differ from the declarations of their traits in
/// `set`, after [`resolve_methods`], which sets the narrower result type of
/// each row that has one ([`crate::impl_signature`]).
pub fn check_signatures(rows: &mut [ImplRow], set: &DocumentSet) -> Vec<SignatureProblem> {
    let mut out = Vec::new();
    for r in rows {
        let have = &r.signature;
        let Some(target) = r.positions.first() else {
            continue;
        };
        let Some(want) = QualifiedName::parse(&r.trait_name)
            .ok()
            .and_then(|q| set.trait_of(&q))
            .and_then(|t| t.methods.iter().find(|m| m.name.as_str() == r.method))
        else {
            continue;
        };
        let found = crate::impl_signature::check_method(have, want, target, set);
        if found.is_empty() {
            r.return_type = crate::impl_signature::own_return_type(have, want, set);
            continue;
        }
        let mut signature = have.clone();
        signature.name = want.name.clone();
        if let (Some(p), Some(w)) = (signature.params.first_mut(), want.params.first())
            && p.name().is_empty()
        {
            *p = match p {
                ParamDef::Name(_) => ParamDef::Name(w.name().to_string()),
                ParamDef::Full(p) => ParamDef::Full(crate::ir::Param {
                    name: w.name().to_string(),
                    ..p.clone()
                }),
            };
        }
        out.push(SignatureProblem {
            r#trait: r.trait_name.clone(),
            target: r.target(),
            method: r.method.clone(),
            differences: found.into_iter().map(|m| m.difference).collect(),
            signature,
        });
    }
    out
}

/// `records`, each trait with the record of an impl's signatures, -> each
/// accessor or tag member whose signature differs from the trait's
/// declaration in `lookup`, once, with its trait, in the records' order
/// ([`crate::impl_signature::check_members()`]). A trait that `lookup` does
/// not hold is skipped. spec: R8/class-system#signatures-of-impls-in-rust
pub fn member_problems<'a>(
    records: impl IntoIterator<Item = (&'a str, &'a crate::ir::TraitDef)>,
    lookup: &dyn TypeLookup,
) -> Vec<(String, crate::impl_signature::Mismatch)> {
    let mut out: Vec<(String, crate::impl_signature::Mismatch)> = Vec::new();
    for (name, held) in records {
        let Some(want) = QualifiedName::parse(name)
            .ok()
            .and_then(|q| lookup.trait_of(&q))
        else {
            continue;
        };
        for m in crate::impl_signature::check_members(held, want) {
            if !out.iter().any(|(n, o)| n == name && *o == m) {
                out.push((name.to_string(), m));
            }
        }
    }
    out
}

/// `q`, `have`, `lookup` -> the differences of `have`, the compiled body of
/// the function `q`, from its declaration in `lookup`; none where `lookup`
/// declares no function `q` ([`crate::impl_signature::check_function()`]).
pub fn body_differences(
    q: &str,
    have: &crate::ir::FunctionDef,
    lookup: &dyn TypeLookup,
) -> Vec<SignatureMismatch> {
    QualifiedName::parse(q)
        .ok()
        .and_then(|q| lookup.function_of(&q))
        .map(|want| crate::impl_signature::check_function(have, want, lookup))
        .unwrap_or_default()
}

/// `in_rust`, the package's functions declared with the body `rust()`;
/// `in_r`, its functions with a body in R; and `exported`, each function of
/// its exports table by qualified name with the differences of its body's
/// signature from its declaration -> each function that differs: those of
/// `in_rust` that the exports lack, in that order, then those of `exported`
/// in its order, a body of a function with a body in R, a body that no
/// function of the package declares, and a body whose signature differs.
/// spec: R8/class-system#typed-functions
pub fn function_differences(
    in_rust: &[String],
    in_r: &[String],
    exported: Vec<(String, Vec<SignatureMismatch>)>,
) -> Vec<(String, FunctionDifference)> {
    let mut out: Vec<(String, FunctionDifference)> = Vec::new();
    for q in in_rust {
        let listed = |n: &String| n == q;
        if !exported.iter().any(|(n, _)| listed(n)) && !out.iter().any(|(n, _)| listed(n)) {
            out.push((q.clone(), FunctionDifference::ExportMissing));
        }
    }
    for (q, found) in exported {
        let difference = if in_r.contains(&q) {
            FunctionDifference::BodyInR
        } else if !in_rust.contains(&q) {
            FunctionDifference::Undeclared
        } else if !found.is_empty() {
            FunctionDifference::Differs(found)
        } else {
            continue;
        };
        out.push((q, difference));
    }
    out
}

/// The impl declarations of an exports table's rows: one per trait and
/// positions, in the order of their first row, with the methods in row order.
/// A row that repeats a trait, positions, and method is an error.
pub fn impls_from_rows(rows: &[ImplRow], package: &str) -> Result<Vec<ImplDef>, String> {
    let mut out: Vec<ImplDef> = Vec::new();
    for r in rows {
        let key = r.impl_key(package)?;
        let method = MethodName::new(r.method.clone()).map_err(|e| {
            format!(
                "the impl function `{}` of `{}` for {} of `{package}`: {e}",
                r.method,
                r.trait_name,
                r.target()
            )
        })?;
        let at = match out.iter().position(|i| key.names(i)) {
            Some(i) => i,
            None => {
                out.push(ImplDef {
                    r#trait: key.r#trait,
                    type_args: key.type_args,
                    target: key.target,
                    tag_value: None,
                    methods: Vec::new(),
                });
                out.len() - 1
            }
        };
        let methods = &mut out[at].methods;
        if methods.iter().any(|m| m.name() == &method) {
            return Err(format!(
                "the exports table of `{package}` has two impl functions `{}` of `{}` for {}",
                r.method,
                r.trait_name,
                r.target()
            ));
        }
        methods.push(match &r.return_type {
            Some(t) => ImplMethod::Typed(TypedImplMethod {
                name: method,
                return_type: t.clone(),
            }),
            None => ImplMethod::Name(method),
        });
    }
    Ok(out)
}

/// Checks that each impl defines every method of its trait that has no default
/// implementation.
pub fn check_complete(impls: &[ImplDef], set: &DocumentSet, package: &str) -> Result<(), String> {
    for i in impls {
        let Some(tr) = set
            .namespace(&i.r#trait.namespace)
            .and_then(|d| d.traits.iter().find(|t| t.name == i.r#trait.name))
        else {
            continue;
        };
        let missing = tr
            .methods
            .iter()
            .find(|m| !m.has_default_impl && !i.methods.iter().any(|d| d.name() == &m.name));
        if let Some(m) = missing {
            let positions: Vec<TypeRef> = std::iter::once(&i.target)
                .chain(&i.type_args)
                .cloned()
                .collect();
            return Err(format!(
                "the impl of `{}` for {} of `{package}` leaves out `{}`, which has no default",
                i.r#trait,
                target_text(&positions),
                m.name
            ));
        }
    }
    Ok(())
}

/// Whether a codec table sets the members of an enum's codec.
fn has_enum_members(v: &Codec) -> bool {
    v.variant.is_some() || v.from_variant.is_some()
}

/// Checks the codec of the Rust-stored type `name` against the type's
/// declaration in `lookup`: the codec names its module and sets `from_reader`, a
/// struct's codec sets `from_fields` and neither `variant` nor `from_variant`, an
/// enum's sets both and not `from_fields`, and no field of the type, in any variant, is host-only, since the
/// codec's state holds every field.
pub fn check_codec(
    name: &QualifiedName,
    v: &Codec,
    lookup: &dyn TypeLookup,
    package: &str,
) -> Result<(), String> {
    let Some(def) = lookup.find(name) else {
        return Err(format!(
            "the codec of `{name}` of `{package}` has no declaration of its type"
        ));
    };
    if v.module.is_null() {
        return Err(format!(
            "the codec of `{name}` of `{package}` sets no `module`, the address that identifies the code whose states it holds"
        ));
    }
    let shape_ok = match def {
        TypeDef::Struct(_) => v.from_fields.is_some() && !has_enum_members(v),
        TypeDef::Enum(_) => {
            v.variant.is_some() && v.from_variant.is_some() && v.from_fields.is_none()
        }
        TypeDef::Table(_) => {
            return Err(format!(
                "`{name}` of `{package}` is a table, whose values R stores"
            ));
        }
    };
    if v.from_reader.is_none() {
        return Err(format!(
            "the codec of `{name}` of `{package}` sets no `from_reader`, which reads a document"
        ));
    }
    if !shape_ok {
        return Err(format!(
            "the codec of `{name}` of `{package}` does not match its type: a struct's codec sets `from_fields` and neither `variant` nor `from_variant`, and an enum's sets `variant` and `from_variant` and not `from_fields`"
        ));
    }
    let host_only = |fs: &[FieldDef]| {
        fs.iter()
            .find(|f| match &f.ty {
                FieldType::HostClass { .. } => true,
                FieldType::Option { inner, .. } => matches!(**inner, FieldType::HostClass { .. }),
                _ => false,
            })
            .map(|f| f.name.to_string())
    };
    let found = match def {
        TypeDef::Struct(st) => host_only(&st.fields),
        TypeDef::Enum(e) => e.variants.iter().find_map(|var| match &var.kind {
            VariantKind::Struct { fields, .. } => host_only(fields),
            VariantKind::Newtype { of } => match lookup.find(of) {
                Some(TypeDef::Struct(st)) => host_only(&st.fields),
                _ => None,
            },
            VariantKind::Unit => None,
        }),
        TypeDef::Table(_) => None,
    };
    match found {
        Some(field) => Err(format!(
            "the Rust-stored type `{name}` of `{package}` declares the host-only field `{field}`; its codec's state holds every field"
        )),
        None => Ok(()),
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    fn named(name: &str) -> TypeRef {
        TypeRef::Named {
            name: QualifiedName::parse(name).unwrap(),
        }
    }

    fn row(t: &str, ty: &str, m: &str) -> ImplRow {
        ImplRow {
            trait_name: t.into(),
            positions: vec![named(ty)],
            method: m.into(),
            signature: crate::ir::json::test_support::from_value(
                serde_json::json!({"name": "m", "params": ["x"]}),
                &crate::rules::NoLookup,
            )
            .unwrap(),
            return_type: None,
        }
    }

    #[test]
    fn rows_group_by_trait_and_positions_in_order() {
        let pair = |m: &str, y: TypeRef| {
            let mut r = row("p::Overlaps", "p::Point", m);
            r.positions.push(y);
            r
        };
        let rows = [
            row("p::Norm", "p::Point", "magnitude"),
            row("R8::Display", "p::Point", "format"),
            row("p::Norm", "p::Point", "ratio"),
            pair("overlaps", named("p::Line")),
            pair("overlaps", TypeRef::Any),
            pair("distance", named("p::Line")),
        ];
        let impls = impls_from_rows(&rows, "p").unwrap();
        assert_eq!(impls.len(), 4);
        assert_eq!(impls[0].r#trait.to_string(), "p::Norm");
        let methods = |i: usize| -> Vec<&str> {
            impls[i].methods.iter().map(|m| m.name().as_str()).collect()
        };
        assert_eq!(methods(0), ["magnitude", "ratio"]);
        assert_eq!(impls[1].r#trait.to_string(), "R8::Display");
        assert_eq!(methods(2), ["overlaps", "distance"]);
        assert_eq!(impls[2].target, named("p::Point"));
        assert_eq!(impls[2].type_args, [named("p::Line")]);
        assert_eq!(impls[3].type_args, [TypeRef::Any]);
    }

    #[test]
    fn a_repeated_row_is_an_error() {
        let rows = [
            row("p::Norm", "p::Point", "magnitude"),
            row("p::Norm", "p::Point", "magnitude"),
        ];
        let e = impls_from_rows(&rows, "p").unwrap_err();
        assert!(e.contains("two impl functions `magnitude`"), "{e}");
        assert!(e.contains("for `p::Point`"), "{e}");
    }

    #[test]
    fn a_row_without_positions_is_an_error() {
        let mut r = row("p::Norm", "p::Point", "magnitude");
        r.positions.clear();
        let e = impls_from_rows(&[r], "p").unwrap_err();
        assert!(e.contains("names no type"), "{e}");
    }

    #[test]
    fn an_impl_without_a_method_is_an_error() {
        let set = declared();
        let with = |rows: &[ImplRow]| {
            let impls = impls_from_rows(rows, "q").unwrap();
            check_complete(&impls, &set, "q")
        };
        let rows = [
            row("p::Label", "p::Point", "labels<-"),
            row("p::Label", "p::Point", "as.text"),
        ];
        assert_eq!(with(&rows), Ok(()));
        let e = with(&rows[..1]).unwrap_err();
        assert!(
            e.contains("for `p::Point`") && e.contains("leaves out `as.text`"),
            "{e}"
        );
    }

    fn declared() -> DocumentSet {
        let doc: crate::ir::IrDocument = crate::ir::json::test_support::from_value(
            serde_json::json!({
                "$ir": 1,
                "namespace": "p",
                "types": [],
                "traits": [{
                    "name": "Label",
                    "description": "",
                    "methods": [
                        {"name": "labels<-", "description": "", "params": ["x", "value"]},
                        {"name": "as.text", "description": "", "params": ["x"]},
                    ],
                }],
                "impls": [],
            }),
            &crate::rules::NoLookup,
        )
        .unwrap();
        DocumentSet::from(vec![doc])
    }

    /// A type compares by its hash and its parent, and a trait by its hash;
    /// a name without a registered declaration is missing.
    #[test]
    fn each_compiled_declaration_is_compared_with_the_registered_one() {
        let doc = |lo: &str, params: [&str; 1]| -> crate::ir::IrDocument {
            let st = |name: &str, kind: &str| {
                serde_json::json!({
                    "kind": "struct", "name": name, "version": 1, "description": "",
                    "fields": [{"name": "lo", "type": {"kind": kind}}],
                })
            };
            crate::ir::json::test_support::from_value(
                serde_json::json!({
                    "$ir": 1, "namespace": "p",
                    "types": [st("Same", "double"), st("Other", lo)],
                    "traits": [{
                        "name": "Label", "description": "",
                        "methods": [{"name": "label", "description": "", "params": params}],
                    }],
                    "impls": [],
                }),
                &crate::rules::NoLookup,
            )
            .unwrap()
        };
        let set = DocumentSet::from(vec![doc("double", ["x"])]);
        let compiled = doc("integer", ["y"]);
        let ns = Name::new("p").unwrap();
        let codecs = ["p::Same".to_string()];
        let compare = |set: &DocumentSet| -> Vec<(String, &'static str, bool)> {
            compare_declarations(&ns, &compiled.types, &compiled.traits, &codecs, set)
                .into_iter()
                .map(|c| (c.name, c.status.name(), c.codec))
                .collect()
        };
        let row = |name: &str, status, codec| (format!("p::{name}"), status, codec);
        assert_eq!(
            compare(&set),
            [
                row("Same", "same", true),
                row("Other", "differs", false),
                row("Label", "differs", false),
            ]
        );
        assert!((compare(&declared()).iter().take(2)).all(|c| c.1 == "missing"));
    }

    /// Each difference is one line, in the order missing, differing, a codec
    /// of a type stored in the host, and a type stored in Rust without one;
    /// declarations that agree give no refusal.
    #[test]
    fn the_declarations_that_differ_are_refused() {
        use DeclarationStatus::{Differs, Missing, Same};
        let c = |name: &str, status, codec| ComparedDeclaration {
            name: name.into(),
            status,
            codec,
        };
        let compared = [
            c("p::A", Missing, true),
            c("p::B", Differs, false),
            c("p::C", Same, true),
            c("p::D", Same, false),
        ];
        let s = &crate::problem::RSyntax;
        let stored = ["p::D".to_string()];
        let d = declarations_refused("p", &compared, &stored, s).unwrap();
        assert_eq!(d.code, "declarations_differ_exports");
        assert_eq!(
            d.detail.as_deref(),
            Some(
                "- `p::A` is declared in the compiled exports and has no R declaration.\n- The R declaration of `p::B` differs from its declaration in the compiled exports.\n- `p::C` has a codec in the compiled exports; its R declaration takes storage = \"rust\".\n- `p::D` is declared with storage = \"rust\"; the compiled exports carry no codec for it.\nR8::r8document_rust() regenerates R/r8-types.R from the declarations in Rust."
            )
        );
        let agree = [c("p::D", Same, true), c("p::E", Same, false)];
        assert!(declarations_refused("p", &agree, &stored, s).is_none());
        assert!(declarations_refused("p", &[], &[], s).is_none());
        let d = declarations_refused("p", &[], &stored, s).unwrap();
        assert!(d.detail.unwrap().contains("carry no codec"));
    }

    #[test]
    fn a_signature_is_checked_and_narrows_the_result() {
        let doc: crate::ir::IrDocument = crate::ir::json::test_support::from_value(serde_json::json!({
            "$ir": 1,
            "namespace": "p",
            "types": [
                {"kind": "struct", "name": "Point", "version": 1, "fields": []},
                {"kind": "struct", "name": "Dot", "version": 1, "fields": [], "extends": "p::Point"},
            ],
            "traits": [{
                "name": "Near",
                "methods": [{
                    "name": "near",
                    "params": ["object", {"name": "by", "type": {"kind": "double", "min": 0}}],
                    "return_type": {"kind": "subtype", "of": "p::Point"},
                }],
            }],
        }), &crate::rules::NoLookup)
        .unwrap();
        let set = DocumentSet::from(vec![doc]);
        let with = |by: &str| ImplRow {
            signature: crate::ir::json::test_support::from_value(
                serde_json::json!({
                    "name": "near",
                    "params": ["", {"name": "by", "type": {"kind": by}}],
                    "return_type": {"kind": "named", "name": "p::Dot"},
                }),
                &crate::rules::NoLookup,
            )
            .unwrap(),
            ..row("p::Near", "p::Point", "near")
        };
        let mut rows = [with("double")];
        assert!(check_signatures(&mut rows, &set).is_empty());
        let impls = impls_from_rows(&rows, "p").unwrap();
        assert_eq!(
            impls[0].methods[0].return_type(),
            Some(&FieldType::Named {
                name: QualifiedName::parse("p::Dot").unwrap()
            })
        );
        let found = check_signatures(&mut [with("integer")], &set);
        assert_eq!(found.len(), 1);
        assert_eq!(found[0].target, "`p::Point`");
        assert_eq!(found[0].differences.len(), 1);
        assert_eq!(found[0].signature.params[0].name(), "object");
        // An accessor of a trait's record is compared once, and a trait
        // outside the set is skipped.
        let record: crate::ir::TraitDef = crate::ir::json::test_support::from_value(
            serde_json::json!({
                "name": "Near",
                "methods": [],
                "required_fields": [{"name": "label", "type": {"kind": "double"}}],
            }),
            &crate::rules::NoLookup,
        )
        .unwrap();
        let records = [
            ("p::Near", &record),
            ("p::Near", &record),
            ("p::Far", &record),
        ];
        let members = member_problems(records, &set);
        assert_eq!(members.len(), 1);
        assert_eq!(members[0].0, "p::Near");
        assert_eq!(members[0].1.member, "label");
        assert_eq!(
            members[0].1.difference.text(&crate::problem::RSyntax),
            "the declaration requires no field of this name"
        );
    }

    #[test]
    fn a_method_is_found_by_its_name_or_its_identifier() {
        let with = |m: &str| row("p::Label", "p::Point", m);
        let mut rows = [with("with_labels"), with("labels<-"), with("as_text")];
        resolve_methods(&mut rows, &declared(), "q").unwrap();
        let found: Vec<&str> = rows.iter().map(|r| r.method.as_str()).collect();
        assert_eq!(found, ["labels<-", "labels<-", "as.text"]);
        let e = resolve_methods(&mut [with("labels")], &declared(), "q").unwrap_err();
        assert!(e.contains("declares no such method"), "{e}");
        let mut other = [row("p::Other", "p::Point", "m")];
        let e = resolve_methods(&mut other, &declared(), "q").unwrap_err();
        assert!(e.contains("`p::Other`, which is not registered"), "{e}");
    }

    #[test]
    fn each_function_that_differs_has_its_kind() {
        let q = |n: &str| format!("p::{n}");
        let in_rust = [q("a"), q("b"), q("c"), q("missing")];
        let in_r = [q("r")];
        let returns = SignatureMismatch::Returns {
            stated: FieldType::Double(Default::default()),
            declared: FieldType::Integer(Default::default()),
        };
        let exported = vec![
            (q("a"), vec![]),
            (q("b"), vec![returns.clone()]),
            (q("r"), vec![]),
            (q("other"), vec![returns.clone()]),
        ];
        let found = function_differences(&in_rust, &in_r, exported);
        assert_eq!(
            found.clone(),
            [
                (q("c"), FunctionDifference::ExportMissing),
                (q("missing"), FunctionDifference::ExportMissing),
                (q("b"), FunctionDifference::Differs(vec![returns])),
                (q("r"), FunctionDifference::BodyInR),
                (q("other"), FunctionDifference::Undeclared),
            ]
        );
        assert!(function_differences(&in_rust[..1], &[], vec![(q("a"), vec![])]).is_empty());
        let body: crate::ir::FunctionDef = crate::ir::json::test_support::from_value(
            serde_json::json!({"name": "f", "params": ["x"]}),
            &crate::rules::NoLookup,
        )
        .unwrap();
        assert!(body_differences("p::f", &body, &crate::rules::NoLookup).is_empty());
        let shown: Vec<bool> = found.iter().map(|(_, d)| d.shows_signature()).collect();
        assert_eq!(shown, [true, true, true, false, false]);
    }

    #[test]
    fn an_invalid_name_is_an_error() {
        let e = impls_from_rows(&[row("Norm", "p::Point", "m")], "p").unwrap_err();
        assert!(e.contains("trait name `Norm`"), "{e}");
    }
}
