//! The JSON form of IR documents, an export: the reader of one document
//! ([`crate::ir::IrDocument::from_json`]) and of a set of documents
//! ([`crate::rules::DocumentSet::from_json`]).
//!
//! A read has two phases. The first reads each document into its forms
//! (`forms`), which hold each default as the document writes it, and lowers
//! them to the typed IR, setting each default aside with its place and its
//! type (`lower`). The second builds the literal of each default by its type
//! ([`Literal::from_tree`]), against the types of the documents read and
//! then the caller's lookup, so that a default of a struct declared in
//! another document of the set reads by that struct's members. A default
//! without a literal refuses the read with `default_invalid` at its place,
//! and the read returns no document. A field holds the default as the
//! document writes it.
//! spec: R8/class-system#ir-document

pub(crate) mod forms;
mod lower;

use forms::DocumentForm;
use lower::{Lower, Pending};

use super::check::default_invalid_error;
use super::document::{IR_VERSION, IrDocument, ReadError};
use super::{DeclError, FunctionDef, ImplDef, Literal, TraitDef, TypeDef};
use crate::name::QualifiedName;
use crate::rules::{DocumentSet, TypeLookup};

/// The forms of the document `text`, of the IR's version.
fn parse(text: &str) -> Result<DocumentForm, ReadError> {
    let form: DocumentForm = serde_json::from_str(text).map_err(ReadError::Json)?;
    if form.ir_version != IR_VERSION {
        return Err(ReadError::Version {
            found: form.ir_version,
        });
    }
    Ok(form)
}

/// The document `text`, its defaults read against its own types and then
/// `external`.
pub(super) fn read_document(
    text: &str,
    external: &dyn TypeLookup,
) -> Result<IrDocument, ReadError> {
    let form = parse(text)?;
    let mut pending = Vec::new();
    let mut problems = Vec::new();
    let doc = Lower {
        doc: 0,
        pending: &mut pending,
        problems: &mut problems,
    }
    .document(form);
    resolve(
        &pending,
        &Chain {
            first: &doc,
            then: external,
        },
        &mut problems,
    );
    if problems.is_empty() {
        Ok(doc)
    } else {
        Err(ReadError::Declaration(
            problems.into_iter().map(|(_, e)| e).collect(),
        ))
    }
}

/// The documents `texts` as one set, their defaults read against the types
/// of every document of the set and then `external`. A problem of a
/// document's form is [`ReadError::Document`] with the document's
/// position; a default without a literal is [`ReadError::Declaration`], its
/// path led by the document's position, as a JSON Pointer into the array of
/// the documents.
pub(crate) fn read_set<S: AsRef<str>>(
    texts: &[S],
    external: &dyn TypeLookup,
) -> Result<DocumentSet, ReadError> {
    let forms = (texts.iter().enumerate())
        .map(|(i, t)| {
            parse(t.as_ref()).map_err(|e| ReadError::Document {
                index: i,
                error: Box::new(e),
            })
        })
        .collect::<Result<Vec<_>, _>>()?;
    let mut pending = Vec::new();
    let mut problems = Vec::new();
    let docs: Vec<IrDocument> = (forms.into_iter().enumerate())
        .map(|(i, f)| {
            Lower {
                doc: i,
                pending: &mut pending,
                problems: &mut problems,
            }
            .document(f)
        })
        .collect();
    let set = DocumentSet::from(docs);
    resolve(
        &pending,
        &Chain {
            first: &set,
            then: external,
        },
        &mut problems,
    );
    if problems.is_empty() {
        Ok(set)
    } else {
        Err(ReadError::Declaration(
            problems
                .into_iter()
                .map(|(i, e)| DeclError {
                    path: format!("/{i}{}", e.path),
                    ..e
                })
                .collect(),
        ))
    }
}

/// The second phase: the literal of each default by its type, against
/// `lookup`; each refusal is `default_invalid` at the default's place and at
/// the place within it. The fields hold the document's trees.
fn resolve(pending: &[Pending], lookup: &dyn TypeLookup, problems: &mut Vec<(usize, DeclError)>) {
    for p in pending {
        if let Err(e) = Literal::from_tree(&p.tree, &p.ty, lookup) {
            let path = format!("{}{}", p.path, e.pointer());
            problems.push((p.doc, default_invalid_error(&path, &p.name, &e.to_string())));
        }
    }
}

/// The types of the documents read, then the caller's.
struct Chain<'a> {
    first: &'a dyn TypeLookup,
    then: &'a dyn TypeLookup,
}

impl Chain<'_> {
    /// The lookup that declares the trait `tr`: the documents read where
    /// they declare it or the caller's lookup does not.
    fn of_trait(&self, tr: &QualifiedName) -> &dyn TypeLookup {
        if self.first.trait_of(tr).is_none() && self.then.trait_of(tr).is_some() {
            self.then
        } else {
            self.first
        }
    }
}

impl TypeLookup for Chain<'_> {
    fn find(&self, name: &QualifiedName) -> Option<&TypeDef> {
        self.first.find(name).or_else(|| self.then.find(name))
    }

    fn implementor(
        &self,
        tr: &QualifiedName,
        value: &serde_json::Value,
    ) -> Result<(QualifiedName, String), String> {
        self.of_trait(tr).implementor(tr, value)
    }

    fn type_member(&self, tr: &QualifiedName) -> String {
        self.of_trait(tr).type_member(tr)
    }

    fn impls_of(&self, tr: &QualifiedName) -> Vec<&ImplDef> {
        let mut out = self.first.impls_of(tr);
        out.extend(self.then.impls_of(tr));
        out
    }

    fn trait_of(&self, tr: &QualifiedName) -> Option<&TraitDef> {
        self.first.trait_of(tr).or_else(|| self.then.trait_of(tr))
    }

    fn function_of(&self, f: &QualifiedName) -> Option<&FunctionDef> {
        self.first
            .function_of(f)
            .or_else(|| self.then.function_of(f))
    }

    fn descendants_of(&self, ty: &QualifiedName) -> Vec<QualifiedName> {
        let mut out = self.first.descendants_of(ty);
        out.extend(self.then.descendants_of(ty));
        out
    }

    fn is_stale(&self, ty: &QualifiedName) -> bool {
        self.first.is_stale(ty) || self.then.is_stale(ty)
    }
}

#[cfg(test)]
mod tests;
