//! The messages of the read of a document of values.
//!
//! spec: R8/cleanup#typed-messages

use super::super::one_line;
use super::{Fact, FactError, FactSource, Message, same_lengths};
use crate::diagnostic::call::{CallExpr, call, reference};
use crate::diagnostic::{Diagnostic, Suggestion};
use crate::problem::Syntax;

/// A document names types that no loaded package declares
/// (`document_types_unregistered`, kind `value`), with the host's facts of
/// each namespace. spec: R8/class-system#trait-typed-fields
#[derive(Debug, Clone, PartialEq)]
pub struct DocumentTypesUnregistered {
    /// The qualified names of the types, in the document's order.
    pub types: Vec<String>,
    /// The namespaces of `types`, each once.
    pub namespaces: Vec<String>,
    /// The loaded package that owns each of `namespaces`, `""` where none.
    pub owners: Vec<String>,
    /// The version of each of `owners`, `""` where it is `""`.
    pub owner_versions: Vec<String>,
    /// The namespace that each of `providers` declares.
    pub provider_namespaces: Vec<String>,
    /// The installed packages that declare a namespace.
    pub providers: Vec<String>,
}

const KEY: &str = "document_types_unregistered";

impl DocumentTypesUnregistered {
    /// The facts of the message that `src` gives.
    pub fn read(src: &dyn FactSource) -> Result<Self, FactError> {
        let m = DocumentTypesUnregistered {
            types: Fact::read(src, "types")?,
            namespaces: Fact::read(src, "namespaces")?,
            owners: Fact::read(src, "owners")?,
            owner_versions: Fact::read(src, "owner_versions")?,
            provider_namespaces: Fact::read(src, "provider_namespaces")?,
            providers: Fact::read(src, "providers")?,
        };
        same_lengths(
            KEY,
            &[
                ("namespaces", m.namespaces.len()),
                ("owners", m.owners.len()),
                ("owner_versions", m.owner_versions.len()),
            ],
        )?;
        same_lengths(
            KEY,
            &[
                ("provider_namespaces", m.provider_namespaces.len()),
                ("providers", m.providers.len()),
            ],
        )?;
        Ok(m)
    }

    /// The installed packages that declare the namespace `ns`.
    fn providers_of(&self, ns: &str) -> Vec<&str> {
        self.provider_namespaces
            .iter()
            .zip(&self.providers)
            .filter(|(n, _)| *n == ns)
            .map(|(_, p)| p.as_str())
            .collect()
    }

    /// The suggestions: for each namespace without a loaded owner that an
    /// installed package declares, the read with `load` naming the first of
    /// them.
    pub fn suggestions(&self) -> Vec<Suggestion> {
        self.namespaces
            .iter()
            .zip(&self.owners)
            .filter(|(_, o)| o.is_empty())
            .filter_map(|(ns, _)| {
                let p = *self.providers_of(ns).first()?;
                let read = call(
                    "R8::from_json",
                    &[
                        ("type", reference("type")),
                        ("json", reference("json")),
                        ("load", CallExpr::Text(p.to_string())),
                    ],
                );
                Some(Suggestion::call(
                    read,
                    format!("loads '{p}', which declares `{ns}`, before the read"),
                ))
            })
            .collect()
    }
}

impl Message for DocumentTypesUnregistered {
    fn key(&self) -> &'static str {
        KEY
    }

    fn text(&self, _s: &dyn Syntax) -> String {
        let lines: Vec<String> = self
            .namespaces
            .iter()
            .zip(&self.owners)
            .zip(&self.owner_versions)
            .map(|((ns, owner), version)| {
                let prefix = format!("{ns}::");
                let named: Vec<String> = self
                    .types
                    .iter()
                    .filter(|t| t.starts_with(&prefix))
                    .map(|t| format!("`{t}`"))
                    .collect();
                let what = named.join(", ");
                let providers = self.providers_of(ns);
                if !owner.is_empty() {
                    format!(
                        "- {what}: package '{owner}' {version} is loaded and declares no such type."
                    )
                } else if providers.is_empty() {
                    format!("- {what}: no installed package declares namespace `{ns}`.")
                } else {
                    let packages: Vec<String> =
                        providers.iter().map(|p| format!("'{p}'")).collect();
                    format!(
                        "- {what}: namespace `{ns}` is declared by the installed {} {}.",
                        if providers.len() == 1 {
                            "package"
                        } else {
                            "packages"
                        },
                        packages.join(", ")
                    )
                }
            })
            .map(one_line)
            .collect();
        format!(
            "The document names types that no loaded package declares.\n{}",
            lines.join("\n")
        )
    }
}

/// The keys of the messages of this module.
pub const KEYS: &[&str] = &[KEY];

/// The record of the message `key` of this module, from the facts that `src`
/// gives, in the syntax `s`, with its suggestions; `None` where no message
/// of this module has the key.
pub fn from_facts(
    key: &str,
    src: &dyn FactSource,
    s: &dyn Syntax,
) -> Option<Result<Diagnostic, FactError>> {
    (key == KEY).then(|| {
        DocumentTypesUnregistered::read(src).map(|m| {
            let mut d = Diagnostic::message(&m, s);
            d.suggestions = m.suggestions();
            d
        })
    })
}
