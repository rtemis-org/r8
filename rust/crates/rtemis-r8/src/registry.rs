//! The declarations of a session: types, traits, and impls by namespace,
//! the namespaces' owners, and the saved states that a failed package load
//! returns to.
//!
//! One lock holds the whole state, so each operation is atomic across the
//! documents, the owners, and the saved states. Readers take a snapshot, an
//! `Arc` of the documents; no guard leaves the registry, so no host holds
//! the lock across a call back into the host. A change replaces the
//! documents by copy on write (`Arc::make_mut`), which copies nothing while
//! no snapshot is alive.
//!
//! A registry starts with R8's own namespace, `R8`, which belongs to the
//! package `R8`.

use std::collections::{HashMap, HashSet};
use std::sync::{Arc, Mutex, MutexGuard, PoisonError};

use crate::compiled::Snapshot;
use crate::identity::reached::{self, Provider, Reached, ReachedKind};
use crate::identity::{Digest, workflow_digest};
use crate::ir::build::generic_trait;
use crate::ir::build::held_by_generic;
use crate::ir::{
    DeclError, FunctionDef, Holder, ImplDef, IrDocument, TraitDef, TypeDef, WorkflowDef,
    check_default_cycles, check_defaults, check_document_records, check_extends, check_function,
    check_tags, check_trait, check_type, check_workflow, field_table_problems, names_in,
    trait_defaults,
};
use crate::name::{Name, QualifiedName};
use crate::record::{self, Declaration, DeclarationRef, Entry};
use crate::rules::{DocumentSet, TypeLookup};

mod base;

pub use base::{changes_result, is_host_body, read_by_body, reads_a_value};
pub(crate) use base::{names_an_output, result_rule, takes_a_file};

/// Who owns a namespace.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum Owner {
    /// The package that first declared into the namespace.
    Package(String),
    /// Code outside a package declared into the namespace; a package may
    /// claim it.
    Unowned,
}

impl Owner {
    fn of(package: &str) -> Owner {
        if package.is_empty() {
            Owner::Unowned
        } else {
            Owner::Package(package.to_string())
        }
    }
}

/// What a change did.
#[derive(Debug, Default)]
pub struct Outcome {
    /// The documents differ after the change.
    pub changed: bool,
    /// The declaration's problems, with paths relative to the declaration;
    /// a declaration with problems leaves the documents unchanged.
    pub problems: Vec<DeclError>,
    /// The structs that the declaration leaves stale: the declared struct,
    /// when its parent is stale, and its descendants that disagree with
    /// their parents.
    pub stale: Vec<QualifiedName>,
    /// The type, trait, or function refused for its problems, `None` for a
    /// declaration without problems.
    pub refused: Option<Refused>,
}

/// A declaration refused for its problems: its qualified name and the rules
/// that move out of it, from which [`Outcome::refusal`] shows the expression
/// at a problem's path. A declaration without problems keeps its rules.
#[derive(Debug)]
pub struct Refused {
    /// The declaration's qualified name.
    pub name: QualifiedName,
    /// Its rules, and those of its variants; the methods' names for a trait.
    pub rules: crate::ir::RulesOf,
}

impl Outcome {
    /// The outcome of the declaration `name`, refused for `problems`, with the
    /// parts of it that its refusal shows.
    fn refused(
        name: QualifiedName,
        problems: Vec<DeclError>,
        rules: crate::ir::RulesOf,
    ) -> Outcome {
        Outcome {
            problems,
            refused: Some(Refused { name, rules }),
            ..Outcome::default()
        }
    }

    /// The refusal `declaration_failed` of a declaration refused for its
    /// problems, each worded in `syntax` ([`crate::ir::declaration_refusal`]);
    /// `None` for a declaration without problems.
    pub fn refusal(
        &self,
        syntax: &dyn crate::problem::Syntax,
    ) -> Option<crate::diagnostic::Diagnostic> {
        let r = self.refused.as_ref()?;
        crate::ir::declaration_refusal(&r.name.to_string(), &self.problems, Some(&r.rules), syntax)
    }
}

/// What the second check of a workflow found, by
/// [`Registry::recheck_workflow`].
#[derive(Debug)]
pub enum Recheck {
    /// What the workflow reaches is as its check found it.
    Same,
    /// What it reaches changed and its steps fit it. The registry holds the
    /// workflow with what it reaches, and so with another hash. It gives the
    /// declarations that changed, as the workflow held them, in the order of the
    /// hash, and none where the workflow held no digests or where a provider
    /// alone changed.
    Changed(Vec<Reached>),
    /// What it reaches changed and its steps do not fit it. The registry holds
    /// the workflow as it was, to print, and its use is refused.
    Refused(WorkflowRefused),
    /// The registry holds another workflow of the name than the copy in use,
    /// whose use is refused.
    Another,
}

/// A workflow whose steps do not fit what changed.
#[derive(Debug)]
pub struct WorkflowRefused {
    /// The workflow's qualified name.
    pub name: QualifiedName,
    /// The declarations that changed, in the order of the hash.
    pub changed: Vec<QualifiedName>,
    /// The problems of its check, with paths relative to the workflow.
    pub problems: Vec<DeclError>,
}

impl WorkflowRefused {
    /// The refusal `workflow_changed`, or `declaration_failed` where no
    /// declaration changed; `None` without problems.
    pub fn refusal(
        &self,
        syntax: &dyn crate::problem::Syntax,
    ) -> Option<crate::diagnostic::Diagnostic> {
        let (name, problems) = (self.name.to_string(), &self.problems);
        if self.changed.is_empty() || problems.is_empty() {
            return crate::ir::declaration_refusal(&name, problems, None, syntax);
        }
        let changed = &self.changed;
        Some(crate::ir::workflow_changed_refusal(
            &name, changed, problems, syntax,
        ))
    }
}

/// A problem of the registry itself.
#[derive(Debug, Clone, PartialEq, Eq)]
#[non_exhaustive]
pub enum RegistryError {
    /// A declaration's check panicked; the registry is unchanged.
    CheckPanicked,
    /// `restore()` or `release()` was given a token other than the most
    /// recent `save()`'s.
    Unbalanced,
    /// The namespace of a declaration belongs to another package; the
    /// registry is unchanged.
    NamespaceOwned {
        /// The namespace.
        namespace: String,
        /// The package that owns it.
        owner: String,
        /// The package that declares into it; `None` for code outside a
        /// package.
        package: Option<String>,
    },
    /// A type, a trait, or a function of R8's own namespace that differs from
    /// the core's declaration of the name, or whose name the core lacks; the
    /// registry is unchanged.
    OwnDeclaration {
        /// The declaration's qualified name.
        name: String,
    },
}

impl std::fmt::Display for RegistryError {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        match self {
            RegistryError::CheckPanicked => {
                f.write_str("the declaration's check failed; the registry is unchanged")
            }
            RegistryError::Unbalanced => f.write_str(
                "the registry's saved states are restored or released in the reverse order of their saves",
            ),
            RegistryError::NamespaceOwned {
                namespace, owner, ..
            } => write!(
                f,
                "the namespace `{namespace}` belongs to the package '{owner}'"
            ),
            RegistryError::OwnDeclaration { name } => write!(
                f,
                "the core declares the types, the traits, and the functions of its namespace, and holds no such declaration of `{name}`"
            ),
        }
    }
}

impl RegistryError {
    /// The record of the error in the syntax `s`: R8's failure `internal`
    /// ([`Check::RegistryOrder`], [`Check::DeclarationCheck`], or
    /// [`Check::OwnDeclaration`]), or the
    /// refusal `namespace_owned`.
    ///
    /// [`Check::RegistryOrder`]: crate::diagnostic::tables::Check::RegistryOrder
    /// [`Check::DeclarationCheck`]: crate::diagnostic::tables::Check::DeclarationCheck
    /// [`Check::OwnDeclaration`]: crate::diagnostic::tables::Check::OwnDeclaration
    pub fn record(&self, s: &dyn crate::problem::Syntax) -> crate::diagnostic::Diagnostic {
        use crate::diagnostic::tables::{Check, Internal};
        let check = match self {
            RegistryError::CheckPanicked => Check::DeclarationCheck,
            RegistryError::Unbalanced => Check::RegistryOrder,
            RegistryError::OwnDeclaration { name } => Check::OwnDeclaration { name: name.clone() },
            RegistryError::NamespaceOwned {
                namespace,
                owner,
                package,
            } => {
                let m = crate::diagnostic::messages::r_package::NamespaceOwned {
                    namespace: namespace.clone(),
                    owner: owner.clone(),
                    package: package.clone(),
                };
                return crate::diagnostic::Diagnostic::message(&m, s);
            }
        };
        Internal::record_of(&check, s)
    }

    /// The text of [`RegistryError::record`], for a host whose path carries
    /// only text.
    pub fn text(&self, s: &dyn crate::problem::Syntax) -> String {
        self.record(s).render(s)
    }
}

/// A saved state, which `restore()` brings back and `release()` discards;
/// a host passes its number across its own interface.
#[derive(Debug, PartialEq, Eq)]
#[must_use = "a saved state is restored or released"]
pub struct SaveToken(pub u64);

struct Saved {
    token: u64,
    documents: Arc<DocumentSet>,
    owners: HashMap<String, Owner>,
    aside: Aside,
}

/// The traits, the functions, and the workflows that `set_aside()` took of each
/// package, with their namespaces.
type Aside = HashMap<String, Vec<(Name, Declaration)>>;

#[derive(Default)]
struct State {
    /// The declarations and their compiled types.
    snapshot: Arc<Snapshot>,
    owners: HashMap<String, Owner>,
    /// The host that loads what is declared here, `None` for `rust`.
    host: Option<Name>,
    aside: Aside,
    saved: Vec<Saved>,
    generation: u64,
    next_token: u64,
}

impl State {
    /// The declarations.
    fn docs(&self) -> &DocumentSet {
        self.snapshot.document_set()
    }

    /// The declarations, to change: a snapshot that a reader holds keeps its
    /// own, and the compiled types start empty.
    fn docs_mut(&mut self) -> &mut DocumentSet {
        Arc::make_mut(&mut self.snapshot).documents_mut()
    }

    /// Whether the registry holds the declaration of the record `e`.
    fn holds(&self, e: &Entry) -> bool {
        self.docs()
            .namespace(&e.namespace)
            .is_some_and(|doc| match &e.declaration {
                Declaration::Type(t) => doc.types.contains(t),
                Declaration::Trait(t) => doc.traits.contains(t),
                Declaration::Impl(i) => doc.impls.contains(i),
                Declaration::Function(f) => doc.functions.contains(f),
                Declaration::Workflow(w) => doc.workflows.contains(w),
            })
    }

    /// Whether the registry holds a declaration of the entry's name, equal to
    /// the entry's or another.
    fn holds_name(&self, e: &Entry) -> bool {
        let docs = self.docs();
        let of = |name: &Name| QualifiedName::new(e.namespace.clone(), name.clone());
        match &e.declaration {
            Declaration::Type(t) => TypeLookup::find(docs, &of(t.name())).is_some(),
            Declaration::Trait(t) => TypeLookup::trait_of(docs, &of(&t.name)).is_some(),
            Declaration::Function(f) => TypeLookup::function_of(docs, &of(&f.name)).is_some(),
            Declaration::Impl(_) => self.holds(e),
            Declaration::Workflow(w) => (docs.namespace(&e.namespace))
                .is_some_and(|doc| doc.workflows.iter().any(|h| h.name == w.name)),
        }
    }

    fn bump_generation(&mut self) {
        self.generation += 1;
    }

    /// The package that owns `namespace` and refuses it to `package` (`""`
    /// for code outside a package), if any.
    fn owner_against(&self, namespace: &str, package: &str) -> Option<&str> {
        match self.owners.get(namespace) {
            Some(Owner::Package(owner)) if owner != package => Some(owner),
            _ => None,
        }
    }

    /// The refusal of `namespace` to `package`, where another package owns it.
    fn check_owner(&self, namespace: &str, package: &str) -> Result<(), RegistryError> {
        match self.owner_against(namespace, package) {
            None => Ok(()),
            Some(owner) => Err(RegistryError::NamespaceOwned {
                namespace: namespace.to_string(),
                owner: owner.to_string(),
                package: (!package.is_empty()).then(|| package.to_string()),
            }),
        }
    }

    /// The refusal of a type, a trait, or a function `name` that a caller puts
    /// into R8's own namespace, whose declaration the registry lacks: the core
    /// alone declares these, for every host. The namespace has no owner while
    /// [`base::base`] builds it, and its impls stay open to R8's package in each
    /// host, whose language holds their bodies.
    fn check_own(&self, ns: &Name, name: &Name) -> Result<(), RegistryError> {
        if ns.as_str() == base::NAMESPACE && self.owners.contains_key(base::NAMESPACE) {
            let (namespace, name) = (ns.clone(), name.clone());
            let name = QualifiedName { namespace, name }.to_string();
            return Err(RegistryError::OwnDeclaration { name });
        }
        Ok(())
    }

    /// Gives `namespace` to `package`, where no package owns it; code outside
    /// a package marks it unowned.
    fn own(&mut self, namespace: &str, package: &str) {
        if !matches!(self.owners.get(namespace), Some(Owner::Package(_))) {
            self.owners
                .insert(namespace.to_string(), Owner::of(package));
        }
    }

    /// The namespaces `package` owns, sorted.
    fn namespaces_of(&self, package: &str) -> Vec<String> {
        let mut out: Vec<String> = self
            .owners
            .iter()
            .filter(|(_, o)| matches!(o, Owner::Package(p) if p == package))
            .map(|(ns, _)| ns.clone())
            .collect();
        out.sort();
        out
    }

    /// `(namespace, package, declaration's put) -> outcome`: the owner's
    /// check, the declaration by `put`, and the claim of the namespace for
    /// `package`, under the caller's one lock. A declaration refused, for its
    /// problems or by an error, leaves the owners as they were.
    fn declare_for(
        &mut self,
        ns: &Name,
        package: &str,
        put: impl FnOnce(&mut State) -> Result<Outcome, RegistryError>,
    ) -> Result<Outcome, RegistryError> {
        self.check_owner(ns.as_str(), package)?;
        let out = put(self)?;
        if out.problems.is_empty() {
            self.own(ns.as_str(), package);
        }
        Ok(out)
    }

    fn put_type(&mut self, ns: &Name, def: TypeDef) -> Result<Outcome, RegistryError> {
        let q = QualifiedName {
            namespace: ns.clone(),
            name: def.name().clone(),
        };
        if TypeLookup::find(self.docs(), &q) == Some(&def) {
            return Ok(Outcome::default());
        }
        self.check_own(ns, def.name())?;
        let docs = self.docs_mut();
        let placed = docs.put_type(ns, def);
        let (d, index) = (placed.document, placed.index);
        let checked = run_check(|| {
            let mut p = check_type(docs.document(d), index);
            if p.is_empty() {
                p = check_default_cycles(&q, &format!("/types/{index}"), &*docs);
            }
            if p.is_empty() {
                let at = format!("/types/{index}");
                p = field_table_problems(&docs.document(d).types[index], &at, &*docs);
            }
            if p.is_empty()
                && let TypeDef::Struct(s) = &docs.document(d).types[index]
            {
                let at = format!("/types/{index}");
                p = check_extends(s, &q, &at, &*docs, false);
                if p.is_empty() {
                    p = check_defaults(s, &q, &at, &*docs);
                }
                if p.is_empty() && s.extends.is_some() {
                    p = inherited_tag_problems(&*docs, &q);
                }
                if p.is_empty() {
                    p = required_field_problems(
                        &*docs,
                        |i| matches!(&i.target, crate::ir::TypeRef::Named { name } if name == &q),
                    );
                }
            }
            p
        });
        match checked {
            Ok(p) if p.is_empty() => {
                let stale = refresh_stale(docs, &q);
                self.bump_generation();
                Ok(Outcome {
                    changed: true,
                    problems: p,
                    stale,
                    refused: None,
                })
            }
            Ok(p) => {
                let def = docs.undo_put(placed);
                let problems = relative(p, &format!("/types/{index}"), Holder::Def(&def));
                Ok(Outcome::refused(q, problems, def.into()))
            }
            Err(e) => {
                docs.undo_put(placed);
                Err(e)
            }
        }
    }

    /// A trait and a replacement generic share no name, which this checks again
    /// ([`held_by_generic`]): another thread can declare
    /// between a builder's check and this call.
    fn put_trait(&mut self, ns: &Name, def: TraitDef) -> Result<Outcome, RegistryError> {
        if self
            .docs()
            .namespace(ns)
            .is_some_and(|doc| doc.traits.contains(&def))
        {
            return Ok(Outcome::default());
        }
        self.check_own(ns, &def.name)?;
        let tq = QualifiedName {
            namespace: ns.clone(),
            name: def.name.clone(),
        };
        let method = def.methods.first().filter(|_| def.generic);
        if let Err(e) = held_by_generic(&tq, method.map(|m| &m.name), self.docs()) {
            return Ok(Outcome::refused(tq, vec![e], (&def).into()));
        }
        let docs = self.docs_mut();
        let placed = docs.put_trait(ns, def);
        let (d, index) = (placed.document, placed.index);
        let checked = run_check(|| {
            let mut p = check_trait(docs.document(d), index);
            if p.is_empty() {
                let t = &docs.document(d).traits[index];
                p = trait_defaults(t, &format!("/traits/{index}"), &[], &*docs);
            }
            if p.is_empty() {
                p = required_field_problems(&*docs, |i| i.r#trait == tq);
            }
            p
        });
        match checked {
            Ok(p) if p.is_empty() => {
                self.bump_generation();
                Ok(Outcome {
                    changed: true,
                    problems: p,
                    stale: Vec::new(),
                    refused: None,
                })
            }
            Ok(p) => {
                let def = &docs.document(d).traits[index];
                let problems = relative(p, &format!("/traits/{index}"), Holder::Trait(def));
                let methods = def.into();
                docs.undo_put_trait(placed);
                Ok(Outcome::refused(tq, problems, methods))
            }
            Err(e) => {
                docs.undo_put_trait(placed);
                Err(e)
            }
        }
    }

    fn put_function(&mut self, ns: &Name, def: FunctionDef) -> Result<Outcome, RegistryError> {
        if self
            .docs()
            .namespace(ns)
            .is_some_and(|doc| doc.functions.contains(&def))
        {
            return Ok(Outcome::default());
        }
        self.check_own(ns, &def.name)?;
        let docs = self.docs_mut();
        let placed = docs.put_function(ns, def);
        let (d, index) = (placed.document, placed.index);
        let checked = run_check(|| {
            let mut p = check_function(docs.document(d), index);
            if p.is_empty() {
                let f = &docs.document(d).functions[index];
                p = crate::call::check_param_defaults(
                    &f.params,
                    &f.rules,
                    &format!("/functions/{index}"),
                    &*docs,
                );
            }
            p
        });
        match checked {
            Ok(p) if p.is_empty() => {
                self.bump_generation();
                Ok(Outcome {
                    changed: true,
                    problems: p,
                    stale: Vec::new(),
                    refused: None,
                })
            }
            Ok(p) => {
                let def = docs.undo_put_function(placed);
                let name = QualifiedName {
                    namespace: ns.clone(),
                    name: def.name.clone(),
                };
                let problems = relative(p, &format!("/functions/{index}"), Holder::Function(&def));
                Ok(Outcome::refused(name, problems, def.into()))
            }
            Err(e) => {
                docs.undo_put_function(placed);
                Err(e)
            }
        }
    }

    /// Who provides the declarations of `namespace`: its owner, loaded by the
    /// host of this registry. The core provides R8's own in every host, under
    /// one host and one package.
    fn provider(&self, namespace: &Name) -> Provider {
        let host = |name| Name::new(name).expect("a valid name");
        if namespace.as_str() == base::NAMESPACE {
            return Provider {
                host: host("r8"),
                package: Some(base::NAMESPACE.into()),
            };
        }
        Provider {
            host: self.host.clone().unwrap_or_else(|| host("rust")),
            package: match self.owners.get(namespace.as_str()) {
                Some(Owner::Package(p)) => Some(p.as_str().into()),
                _ => None,
            },
        }
    }

    /// What `def` reaches among the declarations that the registry holds.
    fn reached(&self, def: &WorkflowDef) -> Vec<Reached> {
        reached::reached(def, self.docs(), &|ns| self.provider(ns))
    }

    /// The second check of the workflow `q` ([`Registry::recheck_workflow`]).
    fn recheck_workflow(
        &mut self,
        q: &QualifiedName,
        copy: &Digest,
    ) -> Result<Option<Recheck>, RegistryError> {
        let docs = self.docs();
        let Some(doc) = docs.namespace(&q.namespace) else {
            return Ok(None);
        };
        let Some(index) = doc.workflows.iter().position(|w| w.name == q.name) else {
            return Ok(None);
        };
        let held = &doc.workflows[index];
        if *copy != workflow_digest(held) {
            return Ok(Some(Recheck::Another));
        }
        let current = self.reached(held);
        if held.reached == current {
            return Ok(Some(Recheck::Same));
        }
        let changed: Vec<Reached> = (reached::changed(&held.reached, &current).into_iter())
            .cloned()
            .collect();
        let problems = run_check(|| check_workflow(doc, index, docs))?;
        if !problems.is_empty() {
            let def = held.clone().signature();
            let at = format!("/workflows/{index}");
            return Ok(Some(Recheck::Refused(WorkflowRefused {
                name: q.clone(),
                changed: changed.into_iter().map(|r| r.name).collect(),
                problems: relative(problems, &at, Holder::Function(&def)),
            })));
        }
        let def = WorkflowDef {
            reached: current,
            ..held.clone()
        };
        let _ = self.docs_mut().put_workflow(&q.namespace, def);
        self.bump_generation();
        Ok(Some(Recheck::Changed(changed)))
    }

    /// Puts a workflow with what it reaches and checks it whole
    /// ([`check_workflow`]), its steps against the declarations that the registry
    /// holds; a workflow with problems is undone.
    fn put_workflow(&mut self, ns: &Name, mut def: WorkflowDef) -> Result<Outcome, RegistryError> {
        def.reached = self.reached(&def);
        let held = self.docs().namespace(ns);
        if held.is_some_and(|doc| doc.workflows.contains(&def)) {
            return Ok(Outcome::default());
        }
        self.check_own(ns, &def.name)?;
        let docs = self.docs_mut();
        let placed = docs.put_workflow(ns, def);
        let (d, index) = (placed.document, placed.index);
        match run_check(|| check_workflow(docs.document(d), index, &*docs)) {
            Ok(p) if p.is_empty() => {
                self.bump_generation();
                Ok(Outcome {
                    changed: true,
                    ..Outcome::default()
                })
            }
            Ok(p) => {
                let def = docs.undo_put_workflow(placed).signature();
                let name = QualifiedName::new(ns.clone(), def.name.clone());
                let problems = relative(p, &format!("/workflows/{index}"), Holder::Function(&def));
                Ok(Outcome::refused(name, problems, def.into()))
            }
            Err(e) => {
                docs.undo_put_workflow(placed);
                Err(e)
            }
        }
    }

    /// Puts an impl and checks the tag values of its trait's implementors
    /// (`check_tags()`); an impl with problems is undone.
    fn put_impl(&mut self, ns: &Name, def: ImplDef) -> Result<Outcome, RegistryError> {
        if self
            .docs()
            .namespace(ns)
            .is_some_and(|doc| doc.impls.contains(&def))
        {
            return Ok(Outcome::default());
        }
        let tr = def.r#trait.clone();
        let mut found = crate::ir::dispatch::check_impl(self.docs(), ns, &def, "");
        found.extend(crate::ir::dispatch::duplicate_impls(
            self.docs(),
            ns,
            &def,
            "",
        ));
        let held = self.docs().namespace(ns).into_iter().flat_map(|d| &d.impls);
        found.extend(
            held.filter(|i| crate::ir::dispatch::indistinct(&def, i))
                .map(|i| crate::ir::dispatch::conflict_error(&def, i, "")),
        );
        let docs = self.docs_mut();
        let d = docs.document_position(ns);
        let impls = docs.impls_mut(d);
        let at = impls.iter().position(|i| {
            i.r#trait == def.r#trait && i.type_args == def.type_args && i.target == def.target
        });
        let replaced = at.map(|at| (at, impls.remove(at)));
        impls.push(def);
        let checked = run_check(|| {
            let mut p = check_tags(&*docs, &tr, &|_| String::new());
            p.extend(found);
            p
        });
        match checked {
            Ok(p) if p.is_empty() => {
                self.bump_generation();
                Ok(Outcome {
                    changed: true,
                    problems: p,
                    stale: Vec::new(),
                    refused: None,
                })
            }
            other => {
                let impls = docs.impls_mut(d);
                impls.pop();
                if let Some((at, i)) = replaced {
                    impls.insert(at, i);
                }
                docs.remove_document_if_empty(d);
                other.map(|p| Outcome {
                    changed: false,
                    problems: p,
                    stale: Vec::new(),
                    refused: None,
                })
            }
        }
    }

    /// Puts an impl without its check; an impl of the same trait for the same
    /// target, with the same type arguments, is replaced.
    fn put_impl_unchecked(&mut self, ns: &Name, def: ImplDef) -> bool {
        if self
            .docs()
            .namespace(ns)
            .is_some_and(|doc| doc.impls.contains(&def))
        {
            return false;
        }
        let docs = self.docs_mut();
        let d = docs.document_position(ns);
        let impls = docs.impls_mut(d);
        impls.retain(|i| {
            !(i.r#trait == def.r#trait && i.type_args == def.type_args && i.target == def.target)
        });
        impls.push(def);
        self.bump_generation();
        true
    }

    /// Puts a declaration without its check, as a package's records at load
    /// are put before `check_namespaces()` checks them whole.
    fn put_unchecked(&mut self, ns: &Name, d: Declaration) -> bool {
        match d {
            Declaration::Type(t) => {
                let q = QualifiedName {
                    namespace: ns.clone(),
                    name: t.name().clone(),
                };
                if TypeLookup::find(self.docs(), &q) == Some(&t) {
                    return false;
                }
                let docs = self.docs_mut();
                let _ = docs.put_type(ns, t);
                refresh_stale(docs, &q);
                self.bump_generation();
                true
            }
            Declaration::Trait(t) => {
                if self
                    .docs()
                    .namespace(ns)
                    .is_some_and(|doc| doc.traits.contains(&t))
                {
                    return false;
                }
                let _ = self.docs_mut().put_trait(ns, t);
                self.bump_generation();
                true
            }
            Declaration::Impl(i) => self.put_impl_unchecked(ns, i),
            Declaration::Function(f) => {
                if self
                    .docs()
                    .namespace(ns)
                    .is_some_and(|doc| doc.functions.contains(&f))
                {
                    return false;
                }
                let _ = self.docs_mut().put_function(ns, f);
                self.bump_generation();
                true
            }
            Declaration::Workflow(w) => {
                if self
                    .docs()
                    .namespace(ns)
                    .is_some_and(|doc| doc.workflows.contains(&w))
                {
                    return false;
                }
                let _ = self.docs_mut().put_workflow(ns, w);
                self.bump_generation();
                true
            }
        }
    }
}

/// The tag problems of the traits that the ancestors of the struct `q`
/// implement, which `q` inherits: its tag value and its fields enter their
/// checks.
fn inherited_tag_problems(docs: &DocumentSet, q: &QualifiedName) -> Vec<DeclError> {
    let ancestors = docs.ancestors(q);
    let mut traits: Vec<&QualifiedName> = Vec::new();
    for doc in docs.documents() {
        for i in &doc.impls {
            if let crate::ir::TypeRef::Named { name } = &i.target
                && ancestors.contains(name)
                && !traits.contains(&&i.r#trait)
            {
                traits.push(&i.r#trait);
            }
        }
    }
    traits
        .into_iter()
        .flat_map(|t| check_tags(docs, t, &|_| String::new()))
        .collect()
}

/// Marks the struct `q` and its descendants stale or not, every parent
/// before its children: a struct is stale when its parent is stale or its
/// inherited fields or rules disagree with its parent's. Returns the stale
/// ones.
fn refresh_stale(docs: &mut DocumentSet, q: &QualifiedName) -> Vec<QualifiedName> {
    // A struct outside every chain, when nothing is stale, stays so.
    let in_chain = matches!(
        TypeLookup::find(&*docs, q),
        Some(TypeDef::Struct(s)) if s.extends.is_some()
    );
    if !in_chain && docs.children(q).is_empty() && !docs.has_stale() {
        return Vec::new();
    }
    let mut order = vec![q.clone()];
    order.extend(docs.descendants(q));
    let mut out = Vec::new();
    for t in &order {
        let stale = match TypeLookup::find(&*docs, t) {
            Some(TypeDef::Struct(s)) => s.extends.as_ref().is_some_and(|p| {
                docs.is_stale(p) || !check_extends(s, t, "", &*docs, true).is_empty()
            }),
            _ => false,
        };
        docs.set_stale(t, stale);
        if stale {
            out.push(t.clone());
        }
    }
    out
}

/// The problems of a document with their paths relative to the declaration at
/// `prefix`, and with the names of the members of `def`, that
/// declaration, that hold them.
fn relative(problems: Vec<DeclError>, prefix: &str, def: Holder<'_>) -> Vec<DeclError> {
    problems
        .into_iter()
        .map(|mut e| {
            if let Some(rest) = e.path.strip_prefix(prefix) {
                e.names = names_in(rest, def);
                e.path = rest.to_string();
            }
            e
        })
        .collect()
}

/// Runs a declaration's check; a panic of the check is an error, after
/// which the caller undoes the put.
fn run_check(check: impl FnOnce() -> Vec<DeclError>) -> Result<Vec<DeclError>, RegistryError> {
    std::panic::catch_unwind(std::panic::AssertUnwindSafe(check))
        .map_err(|_| RegistryError::CheckPanicked)
}

/// Pushes the trait `q` onto `out` after its supertraits, each once, those
/// alone whose namespace is `own`; `met` holds the names visited, so that a
/// cycle ends.
fn traits_first(
    docs: &DocumentSet,
    own: &dyn Fn(&Name) -> bool,
    q: &QualifiedName,
    met: &mut Vec<QualifiedName>,
    out: &mut Vec<QualifiedName>,
) {
    if !own(&q.namespace) || met.contains(q) {
        return;
    }
    met.push(q.clone());
    let supertraits = TypeLookup::trait_of(docs, q).map(|t| &t.supertraits);
    for s in supertraits.into_iter().flatten() {
        traits_first(docs, own, s, met, out);
    }
    out.push(q.clone());
}

/// One problem of a batch of declarations, with the qualified name of the
/// declaration it belongs to.
#[derive(Debug, Clone, PartialEq)]
pub struct BatchProblem {
    /// The qualified name of the type or trait.
    pub name: String,
    /// The problem, with its path relative to the declaration.
    pub problem: DeclError,
}

/// The declarations of a session.
pub struct Registry {
    state: Mutex<State>,
}

impl Default for Registry {
    fn default() -> Registry {
        let name = base::NAMESPACE.to_string();
        Registry {
            state: Mutex::new(State {
                snapshot: Arc::clone(base::base()),
                owners: HashMap::from([(name.clone(), Owner::Package(name))]),
                ..State::default()
            }),
        }
    }
}

/// R8's own declarations, which every registry holds.
pub(crate) fn own_declarations() -> &'static Arc<Snapshot> {
    base::base()
}

impl Registry {
    /// A registry of R8's own declarations alone: the namespace `R8`, which
    /// belongs to the package `R8`.
    pub fn new() -> Registry {
        Registry::default()
    }

    /// `host -> registry`: as [`Registry::new`], for the declarations that
    /// `host` loads, such as `r` or `python`, which a workflow's record states of
    /// each declaration that the workflow reaches ([`Provider::host`]). The host
    /// of [`Registry::new`] is `rust`.
    pub fn with_host(host: Name) -> Registry {
        let r = Registry::default();
        r.state().host = Some(host);
        r
    }

    /// `(host, declarations) -> registry`: a registry of the declarations that a session of
    /// `host` holds, for one that keeps them as a snapshot, such as r8's: a declaration
    /// changes the registry, whose [`Registry::snapshot`] the session then holds. No
    /// package owns a namespace but R8's own.
    pub fn of_snapshot(host: Name, snapshot: Arc<Snapshot>) -> Registry {
        let r = Registry::with_host(host);
        r.state().snapshot = snapshot;
        r
    }

    /// The state; a lock poisoned by a panic elsewhere is recovered, since
    /// every change leaves the state whole before it can panic.
    fn state(&self) -> MutexGuard<'_, State> {
        self.state.lock().unwrap_or_else(PoisonError::into_inner)
    }

    /// The documents at the call with their compiled types, which a
    /// validation reads as its lookup: each type is compiled on its first
    /// use, once for the documents of the call ([`Snapshot`]). Later changes
    /// do not reach it.
    pub fn snapshot(&self) -> Arc<Snapshot> {
        Arc::clone(&self.state().snapshot)
    }

    /// A number that increases with each change of the documents.
    pub fn generation(&self) -> u64 {
        self.state().generation
    }

    /// The outcome of the type declaration `def` in the namespace `ns`, of which
    /// `Registry::declare_type()` makes its answer.
    #[doc(hidden)]
    pub fn type_outcome(&self, ns: &Name, def: TypeDef) -> Result<Outcome, RegistryError> {
        self.state().put_type(ns, def)
    }

    /// `(namespace, package, declaration) -> outcome`: as
    /// [`Registry::declare_type`], for the package `package` (`""` for code
    /// outside a package), which claims the namespace in the same operation.
    /// A namespace of another package is [`RegistryError::NamespaceOwned`],
    /// and a declaration with problems claims nothing.
    ///
    /// A declaration with problems is an `Ok`: [`Outcome::problems`] holds them, and
    /// the registry stays unchanged.
    pub fn declare_type_for(
        &self,
        ns: &Name,
        package: &str,
        def: TypeDef,
    ) -> Result<Outcome, RegistryError> {
        self.state()
            .declare_for(ns, package, |s| s.put_type(ns, def))
    }

    /// Checks the trait declaration `def` and registers it, replacing a
    /// trait of the same name.
    ///
    /// A declaration with problems is an `Ok`: [`Outcome::problems`] holds them, and
    /// the registry stays unchanged.
    pub fn declare_trait(&self, ns: &Name, def: TraitDef) -> Result<Outcome, RegistryError> {
        self.state().put_trait(ns, def)
    }

    /// `(namespace, package, declaration) -> outcome`: as
    /// [`Registry::declare_trait`], with the claim of the namespace for
    /// `package`, as [`Registry::declare_type_for`] states it.
    ///
    /// A declaration with problems is an `Ok`: [`Outcome::problems`] holds them, and
    /// the registry stays unchanged.
    pub fn declare_trait_for(
        &self,
        ns: &Name,
        package: &str,
        def: TraitDef,
    ) -> Result<Outcome, RegistryError> {
        self.state()
            .declare_for(ns, package, |s| s.put_trait(ns, def))
    }

    /// Checks the function declaration `def` and registers it, replacing a
    /// function of the same name.
    ///
    /// A declaration with problems is an `Ok`: [`Outcome::problems`] holds them, and
    /// the registry stays unchanged.
    pub fn declare_function(&self, ns: &Name, def: FunctionDef) -> Result<Outcome, RegistryError> {
        self.state().put_function(ns, def)
    }

    /// `(namespace, package, declaration) -> outcome`: as
    /// [`Registry::declare_function`], with the claim of the namespace for
    /// `package`, as [`Registry::declare_type_for`] states it.
    ///
    /// A declaration with problems is an `Ok`: [`Outcome::problems`] holds them, and
    /// the registry stays unchanged.
    pub fn declare_function_for(
        &self,
        ns: &Name,
        package: &str,
        def: FunctionDef,
    ) -> Result<Outcome, RegistryError> {
        self.state()
            .declare_for(ns, package, |s| s.put_function(ns, def))
    }

    /// `(namespace, declaration) -> outcome`: declares a workflow, whose steps
    /// call functions, generics, and constructors that the registry holds
    /// ([`check_workflow`]).
    ///
    /// A declaration with problems is an `Ok`: [`Outcome::problems`] holds them, and
    /// the registry stays unchanged.
    pub fn declare_workflow(&self, ns: &Name, def: WorkflowDef) -> Result<Outcome, RegistryError> {
        self.state().put_workflow(ns, def)
    }

    /// `(namespace, package, declaration) -> outcome`: as
    /// [`Registry::declare_workflow`], with the claim of the namespace for
    /// `package`, as [`Registry::declare_type_for`] states it.
    ///
    /// A declaration with problems is an `Ok`: [`Outcome::problems`] holds them, and
    /// the registry stays unchanged.
    pub fn declare_workflow_for(
        &self,
        ns: &Name,
        package: &str,
        def: WorkflowDef,
    ) -> Result<Outcome, RegistryError> {
        self.state()
            .declare_for(ns, package, |s| s.put_workflow(ns, def))
    }

    /// `(workflow, copy) -> what the second check found`: compares what the workflow `q`
    /// reaches with what its check found, as a host does before the first use of
    /// a workflow that a package's records or another session gave, and checks
    /// its steps again where a declaration changed. `None` where the registry
    /// holds no such workflow.
    ///
    /// `copy` is the digest of the declaration that made the host's object
    /// ([`workflow_digest`]). Where the registry's workflow has another, the
    /// answer is [`Recheck::Another`]: the object's call
    /// would otherwise run the steps of the other workflow.
    pub fn recheck_workflow(
        &self,
        q: &QualifiedName,
        copy: &Digest,
    ) -> Result<Option<Recheck>, RegistryError> {
        self.state().recheck_workflow(q, copy)
    }

    /// `(workflow, copy) -> (package, name)`: each package that provides what the
    /// workflow `q` reaches and the registry lacks, with the first such
    /// declaration in the order of the hash. A host loads these packages before
    /// [`Registry::recheck_workflow`], since a package that names another's
    /// function in a step does not load the other. `None` where the registry holds
    /// no such workflow, and none listed where `copy` is the digest of another
    /// declaration of the name, whose use is refused.
    pub fn workflow_packages(
        &self,
        q: &QualifiedName,
        copy: &Digest,
    ) -> Option<Vec<(String, QualifiedName)>> {
        let state = self.state();
        let doc = state.docs().namespace(&q.namespace)?;
        let held = doc.workflows.iter().find(|w| w.name == q.name)?;
        if *copy != workflow_digest(held) {
            return Some(Vec::new());
        }
        let current = state.reached(held);
        let lacks = |r: &Reached| {
            let mut now = current.iter();
            !now.any(|c| c.digest.is_some() && (c.kind, &c.name) == (r.kind, &r.name))
        };
        let mut packages: Vec<(String, QualifiedName)> = Vec::new();
        for r in &held.reached {
            if let Some(p) = r.provider.package.as_deref()
                && !packages.iter().any(|(listed, _)| listed == p)
                && lacks(r)
            {
                packages.push((p.to_string(), r.name.clone()));
            }
        }
        Some(packages)
    }

    /// The record of the workflow `q`, after the declarations that it reaches
    /// and that no package provides, so that another session declares them
    /// first: the types with the structs that they extend, the traits, those of
    /// the generics among them, with what they reach, and the functions. What a
    /// package provides is left out, since the package's own records declare it.
    /// The impls of a trait are left out too, as is the body of a function.
    pub fn workflow_record(&self, q: &QualifiedName) -> Option<Vec<u8>> {
        let state = self.state();
        let docs = state.docs();
        let find = |w: &&WorkflowDef| w.name == q.name;
        let w = (docs.namespace(&q.namespace)?.workflows.iter()).find(find)?;
        let own = |ns: &Name| state.provider(ns).package.is_none();
        // A trait is declared whole, so a generic brings its trait and what the
        // trait's other methods name.
        let from = w.reached.iter().map(|r| match r.kind {
            ReachedKind::Generic => match generic_trait(&r.name, docs) {
                Some((ns, t)) => (
                    ReachedKind::Trait,
                    QualifiedName::new(ns.clone(), t.name.clone()),
                ),
                None => (r.kind, r.name.clone()),
            },
            kind => (kind, r.name.clone()),
        });
        let mut types: Vec<QualifiedName> = Vec::new();
        let (mut met, mut traits, mut functions) = (Vec::new(), Vec::new(), Vec::new());
        for (kind, name) in reached::reached_from(from, docs) {
            match kind {
                ReachedKind::Type => {
                    for r in docs.reachable_from(&name) {
                        if own(&r.namespace) && !types.contains(&r) {
                            types.push(r);
                        }
                    }
                }
                ReachedKind::Trait => traits_first(docs, &own, &name, &mut met, &mut traits),
                ReachedKind::Function if own(&name.namespace) => functions.push(name),
                ReachedKind::Function | ReachedKind::Generic => {}
            }
        }
        let types = types.iter().filter_map(|n| {
            TypeLookup::find(docs, n).map(|d| (&n.namespace, DeclarationRef::Type(d)))
        });
        let traits = traits.iter().filter_map(|n| {
            TypeLookup::trait_of(docs, n).map(|t| (&n.namespace, DeclarationRef::Trait(t)))
        });
        let functions = functions.iter().filter_map(|n| {
            TypeLookup::function_of(docs, n).map(|f| (&n.namespace, DeclarationRef::Function(f)))
        });
        let workflow = std::iter::once((&q.namespace, DeclarationRef::Workflow(w)));
        Some(record::encode(
            types.chain(traits).chain(functions).chain(workflow),
        ))
    }

    /// The record of the function `q`, with the types that its parameters and
    /// its return type name.
    pub fn function_record(&self, q: &QualifiedName) -> Option<Vec<u8>> {
        let docs = self.snapshot();
        let f = TypeLookup::function_of(&*docs, q)?;
        let mut names: Vec<QualifiedName> = Vec::new();
        let types = f
            .params
            .iter()
            .filter_map(|p| p.ty())
            .chain(match &f.return_type {
                Some(crate::ir::ReturnType::Type(t)) => Some(&**t),
                _ => None,
            });
        for t in types {
            let mut named = Vec::new();
            t.collect_named_types(true, &mut named);
            for n in named {
                for r in docs.reachable_from(n) {
                    if !names.contains(&r) {
                        names.push(r);
                    }
                }
            }
        }
        let entries = names
            .iter()
            .filter_map(|n| {
                TypeLookup::find(&*docs, n).map(|d| (&n.namespace, DeclarationRef::Type(d)))
            })
            .chain(std::iter::once((&q.namespace, DeclarationRef::Function(f))));
        Some(record::encode(entries))
    }

    /// Registers an impl, replacing one of the same trait for the same
    /// target; whether the documents changed.
    ///
    /// A declaration with problems is an `Ok`: [`Outcome::problems`] holds them, and
    /// the registry stays unchanged.
    pub fn declare_impl(&self, ns: &Name, def: ImplDef) -> Result<Outcome, RegistryError> {
        self.state().put_impl(ns, def)
    }

    /// `(namespace, package, declaration) -> outcome`: as
    /// [`Registry::declare_impl`], with the claim of the namespace for
    /// `package`, as [`Registry::declare_type_for`] states it.
    ///
    /// A declaration with problems is an `Ok`: [`Outcome::problems`] holds them, and
    /// the registry stays unchanged.
    pub fn declare_impl_for(
        &self,
        ns: &Name,
        package: &str,
        def: ImplDef,
    ) -> Result<Outcome, RegistryError> {
        self.state()
            .declare_for(ns, package, |s| s.put_impl(ns, def))
    }

    /// Declares the entries of declaration records in order, under one
    /// lock, the workflows after the declarations that their steps reach: each
    /// through its check, or, with `check` false, without it, as
    /// at a package's load, after which `check_namespaces()` checks the
    /// package's namespaces whole. Returns whether the documents changed,
    /// and the problems. The entries come from the records of `package`, `""`
    /// for a type object's: such records carry the declarations that their types
    /// reach, those of other packages' namespaces among them, and an entry of a
    /// namespace that another package owns is skipped, since the owner's own
    /// records declare it. R8's own declarations stay those that the registry
    /// starts with: a record of another in the namespace `R8` is
    /// [`RegistryError::NamespaceOwned`], and changes nothing.
    pub fn declare_records(
        &self,
        mut entries: Vec<Entry>,
        package: &str,
        check: bool,
    ) -> Result<(bool, Vec<BatchProblem>), RegistryError> {
        let mut state = self.state();
        if !package.is_empty() {
            entries.retain(|e| state.owner_against(e.namespace.as_str(), package).is_none());
        }
        if entries
            .iter()
            .any(|e| e.namespace.as_str() == base::NAMESPACE && !state.holds(e))
        {
            state.check_owner(base::NAMESPACE, "")?;
        }
        entries.sort_by_key(|e| matches!(e.declaration, Declaration::Workflow(_)));
        let mut changed = false;
        let mut problems = Vec::new();
        for entry in entries {
            let ns = entry.namespace;
            if !check {
                changed |= state.put_unchecked(&ns, entry.declaration);
                continue;
            }
            let (name, outcome) = match entry.declaration {
                Declaration::Type(t) => {
                    let name = format!("{ns}::{}", t.name());
                    (name, state.put_type(&ns, t)?)
                }
                Declaration::Trait(t) => {
                    let name = format!("{ns}::{}", t.name);
                    (name, state.put_trait(&ns, t)?)
                }
                Declaration::Impl(i) => {
                    let name = i.title();
                    (name, state.put_impl(&ns, i)?)
                }
                Declaration::Function(f) => {
                    let name = format!("{ns}::{}", f.name);
                    (name, state.put_function(&ns, f)?)
                }
                Declaration::Workflow(w) => {
                    let name = format!("{ns}::{}", w.name);
                    (name, state.put_workflow(&ns, w)?)
                }
            };
            changed |= outcome.changed;
            problems.extend(outcome.problems.into_iter().map(|problem| BatchProblem {
                name: name.clone(),
                problem,
            }));
        }
        Ok((changed, problems))
    }

    /// Declares the entries of the record of a workflow that another session
    /// gave ([`Registry::workflow_record`]). A declaration whose name the
    /// registry holds stays as the registry holds it, and any other passes its
    /// check. The workflow enters with the digests that its record holds and
    /// without a check of its steps, so that [`Registry::recheck_workflow`] names
    /// what differs between the sessions. Returns as
    /// [`Registry::declare_records`].
    pub fn declare_workflow_record(
        &self,
        mut entries: Vec<Entry>,
    ) -> Result<(bool, Vec<BatchProblem>), RegistryError> {
        {
            let state = self.state();
            entries.retain(|e| !state.holds_name(e));
        }
        let is_workflow = |e: &Entry| matches!(e.declaration, Declaration::Workflow(_));
        let (workflows, others) = entries.into_iter().partition(is_workflow);
        let (changed, problems) = self.declare_records(others, "", true)?;
        if !problems.is_empty() {
            return Ok((changed, problems));
        }
        let (put, _) = self.declare_records(workflows, "", false)?;
        Ok((changed || put, problems))
    }

    /// The problems of whole namespaces, each document checked once: what a
    /// declaration's own check cannot see, such as a rule that reads a field
    /// of a type declared again without that field.
    ///
    /// A struct of these namespaces whose parent is in another namespace is
    /// checked against it, so that a package built against an earlier
    /// declaration of a parent reports `extends_stale`. A struct of another
    /// namespace that the parent's declaration leaves stale is not a problem
    /// of these namespaces; [`Registry::stale_types`] lists it.
    pub fn check_namespaces(&self, namespaces: &[String]) -> Vec<(String, DeclError)> {
        self.check_namespaces_with(namespaces, &[])
    }

    /// [`Registry::check_namespaces`], with the impls of these namespaces
    /// also checked against the registry: an impl of a trait of another
    /// namespace against the trait (`impl_arity`), an impl of the same tuple
    /// in another namespace (`duplicate_impl`), two impls for classes of a
    /// host that a call cannot tell apart (`conflicting_impls`), and two
    /// impls of one trait
    /// that are each more specific in a position, with no impl at their meet
    /// (`dispatch_ambiguous`), for pairs of impls of these namespaces or of
    /// one of them and one of `imports`, the namespaces of the packages a
    /// package imports. An ambiguity between impls of unrelated packages is
    /// reported where a call meets it.
    pub fn check_namespaces_with(
        &self,
        namespaces: &[String],
        imports: &[String],
    ) -> Vec<(String, DeclError)> {
        let docs = self.snapshot();
        let mut out = Vec::new();
        for n in namespaces {
            if let Some(doc) = docs.documents().iter().find(|d| d.namespace.as_str() == n) {
                out.extend(
                    check_document_records(doc)
                        .into_iter()
                        .map(|e| (n.clone(), e)),
                );
            }
        }
        // The tag values of every trait declared or implemented in these
        // namespaces.
        let mut traits: Vec<(String, QualifiedName)> = Vec::new();
        for doc in docs.documents() {
            if !namespaces.iter().any(|n| n == doc.namespace.as_str()) {
                continue;
            }
            let declared = doc.traits.iter().map(|t| QualifiedName {
                namespace: doc.namespace.clone(),
                name: t.name.clone(),
            });
            let implemented = doc.impls.iter().map(|i| i.r#trait.clone());
            for t in declared.chain(implemented) {
                if !traits.iter().any(|(_, x)| *x == t) {
                    traits.push((doc.namespace.to_string(), t));
                }
            }
        }
        for (ns, t) in &traits {
            out.extend(
                check_tags(&*docs, t, &|_| String::new())
                    .into_iter()
                    .map(|e| (ns.clone(), e)),
            );
        }
        for doc in docs.documents() {
            if !namespaces.iter().any(|n| n == doc.namespace.as_str()) {
                continue;
            }
            for (i, t) in doc.types.iter().enumerate() {
                // The check of the document reads the structs of its own
                // namespace alone.
                out.extend(
                    field_table_problems(t, &format!("/types/{i}"), &*docs)
                        .into_iter()
                        .map(|e| (doc.namespace.to_string(), e)),
                );
                let TypeDef::Struct(s) = t else { continue };
                let Some(parent) = &s.extends else { continue };
                // `check_document()` checks a parent in the child's own
                // document.
                if parent.namespace == doc.namespace {
                    continue;
                }
                let q = QualifiedName {
                    namespace: doc.namespace.clone(),
                    name: s.name.clone(),
                };
                out.extend(
                    check_extends(s, &q, &format!("/types/{i}"), &*docs, true)
                        .into_iter()
                        .map(|e| (doc.namespace.to_string(), e)),
                );
            }
            for (i, imp) in doc.impls.iter().enumerate() {
                let path = format!("/impls/{i}");
                // `check_document_records()` checks an impl of a trait of
                // the impl's own document.
                if imp.r#trait.namespace != doc.namespace {
                    out.extend(
                        crate::ir::dispatch::check_impl_arity(&*docs, imp, &path)
                            .into_iter()
                            .map(|e| (doc.namespace.to_string(), e)),
                    );
                }
                out.extend(
                    crate::ir::dispatch::duplicate_impls(&docs, &doc.namespace, imp, &path)
                        .into_iter()
                        .map(|e| (doc.namespace.to_string(), e)),
                );
                out.extend(
                    crate::ir::dispatch::check_required(&*docs, imp, &path)
                        .into_iter()
                        .map(|e| (doc.namespace.to_string(), e)),
                );
            }
        }
        let own = |n: &Name| namespaces.iter().any(|x| x == n.as_str());
        let known = |n: &Name| own(n) || imports.iter().any(|x| x == n.as_str());
        for (_, t) in &traits {
            let Some(tr) = docs.trait_of(t) else { continue };
            let found = crate::ir::dispatch::impls_by_namespace(&docs, t);
            let impls: Vec<&ImplDef> = found.iter().map(|(_, i)| *i).collect();
            let pair = |a: usize, b: usize| {
                let (na, nb) = (found[a].0, found[b].0);
                (own(na) && known(nb)) || (own(nb) && known(na))
            };
            for mut a in
                crate::ir::dispatch::ambiguities(&*docs, &impls, tr.dispatch_arity(), &pair)
            {
                // The problem belongs to the checked namespace's impl.
                if !own(found[a.first].0) {
                    std::mem::swap(&mut a.first, &mut a.second);
                }
                let ns = found[a.first].0;
                let index = docs
                    .namespace(ns)
                    .and_then(|d| d.impls.iter().position(|i| i == impls[a.first]))
                    .unwrap_or(0);
                let path_of = |_: &ImplDef| format!("/impls/{index}");
                out.push((
                    ns.to_string(),
                    crate::ir::ambiguity_error(&impls, &a, &path_of),
                ));
            }
        }
        // A document's own check reports an ambiguity between two of its
        // impls of its own trait too.
        let mut seen: Vec<(String, DeclError)> = Vec::with_capacity(out.len());
        for problem in out {
            if !seen.contains(&problem) {
                seen.push(problem);
            }
        }
        seen
    }

    /// Claims `namespace` for `package` (`""` for code outside a package):
    /// the first package to declare into a namespace owns it, and code
    /// outside a package owns none. Returns the package that owns it already
    /// and refuses the claim, if any.
    pub fn claim(&self, namespace: &str, package: &str) -> Option<String> {
        let mut state = self.state();
        if let Some(owner) = state.owner_against(namespace, package) {
            return Some(owner.to_string());
        }
        state.own(namespace, package);
        None
    }

    /// The stale structs, sorted by qualified name.
    pub fn stale_types(&self) -> Vec<QualifiedName> {
        self.snapshot().stale_types()
    }

    /// `(namespace, package) -> nothing, or RegistryError::NamespaceOwned`:
    /// whether `package` (`""` for code outside a package) may declare into
    /// `namespace`, without claiming it, which a host reads before the rest
    /// of a declaration, so that the refusal of the namespace comes first.
    pub fn check_owner(&self, namespace: &str, package: &str) -> Result<(), RegistryError> {
        self.state().check_owner(namespace, package)
    }

    /// The package that owns `namespace`, without claiming it.
    pub fn owner(&self, namespace: &str) -> Option<String> {
        match self.state().owners.get(namespace) {
            Some(Owner::Package(p)) => Some(p.clone()),
            _ => None,
        }
    }

    /// The namespaces `package` owns, sorted.
    pub fn namespaces_of(&self, package: &str) -> Vec<String> {
        self.state().namespaces_of(package)
    }

    /// The declaration record of the registered type `q` and of every
    /// named type it reaches, the reached types first; `None` when `q` is
    /// not registered.
    pub fn type_record(&self, q: &QualifiedName) -> Option<Vec<u8>> {
        let docs = self.snapshot();
        let names = docs.reachable_from(q);
        if names.is_empty() {
            return None;
        }
        Some(record::encode(names.iter().filter_map(|n| {
            TypeLookup::find(&*docs, n).map(|d| (&n.namespace, DeclarationRef::Type(d)))
        })))
    }

    /// Saves the documents, the owners, and what `set_aside()` holds, which
    /// `restore()` brings back and `release()` discards; saves nest.
    pub fn save(&self) -> SaveToken {
        let mut state = self.state();
        state.next_token += 1;
        let token = state.next_token;
        let saved = Saved {
            token,
            documents: Arc::clone(state.snapshot.document_set()),
            owners: state.owners.clone(),
            aside: state.aside.clone(),
        };
        state.saved.push(saved);
        SaveToken(token)
    }

    /// `package -> the impls taken`: takes the documents of the namespaces
    /// that `package` owns out of the registry, so that the declarations of
    /// its new version are checked against what a fresh session holds; the
    /// package keeps the namespaces. The save that precedes the call holds
    /// the documents, for `reinstate()` and `restore()`.
    pub fn withdraw(&self, package: &str) -> Vec<ImplDef> {
        let mut state = self.state();
        let mut impls = Vec::new();
        for ns in state.namespaces_of(package) {
            let Ok(ns) = Name::new(&ns) else { continue };
            if state.docs().namespace(&ns).is_none() {
                continue;
            }
            if let Some(doc) = state.docs_mut().take_namespace(&ns) {
                impls.extend(doc.impls);
                state.bump_generation();
            }
        }
        impls
    }

    /// `package -> the impls taken`: takes the traits, the functions, the
    /// workflows, and the impls of the namespaces that `package` owns out of
    /// the registry, for the evaluation of the package's code in a new
    /// namespace, which declares them again one at a time. The registry holds
    /// the traits, the functions, and the workflows aside, for `reinstate()`,
    /// until the package registers; the types stay, since live values read
    /// them.
    pub fn set_aside(&self, package: &str) -> Vec<ImplDef> {
        let mut state = self.state();
        let mut impls = Vec::new();
        for ns in state.namespaces_of(package) {
            let Ok(ns) = Name::new(&ns) else { continue };
            let methods = |d: &IrDocument| {
                !(d.traits.is_empty()
                    && d.functions.is_empty()
                    && d.workflows.is_empty()
                    && d.impls.is_empty())
            };
            if !state.docs().namespace(&ns).is_some_and(methods) {
                continue;
            }
            let Some(doc) = state.docs_mut().take_methods(&ns) else {
                continue;
            };
            state.bump_generation();
            let held = state.aside.entry(package.to_string()).or_default();
            let taken = (doc.traits.into_iter().map(Declaration::Trait))
                .chain(doc.functions.into_iter().map(Declaration::Function))
                .chain(doc.workflows.into_iter().map(Declaration::Workflow));
            for d in taken {
                held.retain(|(n, h)| !(n == &ns && h.name() == d.name()));
                held.push((ns.clone(), d));
            }
            impls.extend(doc.impls);
        }
        impls
    }

    /// `package -> nothing`: puts back, unchecked, the types, the traits,
    /// the functions, and the workflows of `package` that the most recent save holds, and those
    /// that `set_aside()` holds, and that its new version lacks: live values,
    /// the structs that extend a type, and the impls of other packages read
    /// them. A name that the new version declares, as whichever kind, stays
    /// the new version's, and an impl does not return. Nothing of the package
    /// stays aside.
    pub fn reinstate(&self, package: &str) {
        let mut state = self.state();
        let saved = state.saved.last().map(|s| Arc::clone(&s.documents));
        let aside = state.aside.remove(package).unwrap_or_default();
        for ns in state.namespaces_of(package) {
            let declared: HashSet<Name> = (state.docs().documents().iter())
                .filter(|d| d.namespace.as_str() == ns)
                .flat_map(|d| {
                    (d.types.iter().map(TypeDef::name))
                        .chain(d.traits.iter().map(|t| &t.name))
                        .chain(d.functions.iter().map(|f| &f.name))
                        .chain(d.workflows.iter().map(|w| &w.name))
                })
                .cloned()
                .collect();
            let docs = saved.iter().flat_map(|s| s.documents());
            let mut left: Vec<(Name, Declaration)> = docs
                .filter(|d| d.namespace.as_str() == ns)
                .flat_map(|d| {
                    (d.types.iter().map(|t| Declaration::Type(t.clone())))
                        .chain(d.traits.iter().map(|t| Declaration::Trait(t.clone())))
                        .chain(d.functions.iter().map(|f| Declaration::Function(f.clone())))
                        .chain(d.workflows.iter().map(|w| Declaration::Workflow(w.clone())))
                        .map(|x| (d.namespace.clone(), x))
                })
                .collect();
            for (n, d) in aside.iter().filter(|(n, _)| n.as_str() == ns) {
                if !left.iter().any(|(_, l)| l.name() == d.name()) {
                    left.push((n.clone(), d.clone()));
                }
            }
            for (n, d) in left {
                if d.name().is_some_and(|name| !declared.contains(name)) {
                    state.put_unchecked(&n, d);
                }
            }
        }
    }

    /// Restores the state the most recent save holds, which `token` names.
    pub fn restore(&self, token: SaveToken) -> Result<(), RegistryError> {
        let mut state = self.state();
        match state.saved.last() {
            Some(s) if s.token == token.0 => {}
            _ => return Err(RegistryError::Unbalanced),
        }
        let s = state.saved.pop().expect("checked above");
        let changed = !Arc::ptr_eq(&s.documents, state.snapshot.document_set());
        state.snapshot = Arc::new(Snapshot::new(s.documents));
        state.owners = s.owners;
        state.aside = s.aside;
        if changed {
            state.bump_generation();
        }
        Ok(())
    }

    /// Discards the state the most recent save holds, which `token` names.
    pub fn release(&self, token: SaveToken) -> Result<(), RegistryError> {
        let mut state = self.state();
        match state.saved.last() {
            Some(s) if s.token == token.0 => {
                state.saved.pop();
                Ok(())
            }
            _ => Err(RegistryError::Unbalanced),
        }
    }
}

/// The required-field problems of the registered impls that `which`
/// selects, each at its namespace's impl path: a declaration that changes a
/// struct or a trait leaves no impl whose struct lacks a required field.
fn required_field_problems(docs: &DocumentSet, which: impl Fn(&ImplDef) -> bool) -> Vec<DeclError> {
    let mut out = Vec::new();
    for doc in docs.documents() {
        for (i, imp) in doc.impls.iter().enumerate() {
            if which(imp) {
                out.extend(crate::ir::dispatch::check_required(
                    docs,
                    imp,
                    &format!("{}/impls/{i}", doc.namespace),
                ));
            }
        }
    }
    out
}
