//! The identity of an impl: its trait and every type that it names, and the
//! text under which a host stores the impl's functions.
//! spec: R8/class-system#multiple-dispatch

use super::decl::{BaseElement, BaseShape, ClassSystem, ImplDef, TypeRef};
use crate::name::QualifiedName;

/// What names an impl: its trait, its target, and all its type arguments,
/// the source of `From(source)` included. Two impls are one exactly when
/// [`super::dispatch::same_tuple`] holds, and the registry holds one impl for each key.
///
/// A host stores the functions of an impl under [`ImplKey::text`] and the
/// name of the method. The text holds in every session, so a running
/// function carries it to a worker, whose own declarations read it.
#[derive(Debug, Clone, PartialEq)]
pub struct ImplKey {
    /// The implemented trait.
    pub r#trait: QualifiedName,
    /// The type of the first dispatched position.
    pub target: TypeRef,
    /// The types of the other dispatched positions, then of the trait's type
    /// parameters.
    pub type_args: Vec<TypeRef>,
}

impl From<&ImplDef> for ImplKey {
    fn from(i: &ImplDef) -> Self {
        ImplKey {
            r#trait: i.r#trait.clone(),
            target: i.target.clone(),
            type_args: i.type_args.clone(),
        }
    }
}

impl ImplKey {
    /// Whether `i` is the impl that the key names.
    pub fn names(&self, i: &ImplDef) -> bool {
        self.r#trait == i.r#trait && self.target == i.target && self.type_args == i.type_args
    }

    /// The types that the impl names: its target, then its type arguments.
    pub fn types(&self) -> impl Iterator<Item = &TypeRef> {
        std::iter::once(&self.target).chain(&self.type_args)
    }

    /// The key as text: the trait, then each type, a letter for its kind and
    /// its strings. Each string follows its length in bytes and a colon, so
    /// two keys have one text only where they are equal, whatever characters
    /// a class's name holds.
    pub fn text(&self) -> String {
        let mut out = String::new();
        put(&mut out, &self.r#trait.to_string());
        for t in self.types() {
            match t {
                TypeRef::Named { name } => {
                    out.push('n');
                    put(&mut out, &name.to_string());
                }
                TypeRef::HostClass {
                    host,
                    package,
                    class,
                    system,
                } => {
                    out.push('h');
                    for s in [host, package, class, system.name()] {
                        put(&mut out, s);
                    }
                }
                TypeRef::Base { shape, element } => {
                    out.push('b');
                    put(&mut out, shape.name());
                    put(&mut out, element.map_or("", BaseElement::name));
                }
                TypeRef::Any => out.push('a'),
            }
        }
        out
    }

    /// The key that `text`, which a host held, states; an error that words
    /// another text.
    pub fn parse(text: &str) -> Result<ImplKey, String> {
        ImplKey::from_text(text).ok_or_else(|| format!("`{text}` is not the key of an impl"))
    }

    /// The key that `text` states, as [`ImplKey::text`] writes it; `None`
    /// for another text.
    pub fn from_text(text: &str) -> Option<ImplKey> {
        let mut rest = text;
        let r#trait = QualifiedName::parse(take(&mut rest)?).ok()?;
        let mut types = Vec::new();
        while let Some(kind) = rest.chars().next() {
            rest = &rest[kind.len_utf8()..];
            types.push(match kind {
                'n' => TypeRef::Named {
                    name: QualifiedName::parse(take(&mut rest)?).ok()?,
                },
                'h' => TypeRef::HostClass {
                    host: take(&mut rest)?.to_string(),
                    package: take(&mut rest)?.to_string(),
                    class: take(&mut rest)?.to_string(),
                    system: ClassSystem::from_name(take(&mut rest)?)?,
                },
                'b' => TypeRef::Base {
                    shape: BaseShape::from_name(take(&mut rest)?)?,
                    element: match take(&mut rest)? {
                        "" => None,
                        e => Some(BaseElement::from_name(e)?),
                    },
                },
                'a' => TypeRef::Any,
                _ => return None,
            });
        }
        let mut types = types.into_iter();
        Some(ImplKey {
            r#trait,
            target: types.next()?,
            type_args: types.collect(),
        })
    }
}

/// Writes `s` after its length in bytes and a colon.
fn put(out: &mut String, s: &str) {
    out.push_str(&s.len().to_string());
    out.push(':');
    out.push_str(s);
}

/// The string that starts `rest`, as [`put`] writes it, which `rest` then
/// follows.
fn take<'a>(rest: &mut &'a str) -> Option<&'a str> {
    let (len, after) = rest.split_once(':')?;
    let n: usize = len.parse().ok()?;
    // `parse()` admits `+3` and `03`, which `put()` never writes.
    if n.to_string() != len {
        return None;
    }
    let s = after.get(..n)?;
    *rest = &after[n..];
    Some(s)
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::ir::dispatch::same_tuple;

    fn class(package: &str, class: &str, system: ClassSystem) -> TypeRef {
        TypeRef::HostClass {
            host: "r".into(),
            package: package.into(),
            class: class.into(),
            system,
        }
    }

    fn key(types: Vec<TypeRef>) -> ImplKey {
        let mut types = types.into_iter();
        ImplKey {
            r#trait: QualifiedName::parse("core::Combine").unwrap(),
            target: types.next().unwrap(),
            type_args: types.collect(),
        }
    }

    #[test]
    fn a_text_states_one_key_and_reads_back() {
        let named = |s: &str| TypeRef::Named {
            name: QualifiedName::parse(s).unwrap(),
        };
        let base = |shape, element| TypeRef::Base { shape, element };
        let keys = [
            key(vec![named("core::A")]),
            key(vec![named("core::A"), TypeRef::Any]),
            key(vec![TypeRef::Any, named("core::A")]),
            // A class whose name is the display of another kind of type.
            key(vec![class("", "core::A", ClassSystem::S7)]),
            key(vec![class("", "any", ClassSystem::S3)]),
            key(vec![class("", "matrix", ClassSystem::Implicit)]),
            key(vec![base(BaseShape::Matrix, None)]),
            key(vec![base(BaseShape::Matrix, Some(BaseElement::Double))]),
            // One name in two packages, and in two systems.
            key(vec![class("", "track", ClassSystem::S4)]),
            key(vec![class("p", "track", ClassSystem::S4)]),
            key(vec![class("q", "track", ClassSystem::S4)]),
            key(vec![class("p", "track", ClassSystem::S3)]),
            // Names that hold the marks of the text, and characters of
            // several bytes.
            key(vec![class("", "1:a", ClassSystem::S3), TypeRef::Any]),
            key(vec![class("", "1", ClassSystem::S3), TypeRef::Any]),
            key(vec![class("a,b", "|\u{e9}\u{4e2d}\"", ClassSystem::S3)]),
            key(vec![class("a", ",b|\u{e9}\u{4e2d}\"", ClassSystem::S3)]),
        ];
        for (i, k) in keys.iter().enumerate() {
            assert_eq!(ImplKey::from_text(&k.text()).as_ref(), Some(k));
            for other in &keys[i + 1..] {
                assert_ne!(k.text(), other.text());
            }
        }
        assert_eq!(keys[1].text(), "13:core::Combinen7:core::Aa");
    }

    #[test]
    fn another_text_states_no_key() {
        for text in [
            "",
            "core::Combine",
            "13:core::Combine",
            "13:core::Combinex",
            "13:core::Combinen9:core::A",
            "13:core::Combinen07:core::A",
            "13:core::Combinen+7:core::A",
            "13:core::Combineb6:matrix6:number",
            "13:core::Combineh1:r0:5:track2:S5",
            // A length that ends within a character.
            "13:core::Combineh1:r0:1:\u{e9}2:s3",
        ] {
            assert_eq!(ImplKey::from_text(text), None, "{text}");
            assert!(ImplKey::parse(text).is_err_and(|e| e.contains(text)));
        }
    }

    #[test]
    fn a_key_names_the_impl_it_is_of() {
        let i = ImplDef {
            r#trait: QualifiedName::parse("R8::From").unwrap(),
            type_args: vec![class("", "lm", ClassSystem::S3)],
            target: TypeRef::Any,
            tag_value: None,
            methods: Vec::new(),
        };
        let mut other = i.clone();
        other.type_args = vec![class("", "glm", ClassSystem::S3)];
        let k = ImplKey::from(&i);
        assert!(k.names(&i) && !k.names(&other));
        assert!(!same_tuple(&i, &other));
    }
}
