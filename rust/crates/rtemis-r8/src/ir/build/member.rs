//! The named list that holds the members of a declaration, such as the
//! methods of a trait, as a host observes it.
//! spec: R8/class-system#declaring-types-in-r

use super::refusal::refused;
use crate::diagnostic::messages::declaration::{
    MembersNamedTwice, MembersNotList, MembersOwner, MembersUnnamed,
};
use crate::ir::check::DeclError;

/// The argument that holds a declaration's members.
#[derive(Debug, Clone, PartialEq)]
pub enum Members<T> {
    /// An object that is no list.
    NotList,
    /// A list: each member with its name, `None` for a member without one.
    List(Vec<(Option<String>, T)>),
}

impl<T> Members<T> {
    /// The names given, in order.
    pub(super) fn names(&self) -> impl Iterator<Item = &str> {
        let given = match self {
            Members::NotList => &[],
            Members::List(m) => &m[..],
        };
        given.iter().filter_map(|(n, _)| n.as_deref())
    }

    /// The members by name, of the argument `what` of a declaration of the
    /// kind `owner_kind`, named `owner` where it has a name, or the refusal of
    /// an object that is no list, of a name given twice, and, at its position,
    /// of a member without a name.
    pub(super) fn named(
        self,
        what: &str,
        owner_kind: MembersOwner,
        owner: Option<&str>,
    ) -> Result<Vec<(String, T)>, DeclError> {
        let path = format!("/{what}");
        let what = what.to_string();
        let owner = owner.map(str::to_string);
        let Members::List(given) = self else {
            let m = MembersNotList {
                what,
                owner,
                owner_kind,
            };
            return Err(refused(path, m));
        };
        let mut members: Vec<(String, T)> = Vec::with_capacity(given.len());
        let mut dup: Vec<String> = Vec::new();
        for (i, (name, member)) in given.into_iter().enumerate() {
            let Some(name) = name.filter(|n| !n.is_empty()) else {
                let m = MembersUnnamed {
                    what,
                    owner,
                    owner_kind,
                };
                return Err(refused(format!("{path}/{i}"), m));
            };
            if members.iter().any(|(n, _)| *n == name) && !dup.contains(&name) {
                dup.push(name.clone());
            }
            members.push((name, member));
        }
        if !dup.is_empty() {
            let m = MembersNamedTwice {
                what,
                owner,
                owner_kind,
                dup,
            };
            return Err(refused(path, m));
        }
        Ok(members)
    }
}
