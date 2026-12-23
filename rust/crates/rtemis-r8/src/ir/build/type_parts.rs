//! The checks of a call that declares a struct, an enum, or a table type,
//! over what its host observes of the call before it reads the members.
//! spec: R8/class-system#declaring-types-in-r

use super::function::NamespaceSpec;
use super::member::Members;
use super::refusal::{ArgumentRefusal, refused};
use crate::diagnostic::messages::GivenName;
use crate::diagnostic::messages::declaration::{
    DefaultsWithoutExtends, ExtendsInvalid, MembersOwner, StorageDiffers, TableTypeNameMissing,
    TypeNameInvalid, VariantsUnnamed,
};
use crate::ir::check::DeclError;
use crate::name::{Name, QualifiedName};

/// What a call declares.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum TypeCall {
    /// A struct, of fields.
    Struct,
    /// An enum, of variants.
    Enum,
    /// A table type, of columns.
    Table,
}

impl TypeCall {
    /// The argument that holds the members.
    fn members(self) -> &'static str {
        match self {
            TypeCall::Struct => "fields",
            TypeCall::Enum => "variants",
            TypeCall::Table => "columns",
        }
    }

    /// The name of a type of the kind, for the refusal of another name.
    fn example(self) -> &'static str {
        match self {
            TypeCall::Struct => "Svm",
            TypeCall::Enum => "Kernel",
            TypeCall::Table => "Vitals",
        }
    }
}

/// The name that a call gives the type it declares.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum TypeName<'a> {
    /// One string.
    Text(&'a str),
    /// A list, as the columns of a table type without a name are.
    List,
    /// Another object.
    Other,
}

/// The object that a struct extends.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum ParentSpec {
    /// A struct type.
    Struct {
        /// The struct's qualified name.
        name: String,
        /// Whether compiled code stores its values.
        rust_stored: bool,
    },
    /// Another object.
    Other,
}

/// `(call, name, namespace) -> qualified name`: the name of the type that a
/// call declares, or its refusal: a list given as the name of a table type, a
/// text that is no name, and a namespace that the code does not declare into.
/// A host checks these before it evaluates the members, whose types a refused
/// declaration leaves unregistered.
/// spec: R8/class-system#declaring-types-in-r
pub fn check_type_name(
    call: TypeCall,
    name: TypeName<'_>,
    namespace: &NamespaceSpec,
) -> Result<QualifiedName, DeclError> {
    let refuse = |m: ArgumentRefusal| Err(refused("/name", m));
    let given = match name {
        TypeName::List if call == TypeCall::Table => {
            return refuse(TableTypeNameMissing {}.into());
        }
        TypeName::Text(n) => Some(n),
        TypeName::List | TypeName::Other => None,
    };
    let Some(Ok(name)) = given.map(Name::new) else {
        let name = GivenName(given.map(str::to_string));
        let example = call.example().to_string();
        return refuse(TypeNameInvalid { name, example }.into());
    };
    let namespace = namespace.check()?;
    Ok(QualifiedName { namespace, name })
}

/// `(call, name, members) -> nothing, or refusal`: the check of the names of the
/// members of the type `name`: a named list, whose names are distinct, and at
/// least one variant for an enum.
/// spec: R8/class-system#declaring-types-in-r
pub fn check_type_members<T>(
    call: TypeCall,
    name: &str,
    members: Members<T>,
) -> Result<(), DeclError> {
    let given = named(call.members(), name, members)?;
    if call == TypeCall::Enum && given == 0 {
        return Err(refused("/variants", VariantsUnnamed {}));
    }
    Ok(())
}

/// `members -> nothing, or refusal`: the check of the names of the fields of a
/// variant, which has no name before its enum is declared.
/// spec: R8/class-system#declaring-types-in-r
pub fn check_variant_fields<T>(fields: Members<T>) -> Result<(), DeclError> {
    (fields.named("fields", MembersOwner::Variant, None))
        .map(|_| ())
        .map_err(|m| refused("/fields", m))
}

/// `(name, storage, parent, defaults) -> nothing, or refusal`: the check of what
/// the struct `name` takes of a parent: `defaults` is a named list, which only
/// a struct with a parent gives, and the parent is a struct whose values are
/// stored as those of the struct are, in compiled code where `rust_stored`.
/// spec: R8/class-system#inheritance
pub fn check_parent<T>(
    name: &str,
    rust_stored: bool,
    parent: Option<&ParentSpec>,
    defaults: Members<T>,
) -> Result<(), DeclError> {
    let given = named("defaults", name, defaults)?;
    let name = name.to_string();
    match parent {
        None if given > 0 => Err(refused("/defaults", DefaultsWithoutExtends { name })),
        None => Ok(()),
        Some(ParentSpec::Other) => Err(refused("/extends", ExtendsInvalid { name })),
        Some(ParentSpec::Struct {
            name: parent,
            rust_stored: parent_rust,
        }) if *parent_rust != rust_stored => Err(refused(
            "/extends",
            StorageDiffers {
                name,
                parent: parent.clone(),
                parent_rust: *parent_rust,
            },
        )),
        Some(ParentSpec::Struct { .. }) => Ok(()),
    }
}

/// The count of the members `members` of the argument `what` of the type
/// `name`, or the refusal of their names.
fn named<T>(what: &str, name: &str, members: Members<T>) -> Result<usize, DeclError> {
    (members.named(what, MembersOwner::Named, Some(name)))
        .map(|m| m.len())
        .map_err(|m| refused(format!("/{what}"), m))
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::problem::RSyntax;

    fn namespace(name: &str) -> NamespaceSpec {
        NamespaceSpec {
            name: Some(name.to_string()),
            text: name.to_string(),
            package: None,
            owner: None,
        }
    }

    fn list(names: &[&str]) -> Members<()> {
        Members::List(names.iter().map(|n| (Some(n.to_string()), ())).collect())
    }

    fn code<T: std::fmt::Debug>(r: Result<T, DeclError>) -> (&'static str, String) {
        let e = r.expect_err("a refusal");
        (e.code, e.path)
    }

    #[test]
    fn a_type_name_is_checked_before_its_namespace() {
        let q = check_type_name(TypeCall::Enum, TypeName::Text("Kernel"), &namespace("demo"));
        assert_eq!(q.expect("a name").to_string(), "demo::Kernel");
        for (call, example) in [
            (TypeCall::Struct, "\"Svm\""),
            (TypeCall::Enum, "\"Kernel\""),
            (TypeCall::Table, "\"Vitals\""),
        ] {
            for name in [TypeName::Text("a b"), TypeName::Text(""), TypeName::Other] {
                let e = check_type_name(call, name, &namespace("a b")).expect_err("no name");
                assert_eq!((e.code, e.path.as_str()), ("type_name_invalid", "/name"));
                assert!(e.message_in(&RSyntax).contains(example), "{e}");
            }
        }
        let listed = |call| code(check_type_name(call, TypeName::List, &namespace("demo"))).0;
        assert_eq!(listed(TypeCall::Table), "table_type_name_missing");
        assert_eq!(listed(TypeCall::Struct), "type_name_invalid");
        let e = check_type_name(TypeCall::Struct, TypeName::Text("S"), &namespace("a b"));
        assert_eq!(code(e).0, "namespace_option_invalid");
    }

    #[test]
    fn the_members_of_a_type_are_a_named_list_of_distinct_names() {
        for (call, what) in [
            (TypeCall::Struct, "/fields"),
            (TypeCall::Enum, "/variants"),
            (TypeCall::Table, "/columns"),
        ] {
            let check = |m| check_type_members(call, "T", m);
            assert_eq!(check(list(&["a", "b"])), Ok(()));
            for (members, refusal) in [
                (Members::NotList, "members_not_list"),
                (list(&["a", ""]), "members_unnamed"),
                (list(&["a", "b", "a"]), "members_named_twice"),
            ] {
                assert_eq!(code(check(members)), (refusal, what.to_string()));
            }
        }
        assert_eq!(check_type_members(TypeCall::Struct, "T", list(&[])), Ok(()));
        assert_eq!(check_type_members(TypeCall::Table, "T", list(&[])), Ok(()));
        let none = code(check_type_members(TypeCall::Enum, "T", list(&[])));
        assert_eq!(none, ("variants_unnamed", "/variants".to_string()));
        assert_eq!(check_variant_fields(list(&["a"])), Ok(()));
        let e = check_variant_fields(list(&[""])).expect_err("no name");
        assert_eq!((e.code, e.path.as_str()), ("members_unnamed", "/fields"));
        assert!(e.message_in(&RSyntax).contains("a variant"), "{e}");
    }

    #[test]
    fn a_parent_is_a_struct_stored_as_its_child() {
        let parent = |rust_stored| ParentSpec::Struct {
            name: "demo::P".to_string(),
            rust_stored,
        };
        let check = |stored, parent: Option<&ParentSpec>, defaults: &[&str]| {
            check_parent("T", stored, parent, list(defaults))
        };
        for stored in [false, true] {
            assert_eq!(check(stored, None, &[]), Ok(()));
            assert_eq!(check(stored, Some(&parent(stored)), &["a"]), Ok(()));
            assert_eq!(
                code(check(stored, Some(&parent(!stored)), &[])),
                ("storage_differs", "/extends".to_string())
            );
        }
        for (parent, defaults, refusal, path) in [
            (None, &["a"][..], "defaults_without_extends", "/defaults"),
            (Some(&ParentSpec::Other), &[], "extends_invalid", "/extends"),
            (
                Some(&ParentSpec::Other),
                &["a", "a"],
                "members_named_twice",
                "/defaults",
            ),
        ] {
            assert_eq!(
                code(check(false, parent, defaults)),
                (refusal, path.to_string())
            );
        }
    }
}
