//! The messages of R's packaging: a package's `DESCRIPTION` and namespace,
//! its `.onLoad()`, its roxygen, the functions whose bodies are in Rust, and
//! the R declarations that `r8document_rust()` renders from compiled exports.
//! R raises each of them, and each names R's files and hooks in R's words.
//!
//! spec: R8/cleanup#typed-messages

use super::{GivenName, messages};
use crate::diagnostic::call::{call, function_literal};

messages! {
    /// A declaration names a type of a namespace that no package of the
    /// package's Imports owns.
    NamespaceNotImported = "namespace_not_imported" {
        /// The qualified name.
        q: String,
        /// Its namespace.
        ns: String,
    }
    |m, s| format!(
        "`{}` belongs to the namespace `{}`, which no package of the Imports of the package's DESCRIPTION owns; the package that declares it is listed in Imports.",
        m.q, m.ns
    );

    /// The package that owns a namespace exports no object of a type or
    /// trait of it.
    ImportObjectMissing = "import_object_missing" {
        /// The package that owns the namespace.
        owner: String,
        /// The namespace.
        ns: String,
        /// The qualified name.
        q: String,
    }
    |m, s| format!(
        "Package '{}' owns the namespace `{}` and exports no type or trait object of `{}`.",
        m.owner, m.ns, m.q
    );

    /// A package's namespace is not an R8 name.
    NamespaceInvalid = "namespace_invalid" {
        /// The package.
        pkg: String,
        /// The namespace, as text.
        ns: String,
        /// The namespace, as given.
        given: GivenName = "ns",
    }
    |m, s| format!(
        "Package '{}' declares R8 types; its namespace `{}` is not an R8 name{}. Set `Config/R8/namespace` in its DESCRIPTION.",
        m.pkg,
        m.ns,
        m.given.why_not()
    );

    /// The option `r8.namespace` is not an R8 name.
    NamespaceOptionInvalid = "namespace_option_invalid" {
        /// The option's value, as text.
        ns: String,
        /// The option's value, as given.
        given: GivenName = "ns",
    }
    |m, s| format!(
        "The option `r8.namespace` is not an R8 name: `{}`{}.",
        m.ns,
        m.given.why_not()
    );

    /// A parameter has its description in its declaration and in a roxygen
    /// tag `@param`.
    ParamDescribedTwice = "param_described_twice" {
        /// The file of the roxygen block.
        file: String = "fact",
        /// The line of the roxygen block.
        line: i64 = "fact_2",
        /// The parameter's name.
        n: String,
        /// The parameter's description in its declaration.
        descriptions: String,
        /// The parameter's description in `@param`.
        tag: String = "fact_3",
    }
    |m, s| format!(
        "{}:{}: parameter `{}` has its description in its declaration, \"{}\", and in @param, \"{}\"; a described parameter takes no @param.",
        m.file, m.line, m.n, m.descriptions, m.tag
    );

    /// `r8register()` is called outside a package's `.onLoad()`.
    RegisterOutsideOnload = "register_outside_onload" {}
    |m, s| format!(
        "{} is called from a package's .onLoad().",
        s.function("R8::register")
    );

    /// A function whose body is `rust()` is declared outside a package.
    RustBodyOutsidePackage = "rust_body_outside_package" {
        /// The function's qualified name, written as it is.
        qname: String,
    }
    |m, s| format!(
        "A function whose body is {} is declared in a package, whose Rust code holds the body; `{}()` is declared outside a package.",
        s.function("R8::rust"),
        m.qname
    );

    /// `rust()` is called outside the body of a function.
    RustOutsideFunction = "rust_outside_function" {}
    |m, s| format!(
        "{} is the body of a function given to {} in a package, whose Rust code holds the function's body; called by itself, it computes nothing.",
        s.function("R8::rust"),
        s.function("R8::new_function")
    );

    /// A field type of the compiled exports has no R declaration call.
    FieldTypeNotRenderable = "field_type_not_renderable" {
        /// The kind of the field type.
        kind: String,
    }
    |m, s| format!("The field type `{}` has no R declaration call.", m.kind);

    /// The R declarations rendered from the compiled exports differ from
    /// those exports.
    RenderedDeclarationsDiffer = "rendered_declarations_differ" {
        /// The qualified names of the declarations that differ.
        bad: Vec<String>,
    }
    |m, s| format!(
        "The rendered R declarations of `{}` differ from the declarations in the compiled exports; R8 has no R rendering for some part of them.",
        m.bad.join("`, `")
    );

    /// A struct type of the compiled exports changes an inherited field
    /// beyond its default, which an R declaration does not.
    InheritedFieldChanged = "inherited_field_changed" {
        /// The type's namespace.
        ns: String,
        /// The type's name.
        name: String,
        /// The members of the field that change.
        changed: Vec<String>,
        /// The field's name.
        field: String,
    }
    |m, s| format!(
        "`{}::{}` changes `{}` of the inherited field `{}`; an R declaration changes an inherited field's default only.",
        m.ns,
        m.name,
        m.changed.join("` and `"),
        m.field
    );

    /// `r8document_rust()` runs in a session that has the package loaded.
    PackageLoaded = "package_loaded" {
        /// The package.
        pkg: String,
    }
    |m, s| format!(
        "{} runs in an R session without '{}' loaded: Rscript -e \"R8::r8document_rust()\".",
        s.function("R8::document_rust"),
        m.pkg
    );

    /// The package's shared object is not compiled.
    SharedObjectMissing = "shared_object_missing" {
        /// The shared object's path.
        so: String,
        /// The package.
        pkg: String,
    }
    |m, s| format!(
        "The shared object {} of '{}' is compiled first: pkgbuild::compile_dll().",
        m.so, m.pkg
    );

    /// The package registers no R8 exports for C.
    ExportsUnregistered = "exports_unregistered" {
        /// The package.
        pkg: String,
    }
    |m, s| format!(
        "Package '{}' registers no R8 exports (R_RegisterCCallable(\"{}\", \"r8_exports\", ...)).",
        m.pkg, m.pkg
    );

    /// A generated file differs from the compiled exports' declarations.
    GeneratedFileStale = "generated_file_stale" {
        /// The file.
        file: String,
        /// The package.
        pkg: String,
    }
    |m, s| format!(
        "{} differs from the declarations in the compiled exports of '{}'; R8::r8document_rust() regenerates it.",
        m.file, m.pkg
    );

    /// `rust()` is a part of a function's body.
    RustBodyPartial = "rust_body_partial" {}
    |m, s| {
        let rust = s.function("R8::rust");
        format!(
            "{rust} is the whole body of a function whose body is in Rust, such as {}; R code around a Rust body is a function of its own that calls the function whose body is {rust}.",
            s.call(&function_literal(
                &[(
                    "x",
                    Some(call("R8::arg", &[("", call("R8::double", &[]))]))
                )],
                call("R8::rust", &[])
            ))
        )
    };
}
