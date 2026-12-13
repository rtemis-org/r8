//! The messages of R's packaging: a package's `DESCRIPTION` and namespace,
//! its `.onLoad()`, its roxygen, the functions whose bodies are in Rust, and
//! the R declarations that `r8document_rust()` renders from compiled exports.
//! R raises each of them, and each names R's files and hooks in R's words.
//!
//! spec: R8/cleanup#typed-messages

use super::{Fact, FactError, FactProblem, FactSource, GivenName, messages};
use crate::diagnostic::call::{call, function_literal, short_name};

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

    /// A declaration holds members that the R declaration calls, which
    /// `r8document_rust()` renders, do not take.
    MembersNotRenderable = "members_not_renderable" {
        /// The qualified name of the declaration, where the members are its
        /// own.
        declaration: Option<String>,
        /// The field's name, where the members are a field's.
        field: Option<String>,
        /// The members present.
        present: Vec<String>,
    }
    |m, s| {
        let what = match (&m.field, &m.declaration) {
            (Some(f), _) => format!("The field `{f}`"),
            (None, d) => format!("`{}`", d.as_deref().unwrap_or_default()),
        };
        format!(
            "{what} declares `{}`, which the R declaration calls do not take.",
            m.present.join("`, `")
        )
    };

    /// A package's functions whose bodies are in Rust differ from its
    /// compiled exports. The facts `functions`, `kinds`, and `signatures` hold
    /// one element for each difference, in their order; `differences` holds
    /// the differences of the signatures of the kind `differs`, each beside
    /// its function in `difference_functions`.
    FunctionSignaturesDiffer = "function_signatures_differ" {
        /// The package.
        pkg: String,
        /// The qualified name of each function.
        functions: Vec<String>,
        /// How each function differs.
        kinds: Vec<SignatureDifference>,
        /// The Rust signature of each function, `""` where it has none.
        signatures: Vec<String>,
        /// Each difference of a signature.
        differences: Vec<String>,
        /// The qualified name of the function of each difference.
        difference_functions: Vec<String>,
    }
    |m, s| {
        let rust = s.function("R8::rust");
        let lines: Vec<String> = m
            .functions
            .iter()
            .zip(&m.kinds)
            .zip(&m.signatures)
            .map(|((q, kind), signature)| {
                let line = match kind {
                    SignatureDifference::ExportMissing => format!(
                        "`{q}()` has the body {rust}, and the package's Rust code exports no function `{}`; `#[r8::function]` marks it, and `functions` of `r8::exports!` lists it.",
                        short_name(q)
                    ),
                    SignatureDifference::BodyInR => format!(
                        "`{q}()` has a body in R, and the package's Rust code exports a body of it; the body of a function whose body is in Rust is {rust}."
                    ),
                    SignatureDifference::Undeclared => format!(
                        "The package's Rust code exports the function `{}`, which no {} of the package declares.",
                        short_name(q),
                        s.function("R8::new_function")
                    ),
                    SignatureDifference::Differs => {
                        let found: Vec<&str> = m
                            .differences
                            .iter()
                            .zip(&m.difference_functions)
                            .filter(|(_, f)| *f == q)
                            .map(|(d, _)| d.as_str())
                            .collect();
                        format!("`{q}()` in Rust: {}.", found.join("; "))
                    }
                };
                let signature = if signature.is_empty() {
                    String::new()
                } else {
                    let indented: Vec<String> =
                        signature.lines().map(|l| format!("    {l}")).collect();
                    format!(
                        " Its Rust signature, from {}:\n{}",
                        s.function("R8::rust_signature"),
                        indented.join("\n")
                    )
                };
                format!("- {line}{signature}")
            })
            .collect();
        format!(
            "The functions of package '{}' whose bodies are in Rust do not match its compiled exports:\n{}\nThe Rust function or the declaration in R changes.",
            m.pkg,
            lines.join("\n")
        )
    };
}

/// How a function whose body is in Rust differs from a package's compiled
/// exports, an element of the fact `kinds` of `function_signatures_differ`,
/// as the host gives it: `"export_missing"`, `"body_in_r"`, `"undeclared"`, or
/// `"differs"`.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum SignatureDifference {
    /// The function has the body `rust()`, and the exports hold no function
    /// of its name.
    ExportMissing,
    /// The function has a body in R, and the exports hold a body of it.
    BodyInR,
    /// The exports hold a function that no declaration of the package
    /// declares.
    Undeclared,
    /// The function's signature differs from its export's.
    Differs,
}

impl Fact for Vec<SignatureDifference> {
    fn read(src: &dyn FactSource, name: &str) -> Result<Self, FactError> {
        src.strings(name)?
            .iter()
            .map(|k| match k.as_str() {
                "export_missing" => Ok(SignatureDifference::ExportMissing),
                "body_in_r" => Ok(SignatureDifference::BodyInR),
                "undeclared" => Ok(SignatureDifference::Undeclared),
                "differs" => Ok(SignatureDifference::Differs),
                _ => Err(FactError::new(src.key(), name, FactProblem::Unknown)),
            })
            .collect()
    }
}
