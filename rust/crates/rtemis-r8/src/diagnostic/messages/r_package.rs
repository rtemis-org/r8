//! The messages of R's packaging: a package's `DESCRIPTION` and namespace,
//! its `.onLoad()`, its roxygen, the functions whose bodies are in Rust, and
//! the R declarations that `r8document_rust()` renders from compiled exports.
//! R raises each of them, and each names R's files and hooks in R's words.

use super::super::one_line;
use super::{GivenName, Message, messages};
use crate::diagnostic::call::{call, function_literal, short_name, source, variable};
use crate::impl_signature::SignatureMismatch;
use crate::problem::{Syntax, and_list};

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
        /// The function's qualified name, which the message writes as the
        /// host calls it (`Syntax::function()`).
        qname: String,
    }
    |m, s| format!(
        "A function whose body is {} is declared in a package, whose Rust code holds the body; `{}` is declared outside a package.",
        s.function("R8::rust"),
        s.function(&m.qname)
    );

    /// `rust()` is called outside the body of a function.
    RustOutsideFunction = "rust_outside_function" {}
    |m, s| format!(
        "{} is the body of a function given to {} in a package, whose Rust code holds the function's body; called by itself, it computes nothing.",
        s.function("R8::rust"),
        s.function("R8::new_function")
    );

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

    /// A rule or a computed expression of the compiled exports holds a
    /// constant that R's source cannot spell ([`crate::ir::check_r_source`]).
    RuleConstantUnspellable = "rule_constant_unspellable" {
        /// The type's qualified name.
        q: String,
        /// The constant's JSON Pointer into the type's declaration.
        at: String,
        /// The constant in r8's rule text.
        constant: String,
        /// What R's source cannot spell of the constant.
        cause: String,
    }
    |m, s| format!(
        "R code cannot write the constant `{}`, {}, of the expression of `{}` at `{}`; R8 reads the declaration from r8's text and from its record.",
        m.constant, m.cause, m.q, m.at
    );

    /// A rule or a computed expression of the compiled exports holds a part
    /// that R's rule text reads back to no rule, so that R's source of the
    /// declaration is refused ([`crate::ir::check_r_source`],
    /// [`crate::rules::text::source_in`]).
    RuleNotWritable = "rule_not_writable" {
        /// The type's qualified name, where the refusal names the type.
        q: Option<String>,
        /// The part's JSON Pointer into the type's declaration, or into the
        /// expression where the refusal names no type.
        at: String,
        /// The part in prose ([`crate::rules::text::Unwritable::noun`]).
        part: String,
    }
    |m, s| match &m.q {
        Some(q) => format!(
            "R code cannot write the expression of `{q}` at `{}`, which holds {}; R8 reads the declaration from its record.",
            m.at, m.part
        ),
        None => format!(
            "R code cannot write a rule's expression that holds {}.",
            m.part
        ),
    };

    /// A default of a declaration that R's generator writes has no R source:
    /// no R literal, or a literal that R does not evaluate or that R8 reads
    /// back as another value ([`crate::ir::source::r::default_source`]).
    DefaultNotWritable = "default_not_writable" {
        /// The qualified name of the type or the function, where the caller
        /// names one.
        q: Option<String>,
        /// The name of the field or the parameter, where the caller names
        /// one.
        name: Option<String>,
        /// The default's type in its notation.
        ty: String,
        /// Why R code of the default does not serve, as a relative clause, where
        /// R has a literal of it
        /// ([`crate::ir::source::r::DefaultUnwritable::clause`]).
        clause: Option<String>,
    }
    |m, s| {
        let subject = match (&m.name, &m.q) {
            (Some(n), Some(q)) => format!("the default of `{n}` in `{q}`"),
            (Some(n), None) => format!("the default of `{n}`"),
            (None, Some(q)) => format!("a default in `{q}`"),
            (None, None) => "a default".to_string(),
        };
        format!(
            "R code cannot write {subject} ({}){}; R8 reads the declaration from its record.",
            m.ty,
            m.clause
                .as_ref()
                .map(|c| format!(", {c}"))
                .unwrap_or_default()
        )
    };

    /// An extension of a field of a declaration that R's generator writes has
    /// no R literal ([`crate::ir::source::r::field_source`]).
    ExtensionNotWritable = "extension_not_writable" {
        /// The qualified name of the type, where the caller names one.
        q: Option<String>,
        /// The name of the field, where the caller names one.
        name: Option<String>,
        /// The extension's key.
        key: String,
    }
    |m, s| {
        let subject = match (&m.name, &m.q) {
            (Some(n), Some(q)) => format!("the extension `{}` of `{n}` in `{q}`", m.key),
            (Some(n), None) => format!("the extension `{}` of `{n}`", m.key),
            (None, Some(q)) => format!("the extension `{}` in `{q}`", m.key),
            (None, None) => format!("the extension `{}`", m.key),
        };
        format!("R code cannot write {subject}; R8 reads the declaration from its record.")
    };

    /// The type of a file or of a directory, which no function of R declares.
    FileTypeNotWritable = "file_type_not_writable" {
        /// The type as a declaration writes it.
        ty: String,
    }
    |m, s| format!(
        "R has no type for a file or a directory, such as `{}` of this declaration; declare it as {}, and give the path.",
        m.ty,
        s.function("R8::character")
    );

    /// A table type of the compiled exports, which R's generator does not
    /// write ([`crate::ir::source::r::document_source`]).
    TableTypeNotWritable = "table_type_not_writable" {
        /// The qualified name of the table type.
        q: String,
    }
    |m, s| format!(
        "`{}` is a table type, which {} does not write; the R code of the package declares it with {}.",
        m.q,
        s.function("R8::r8document_rust"),
        s.function("R8::new_table_type")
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

    /// The body of a function given to `new_function()` dispatches itself: it
    /// calls `UseMethod()`, which returns to the function's caller and past
    /// the check of the result, or `standardGeneric()`, which runs in the body
    /// of its generic alone.
    FunctionBodyDispatches = "function_body_dispatches" {
        /// The function's qualified name.
        qname: String,
        /// The body calls `standardGeneric()`, and otherwise `UseMethod()`.
        s4: bool,
        /// The declaration has a `return_type`, whose check the result passes.
        return_type: bool,
        /// The declaration has `ensures`, whose check the result passes.
        ensures: bool,
        /// The package that exports the generic; none where the caller's code
        /// calls it by its name alone.
        package: Option<String>,
        /// The generic's name; none where the code reaches no function of it.
        generic: Option<String>,
        /// The parameters that the suggested function takes and passes.
        params: Vec<String>,
    }
    |m, s| {
        let (dispatcher, why) = if m.s4 {
            (
                "standardGeneric",
                "which runs in the body of its S4 generic alone".to_string(),
            )
        } else {
            let checks = checks_of_value(m.return_type, m.ensures);
            (
                "UseMethod",
                format!("which returns to the function's caller, past {checks}"),
            )
        };
        // The first parameter and `...` pass by position, the others by name.
        let example = m.generic.as_ref().map(|generic| {
            let parameters: Vec<_> = m.params.iter().map(|p| (p.as_str(), None)).collect();
            let arguments: Vec<String> = m
                .params
                .iter()
                .enumerate()
                .map(|(i, p)| match p.as_str() {
                    "..." => p.clone(),
                    p if i == 0 => s.call(&variable(p)),
                    p => format!("{0} = {0}", s.call(&variable(p))),
                })
                .collect();
            let package = m.package.as_ref().map_or(String::new(), |p| format!("{p}::"));
            let body = format!("{package}{generic}({})", arguments.join(", "));
            s.call(&function_literal(&parameters, source(&body)))
        });
        format!(
            "The body of `{}` calls {dispatcher}(), {why}; give a function that calls the generic{}.",
            s.function(&m.qname),
            example.map_or(String::new(), |e| format!(", such as {e}"))
        )
    };

    /// A function given to `new_function()` uses `return` where the check of its
    /// value does not see it: other than as the function of a call in the body, or
    /// in the default of a parameter.
    FunctionReturnUnchecked = "function_return_unchecked" {
        /// The function's qualified name.
        qname: String,
        /// The parameter whose default uses it; none for the body.
        param: Option<String>,
        /// The declaration has a `return_type`, whose check the result passes.
        return_type: bool,
        /// The declaration has `ensures`, whose check the result passes.
        ensures: bool,
    }
    |m, s| {
        let f = s.function(&m.qname);
        let checks = checks_of_value(m.return_type, m.ensures);
        match &m.param {
            Some(p) => format!(
                "The default of {} of `{f}` uses `return`, which ends the function past {checks}; give a default that is a value.",
                s.name(p)
            ),
            None => format!(
                "The body of `{f}` uses `return` other than in a call return(value), so a value can leave the function past {checks}; write return(value) in the body.",
            ),
        }
    };

    /// A declaration holds members that the R declaration calls, which
    /// `r8document_rust()` renders, do not take.
    MembersNotRenderable = "members_not_renderable" {
        /// The qualified name of the declaration, where the members are its
        /// own.
        declaration: Option<String>,
        /// The field's name, where the members are a field's.
        field: Option<String>,
        /// The method's name, where the members are a method's or one of its
        /// parameters'.
        method: Option<String>,
        /// The parameter's name, where the members are a parameter's of
        /// `method`.
        param: Option<String>,
        /// The members present.
        present: Vec<String>,
    }
    |m, s| {
        let d = m.declaration.as_deref().unwrap_or_default();
        let what = match (&m.field, &m.method, &m.param) {
            (Some(f), _, _) => format!("The field `{f}`"),
            (None, Some(me), Some(p)) => {
                format!("The parameter `{p}` of `{me}` of `{d}`")
            }
            (None, Some(me), None) => format!("The method `{me}` of `{d}`"),
            (None, None, _) => format!("`{d}`"),
        };
        format!(
            "{what} declares `{}`, which the R declaration calls do not take.",
            m.present.join("`, `")
        )
    };

    /// The load of a package leaves stale the types of other packages that
    /// were declared over another version of one of its types.
    /// The facts `stale` and `owners` hold one element for each stale type.
    PackageLeavesStale = "warn_package_leaves_stale" {
        /// The package.
        pkg: String,
        /// The qualified name of each stale type.
        stale: Vec<String>,
        /// The package that declares each stale type, `""` for one declared
        /// in the console.
        owners: Vec<String>,
    }
    same_lengths(stale, owners)
    |m, s| {
        let listed: Vec<String> = m
            .stale
            .iter()
            .zip(&m.owners)
            .map(|(t, o)| match o.as_str() {
                "" => format!("`{t}` (the console)"),
                o => format!("`{t}` (package '{o}')"),
            })
            .collect();
        let one = m.stale.len() == 1;
        let mut owners: Vec<String> = Vec::new();
        for o in m.owners.iter().filter(|o| !o.is_empty()) {
            let o = format!("'{o}'");
            if !owners.contains(&o) {
                owners.push(o);
            }
        }
        let console: Vec<String> = (m.stale.iter().zip(&m.owners))
            .filter(|(_, o)| o.is_empty())
            .map(|(t, _)| format!("`{t}`"))
            .collect();
        let mut out = format!(
            "{} {} out of date, since the package '{}' was loaded with another version of a type that {}.",
            and_list(&listed),
            if one { "is" } else { "are" },
            m.pkg,
            if one { "it extends" } else { "they extend" }
        );
        if !owners.is_empty() {
            let (noun, them) = if owners.len() == 1 {
                ("package", "it")
            } else {
                ("packages", "them")
            };
            out.push_str(&format!(
                " Load the {noun} {} again, or reinstall {them}.",
                and_list(&owners)
            ));
        }
        if !console.is_empty() {
            out.push_str(&format!(" Declare {} again.", and_list(&console)));
        }
        out
    };

    /// A package's compiled code reads values of types whose registered
    /// declarations refine the ones it was compiled against. The facts
    /// `types`, `owners`, `owner_versions`, and `change_counts` hold one
    /// element for each type; `changes` holds the differences in the types'
    /// order, and `change_counts` the number of each type's.
    CompiledAgainst = "warn_compiled_against" {
        /// The package.
        pkg: String,
        /// Its version.
        version: String,
        /// The qualified name of each type.
        types: Vec<String>,
        /// The package that declares each type, `""` where none is loaded.
        owners: Vec<String>,
        /// The version of each of `owners`, `""` where it is `""`.
        owner_versions: Vec<String>,
        /// The differences.
        changes: Vec<String>,
        /// The number of differences of each type.
        change_counts: Vec<usize>,
    }
    same_lengths(types, owners, owner_versions, change_counts)
    same_count(changes by change_counts)
    |m, s| {
        let mut said = m.changes.iter();
        let lines: Vec<String> = m
            .types
            .iter()
            .zip(&m.owners)
            .zip(&m.owner_versions)
            .zip(&m.change_counts)
            .map(|(((t, o), v), &n)| {
                let of: Vec<String> = said.by_ref().take(n).cloned().collect();
                let owner = match o.as_str() {
                    "" => "another package".to_string(),
                    o => format!("'{o}' {v}"),
                };
                format!("{}\n{}", one_line(format!("`{t}` of {owner}")), items(&of))
            })
            .collect();
        let mut named: Vec<&String> = Vec::new();
        for o in m.owners.iter().filter(|o| !o.is_empty()) {
            if !named.contains(&o) {
                named.push(o);
            }
        }
        let named: Vec<String> = named.iter().map(|o| one_line(format!("'{o}'"))).collect();
        let pkg = one_line(m.pkg.clone());
        format!(
            "Package '{}' {} was compiled against another declaration of {}\nIts compiled methods that read {} raise an error. Install versions of '{}' and of {} that were built for each other.",
            pkg,
            one_line(m.version.clone()),
            lines.join("\n"),
            if m.types.len() == 1 {
                "a value of it"
            } else {
                "a value of these types"
            },
            pkg,
            if named.is_empty() {
                "''".to_string()
            } else {
                named.join(" and ")
            }
        )
    };

    /// A package implements a trait that is not registered.
    ImplTraitUnregistered = "impl_trait_unregistered" {
        /// The package that implements the trait, where one does.
        pkg: Option<String>,
        /// The trait's qualified name.
        name: String,
        /// The loaded package that owns the trait's namespace, where one does.
        owner: Option<String>,
        /// The version of `owner`.
        version: Option<String>,
        /// The installed packages that declare the namespace; the message
        /// names the first.
        providers: Vec<String>,
        /// Those of `providers` that export the trait by its name.
        exporting: Vec<String>,
    }
    |m, s| {
        let namespace = m.name.split_once("::").map_or("", |(ns, _)| ns);
        let why = match (&m.owner, m.providers.first()) {
            (Some(owner), _) => format!(
                "package '{owner}' {} is loaded and declares no such trait.",
                m.version.as_deref().unwrap_or_default()
            ),
            (None, Some(provider)) => format!(
                "package '{provider}' declares the namespace `{namespace}` and is not loaded. Import from it in NAMESPACE, so that it loads first: {}.",
                if m.exporting.contains(provider) {
                    format!("importFrom({provider}, {})", short_name(&m.name))
                } else {
                    format!("import({provider})")
                }
            ),
            (None, None) => {
                format!("no installed package declares the namespace `{namespace}`.")
            }
        };
        format!(
            "{}{}`, which is not registered: {why}",
            m.pkg
                .as_ref()
                .map_or_else(|| "An impl of `".to_string(), |p| format!("Package '{p}' implements `")),
            m.name
        )
    };

    /// The R declarations of a package differ from its compiled exports.
    /// Each fact holds the qualified names of the types of one difference.
    DeclarationsDifferExports = "declarations_differ_exports" {
        /// The package.
        pkg: String,
        /// The types of the compiled exports that have no R declaration.
        undeclared: Vec<String>,
        /// The types whose R declaration differs from their exports'.
        differing: Vec<String>,
        /// The types with a codec whose R declaration does not take
        /// `storage = "rust"`.
        codec_not_rust: Vec<String>,
        /// The types declared with `storage = "rust"` that have no codec.
        rust_without_codec: Vec<String>,
    }
    |m, s| {
        let problems: Vec<String> = m
            .undeclared
            .iter()
            .map(|t| format!("`{t}` is declared in the compiled exports and has no R declaration."))
            .chain(m.differing.iter().map(|t| {
                format!("The R declaration of `{t}` differs from its declaration in the compiled exports.")
            }))
            .chain(m.codec_not_rust.iter().map(|t| {
                format!("`{t}` has a codec in the compiled exports; its R declaration takes storage = \"rust\".")
            }))
            .chain(m.rust_without_codec.iter().map(|t| {
                format!("`{t}` is declared with storage = \"rust\"; the compiled exports carry no codec for it.")
            }))
            .collect();
        format!(
            "The R8 declarations of package '{}' do not match its compiled exports:\n{}{}",
            one_line(m.pkg.clone()),
            items(&problems),
            if m.undeclared.is_empty() && m.differing.is_empty() {
                ""
            } else {
                "\nR8::r8document_rust() regenerates R/r8-types.R from the declarations in Rust."
            }
        )
    };

    /// A namespace belongs to another package.
    NamespaceOwned = "namespace_owned" {
        /// The namespace.
        namespace: String,
        /// The package that owns it.
        owner: String,
        /// The package that declares into it, where one does.
        package: Option<String>,
    }
    |m, s| format!(
        "The R8 namespace `{}` belongs to the package '{}'{}. Declare into another namespace ({}).",
        m.namespace,
        m.owner,
        m.package
            .as_ref()
            .map(|p| format!("; package '{p}' declares into it"))
            .unwrap_or_default(),
        match s.host() {
            "Python" => "`namespace=` in the class statement",
            _ => "`Config/R8/namespace` or the option `r8.namespace`",
        }
    );

    /// The codec of a Rust-stored type is not registered.
    CodecMissing = "codec_missing" {
        /// The type's qualified name.
        qname: String,
        /// The package that declares the type, where one does.
        package: Option<String>,
    }
    |m, s| format!(
        "`{}` is a Rust-stored type, whose values the codec in a package's compiled exports builds; no codec of it is registered.{}",
        m.qname,
        m.package
            .as_ref()
            .map(|p| format!(
                " Loading '{p}' registers it (its .onLoad() calls {}).",
                s.function("R8::register")
            ))
            .unwrap_or_default()
    );
}

/// One impl of [`ImplSignaturesDiffer`]: a member of a trait whose compiled
/// signature differs from the trait's declaration.
#[derive(Debug, Clone, PartialEq)]
pub struct ImplDiffering {
    /// The trait method, the accessor's field, or the tag member.
    pub member: String,
    /// The trait.
    pub of: String,
    /// The impl's positions as a message writes them, none for an accessor
    /// and a tag.
    pub target: Option<String>,
    /// The differences.
    pub differences: Vec<SignatureMismatch>,
    /// The impl's parameters as an R declaration states them, none where no
    /// signature is known, as R's generator writes them.
    pub declared: Option<String>,
}

impl From<&crate::exports::SignatureProblem> for ImplDiffering {
    /// `p`, a method whose signature differs -> its impl, without its
    /// parameters as R declares them.
    fn from(p: &crate::exports::SignatureProblem) -> ImplDiffering {
        ImplDiffering {
            member: p.method.clone(),
            of: p.r#trait.clone(),
            target: Some(p.target.clone()),
            differences: p.differences.clone(),
            declared: None,
        }
    }
}

impl ImplDiffering {
    /// `of`, `m` -> the impl of the trait `of` whose accessor or tag member
    /// differs ([`crate::impl_signature::check_members()`]).
    pub fn of_member(of: &str, m: &crate::impl_signature::Mismatch) -> ImplDiffering {
        ImplDiffering {
            member: m.member.clone(),
            of: of.to_string(),
            target: None,
            differences: vec![m.difference.clone()],
            declared: None,
        }
    }
}

/// The compiled impls of a package whose signatures differ from their
/// traits' declarations, one line each, which the core compares
/// ([`crate::exports::check_signatures()`],
/// [`crate::impl_signature::check_members()`]) and a host's binding gives.
#[derive(Debug, Clone, PartialEq)]
pub struct ImplSignaturesDiffer {
    /// The package.
    pub pkg: String,
    /// The impls that differ.
    pub impls: Vec<ImplDiffering>,
}

impl ImplSignaturesDiffer {
    /// `pkg`, `impls` -> the record of the package's impls that differ, in
    /// the syntax `s`.
    pub fn record(pkg: &str, impls: Vec<ImplDiffering>, s: &dyn Syntax) -> super::Diagnostic {
        let pkg = pkg.to_string();
        super::Diagnostic::message(&ImplSignaturesDiffer { pkg, impls }, s)
    }
}

impl Message for ImplSignaturesDiffer {
    fn key(&self) -> &'static str {
        "impl_signatures_differ"
    }

    fn text(&self, s: &dyn Syntax) -> String {
        let lines: Vec<String> = self
            .impls
            .iter()
            .map(|i| {
                let mut line = format!("- `{}` of `{}`", i.member, i.of);
                if let Some(t) = &i.target {
                    line.push_str(&format!(" for {t}"));
                }
                let said: Vec<String> = i.differences.iter().map(|d| d.text(s)).collect();
                line.push_str(&format!(": {}.", said.join("; ")));
                if let Some(d) = &i.declared {
                    line.push_str(&format!(" Its parameters are declared in R as {d}."));
                }
                one_line(line)
            })
            .collect();
        format!(
            "The compiled impls of package '{}' do not have the signatures that their traits declare:\n{}\nThe Rust method or the declaration of its trait changes.",
            self.pkg,
            lines.join("\n")
        )
    }
}

/// Strings one per line after `"- "`; `"- "` alone for none.
fn items(x: &[String]) -> String {
    if x.is_empty() {
        return "- ".to_string();
    }
    x.iter()
        .map(|s| one_line(format!("- {s}")))
        .collect::<Vec<_>>()
        .join("\n")
}

/// How a function whose body is in Rust differs from a package's compiled
/// exports ([`crate::exports::function_differences()`]).
#[derive(Debug, Clone, PartialEq)]
pub enum FunctionDifference {
    /// The function has the body `rust()`, and the exports hold no function
    /// of its name.
    ExportMissing,
    /// The function has a body in R, and the exports hold a body of it.
    BodyInR,
    /// The exports hold a function that no declaration of the package
    /// declares.
    Undeclared,
    /// The function's signature differs from its export's by these
    /// differences.
    Differs(Vec<SignatureMismatch>),
}

impl FunctionDifference {
    /// `self` -> whether its line shows the function's Rust signature: for a
    /// function that the exports lack, and for one whose signature differs.
    pub fn shows_signature(&self) -> bool {
        matches!(
            self,
            FunctionDifference::ExportMissing | FunctionDifference::Differs(_)
        )
    }
}

/// One function of [`FunctionSignaturesDiffer`].
#[derive(Debug, Clone, PartialEq)]
pub struct FunctionDiffering {
    /// The function's qualified name.
    pub function: String,
    /// How it differs.
    pub difference: FunctionDifference,
    /// Its Rust signature, which `r8rust_signature()` writes, none where the
    /// line shows none.
    pub signature: Option<String>,
}

/// A package's functions whose bodies are in Rust and differ from its
/// compiled exports, one line each, which the core decides
/// ([`crate::exports::function_differences()`]) and a host's binding gives.
#[derive(Debug, Clone, PartialEq)]
pub struct FunctionSignaturesDiffer {
    /// The package.
    pub pkg: String,
    /// The functions that differ.
    pub functions: Vec<FunctionDiffering>,
}

impl FunctionSignaturesDiffer {
    /// `pkg`, `functions` -> the record of the package's functions that
    /// differ, in the syntax `s`.
    pub fn record(
        pkg: &str,
        functions: Vec<FunctionDiffering>,
        s: &dyn Syntax,
    ) -> super::Diagnostic {
        let pkg = pkg.to_string();
        super::Diagnostic::message(&FunctionSignaturesDiffer { pkg, functions }, s)
    }
}

impl FunctionSignaturesDiffer {
    /// `pkg`, `differing`, `lookup` -> the record of the package's functions
    /// that differ ([`crate::exports::function_differences()`]), each with
    /// the Rust signature of its declaration in `lookup` where its line shows
    /// one; `None` where none differs.
    pub fn record_of(
        pkg: &str,
        differing: Vec<(String, FunctionDifference)>,
        lookup: &dyn crate::rules::TypeLookup,
        s: &dyn Syntax,
    ) -> Option<super::Diagnostic> {
        let signature = |q: &str| {
            crate::name::QualifiedName::parse(q)
                .ok()
                .and_then(|q| lookup.function_of(&q))
                .map(crate::rust_signature::function_signature)
        };
        let functions: Vec<FunctionDiffering> = (differing.into_iter())
            .map(|(function, difference)| FunctionDiffering {
                signature: (difference.shows_signature())
                    .then(|| signature(&function))
                    .flatten(),
                function,
                difference,
            })
            .collect();
        (!functions.is_empty()).then(|| FunctionSignaturesDiffer::record(pkg, functions, s))
    }
}

impl Message for FunctionSignaturesDiffer {
    fn key(&self) -> &'static str {
        "function_signatures_differ"
    }

    fn text(&self, s: &dyn Syntax) -> String {
        let rust = s.function("R8::rust");
        let lines: Vec<String> = self
            .functions
            .iter()
            .map(|f| {
                let q = &f.function;
                let line = match &f.difference {
                    FunctionDifference::ExportMissing => format!(
                        "`{q}()` has the body {rust}, and the package's Rust code exports no function `{}`; `#[r8::function]` marks it, and `functions` of `r8::exports!` lists it.",
                        short_name(q)
                    ),
                    FunctionDifference::BodyInR => format!(
                        "`{q}()` has a body in R, and the package's Rust code exports a body of it; the body of a function whose body is in Rust is {rust}."
                    ),
                    FunctionDifference::Undeclared => format!(
                        "The package's Rust code exports the function `{}`, which no {} of the package declares.",
                        short_name(q),
                        s.function("R8::new_function")
                    ),
                    FunctionDifference::Differs(found) => {
                        let said: Vec<String> = found.iter().map(|d| d.text(s)).collect();
                        format!("`{q}()` in Rust: {}.", said.join("; "))
                    }
                };
                let signature = match &f.signature {
                    None => String::new(),
                    Some(signature) => {
                        let indented: Vec<String> =
                            signature.lines().map(|l| format!("    {l}")).collect();
                        format!(
                            " Its Rust signature, from {}:\n{}",
                            s.function("R8::rust_signature"),
                            indented.join("\n")
                        )
                    }
                };
                format!("- {}{signature}", one_line(line))
            })
            .collect();
        format!(
            "The functions of package '{}' whose bodies are in Rust do not match its compiled exports:\n{}\nThe Rust function or the declaration in R changes.",
            self.pkg,
            lines.join("\n")
        )
    }
}

/// The problems of the whole namespaces of a package, which the check of
/// each declaration alone cannot see, one line each: its message in the
/// host's syntax, its code, its namespace, and its path
/// ([`crate::registry::Registry::check_namespaces_with()`]).
#[derive(Debug, Clone, PartialEq)]
pub struct PackageDeclarationsDisagree {
    /// The package.
    pub pkg: String,
    /// Each problem, with the namespace that holds it.
    pub problems: Vec<(String, crate::ir::DeclError)>,
}

impl PackageDeclarationsDisagree {
    /// `pkg`, `problems` -> the record of the problems of the package's
    /// namespaces, in the syntax `s`; `None` where there is none.
    pub fn record_of(
        pkg: &str,
        problems: Vec<(String, crate::ir::DeclError)>,
        s: &dyn Syntax,
    ) -> Option<super::Diagnostic> {
        let pkg = pkg.to_string();
        (!problems.is_empty())
            .then(|| super::Diagnostic::message(&PackageDeclarationsDisagree { pkg, problems }, s))
    }
}

impl Message for PackageDeclarationsDisagree {
    fn key(&self) -> &'static str {
        "package_declarations_disagree"
    }

    fn text(&self, s: &dyn Syntax) -> String {
        let lines: Vec<String> = (self.problems.iter())
            .map(|(namespace, e)| {
                one_line(format!(
                    "- {} [{} at {namespace}:{}]",
                    e.message_in(s),
                    e.code,
                    e.path
                ))
            })
            .collect();
        format!(
            "The declarations of package '{}' do not agree:\n{}",
            self.pkg,
            lines.join("\n")
        )
    }
}

/// The checks of a function's value, by whether the declaration has a
/// `return_type` and `ensures`, one of them at least.
fn checks_of_value(return_type: bool, ensures: bool) -> &'static str {
    match (return_type, ensures) {
        (true, true) => "the checks of `return_type` and `ensures`",
        (_, false) => "the check of `return_type`",
        (false, true) => "the check of `ensures`",
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::ir::FieldType;
    use crate::problem::RSyntax;

    /// Each impl that differs is one line, its differences together, with
    /// its parameters as R declares them where they are known; the record is
    /// built from typed differences, and a host's facts give none.
    #[test]
    fn the_impls_that_differ_are_one_line_each() {
        let m = ImplSignaturesDiffer {
            pkg: "pk".into(),
            impls: vec![
                ImplDiffering {
                    member: "area".into(),
                    of: "pk::Shape".into(),
                    target: Some("`pk::Square`".into()),
                    differences: vec![
                        SignatureMismatch::DispatchDeclared { name: "y".into() },
                        SignatureMismatch::Returns {
                            stated: FieldType::Integer(Default::default()),
                            declared: FieldType::Double(Default::default()),
                        },
                    ],
                    declared: Some("params(x, y)".into()),
                },
                ImplDiffering {
                    member: "size".into(),
                    of: "pk::Shape".into(),
                    target: None,
                    differences: vec![SignatureMismatch::FieldNotRequired],
                    declared: None,
                },
            ],
        };
        let d = ImplSignaturesDiffer::record(&m.pkg, m.impls.clone(), &RSyntax);
        assert_eq!(d.code, "impl_signatures_differ");
        assert_eq!(
            d.headline,
            "The compiled impls of package 'pk' do not have the signatures that their traits declare:"
        );
        assert_eq!(
            d.detail.as_deref(),
            Some(
                "- `area` of `pk::Shape` for `pk::Square`: the declaration dispatches on `y`, and it does not; it returns integer, and the declaration double. Its parameters are declared in R as params(x, y).\n- `size` of `pk::Shape`: the declaration requires no field of this name.\nThe Rust method or the declaration of its trait changes."
            )
        );
        assert!(!KEYS.contains(&"impl_signatures_differ"));
    }

    /// A type of a package is loaded again or reinstalled, and one of the
    /// console is declared again.
    #[test]
    fn the_types_that_a_load_leaves_stale_are_named_with_their_repair() {
        let text = |types: &[(&str, &str)]| {
            let of = |f: fn(&(&str, &str)) -> String| types.iter().map(f).collect();
            PackageLeavesStale {
                pkg: "pa".into(),
                stale: of(|t| t.0.to_string()),
                owners: of(|t| t.1.to_string()),
            }
            .text(&RSyntax)
        };
        assert_eq!(
            text(&[("pb::B", "pb")]),
            "`pb::B` (package 'pb') is out of date, since the package 'pa' was loaded with another version of a type that it extends. Load the package 'pb' again, or reinstall it."
        );
        assert_eq!(
            text(&[("pb::B", "pb"), ("global::C", "")]),
            "`pb::B` (package 'pb') and `global::C` (the console) are out of date, since the package 'pa' was loaded with another version of a type that they extend. Load the package 'pb' again, or reinstall it. Declare `global::C` again."
        );
    }

    /// An unregistered trait is explained by the loaded package that owns its
    /// namespace, then by the first installed package that declares it, which
    /// is imported from by the trait's name where it exports the name.
    #[test]
    fn an_unregistered_trait_names_the_package_that_declares_it() {
        let text = |owner: Option<&str>, providers: &[&str], exporting: &[&str]| {
            let strings = |x: &[&str]| x.iter().map(|p| p.to_string()).collect();
            ImplTraitUnregistered {
                pkg: Some("pk".into()),
                name: "own::Area".into(),
                owner: owner.map(str::to_string),
                version: owner.map(|_| "1.2".into()),
                providers: strings(providers),
                exporting: strings(exporting),
            }
            .text(&RSyntax)
        };
        let ends = |t: String, end: &str| assert!(t.ends_with(end), "{t}");
        ends(
            text(Some("a"), &["a"], &["a"]),
            "package 'a' 1.2 is loaded and declares no such trait.",
        );
        ends(text(None, &["a", "b"], &["a"]), ": importFrom(a, Area).");
        ends(text(None, &["a", "b"], &["b"]), ": import(a).");
        ends(
            text(None, &[], &[]),
            "no installed package declares the namespace `own`.",
        );
    }

    /// The differences of a package's functions whose bodies are in Rust are
    /// one line each, a function's differences of signature together, with
    /// its Rust signature indented below.
    #[test]
    fn each_difference_of_a_function_is_a_line() {
        let f = |function: &str, difference, signature: Option<&str>| FunctionDiffering {
            function: function.into(),
            difference,
            signature: signature.map(str::to_string),
        };
        let differs = FunctionDifference::Differs(vec![
            SignatureMismatch::DispatchStated { name: "x".into() },
            SignatureMismatch::Returns {
                stated: FieldType::Double(Default::default()),
                declared: FieldType::Integer(Default::default()),
            },
        ]);
        let functions = vec![
            f("pk::a", FunctionDifference::ExportMissing, None),
            f("pk::b", differs, Some("fn b(x: f64)\n  -> f64")),
            f("pk::c", FunctionDifference::Undeclared, None),
            f("pk::d", FunctionDifference::BodyInR, None),
        ];
        let d = FunctionSignaturesDiffer::record("pk", functions, &RSyntax);
        assert_eq!(d.code, "function_signatures_differ");
        assert_eq!(
            d.detail.as_deref(),
            Some(
                "- `pk::a()` has the body rust(), and the package's Rust code exports no function `a`; `#[r8::function]` marks it, and `functions` of `r8::exports!` lists it.\n- `pk::b()` in Rust: it dispatches on `x`, and the declaration does not; it returns double, and the declaration integer. Its Rust signature, from r8rust_signature():\n    fn b(x: f64)\n      -> f64\n- The package's Rust code exports the function `c`, which no new_function() of the package declares.\n- `pk::d()` has a body in R, and the package's Rust code exports a body of it; the body of a function whose body is in Rust is rust().\nThe Rust function or the declaration in R changes."
            )
        );
        assert!(!KEYS.contains(&"function_signatures_differ"));
        let none = &crate::rules::NoLookup;
        assert!(FunctionSignaturesDiffer::record_of("pk", vec![], none, &RSyntax).is_none());
        let missing = vec![("pk::a".to_string(), FunctionDifference::ExportMissing)];
        let d = FunctionSignaturesDiffer::record_of("pk", missing, none, &RSyntax).unwrap();
        assert!(!d.detail.unwrap().contains("Its Rust signature"));
    }

    /// The problems of a package's whole namespaces are one line each, with
    /// the namespace that holds each, and namespaces without a problem give
    /// no record.
    #[test]
    fn each_problem_of_the_namespaces_is_a_line() {
        let e = |path: &str| crate::ir::DeclError::not_read_at(path, "it is a number");
        let problems = vec![
            ("pk".to_string(), e("/types/1/fields/b")),
            ("pk.extra".to_string(), e("/traits/0")),
        ];
        let d = PackageDeclarationsDisagree::record_of("pk", problems, &RSyntax).unwrap();
        assert_eq!(d.code, "package_declarations_disagree");
        assert_eq!(d.headline, "The declarations of package 'pk' do not agree:");
        assert_eq!(
            d.detail.as_deref(),
            Some(
                "- it is a number [declaration_not_read at pk:/types/1/fields/b]\n- it is a number [declaration_not_read at pk.extra:/traits/0]"
            )
        );
        assert!(PackageDeclarationsDisagree::record_of("pk", vec![], &RSyntax).is_none());
        assert!(!KEYS.contains(&"package_declarations_disagree"));
    }
}
