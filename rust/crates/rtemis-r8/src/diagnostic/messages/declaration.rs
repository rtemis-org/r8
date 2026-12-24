//! The messages of declarations: a type, a trait, a generic, a method, an
//! impl, a host class, a typed function, and a dispatched position that its
//! call declares otherwise than R8 takes it.
//!
//! spec: R8/cleanup#typed-messages

use super::{
    Fact, FactError, FactProblem, FactSource, GivenName, Source, messages, named_argument,
    string_literal,
};
use crate::diagnostic::call::{
    CallExpr, assign, call, elided, function_literal, hole, logical, method, short_name,
    type_object, variable,
};
use crate::diagnostic::{Diagnostic, Suggestion, one_line};
use crate::problem::{Syntax, and_list, listed_names};

messages! {
    /// The method given for a generic is not a function.
    MethodNotFunction = "method_not_function" {
        /// The generic's name.
        label: String,
    }
    |m, s| format!("The method of `{}` is a function.", m.label);

    /// A generic takes a name that R8 holds for itself and its standard
    /// traits.
    GenericNameReserved = "generic_name_reserved" {
        /// The generic's name.
        name: String,
    }
    |m, s| format!("`{}` is reserved for R8 and its standard traits.", m.name);

    /// A function of a package that is not R8's generic holds the generic's
    /// name.
    GenericNameTaken = "generic_name_taken" {
        /// The generic's name.
        name: String,
        /// The package of the function of that name.
        package: String,
    }
    |m, s| format!(
        "`{}` is a function of '{}'; name the generic otherwise.",
        m.name, m.package
    );

    /// Two generics share one trait, a generic `f` and a replacement generic
    /// `f<-`'s trait `with_f`.
    GenericTraitTaken = "generic_trait_taken" {
        /// The generic declared.
        method: String,
        /// The generic that holds the trait; `None` for a trait of its own.
        other: Option<String>,
        /// The trait's qualified name.
        qname: String,
    }
    |m, s| {
        let held = match &m.other {
            Some(other) => {
                format!("The generics `{}` and `{other}` share the trait `{}`", m.method, m.qname)
            }
            None => format!("The trait `{}` is declared, and the generic `{}` takes its name", m.qname, m.method),
        };
        format!(
            "{held}: the trait of a replacement generic `f<-` is `with_f`; name the generic otherwise."
        )
    };

    /// A method of a generic of another package is declared outside the
    /// namespace of its type.
    S3MethodOrphan = "s3_method_orphan" {
        /// The package of the generic.
        package: String,
        /// The generic's name.
        name: String,
        /// The type's name.
        type_name: String,
        /// The namespace of the code that declares the method.
        namespace: String,
    }
    |m, s| format!(
        "A method of `{}::{}` for `{}` is declared in the namespace of the type (Rust's orphan rule); this code is in `{}`.",
        m.package, m.name, m.type_name, m.namespace
    );

    /// A method of a generic of another package is declared for several
    /// types, or for a type by its name.
    S3MethodTypes = "s3_method_types" {}
    |m, s| "A method of this generic is declared for one R8 type; several types, or a type by name, are given to an R8 generic that dispatches on several arguments.".to_string();

    /// A trait takes the name of the trait of a replacement generic.
    TraitNameTaken = "trait_name_taken" {
        /// The trait's namespace.
        namespace: String,
        /// The trait's name.
        name: String,
        /// The replacement generic whose trait holds the name.
        held_method: String,
    }
    |m, s| format!(
        "`{}::{}` is the trait of the replacement generic `{}`; name the trait otherwise.",
        m.namespace, m.name, m.held_method
    );

    /// A trait method takes the name of a function of a package that is not
    /// a generic.
    MethodNameTaken = "method_name_taken" {
        /// The method's name.
        m: String,
        /// The package of the function of that name.
        package: String,
    }
    |m, s| format!(
        "`{}` is a function of '{}' that is not a generic; name the method otherwise, such as `{}_of`.",
        m.m, m.package, m.m
    );

    /// A trait method that dispatches on several arguments takes the name of
    /// an S3 generic, which dispatches on its first argument.
    S3MethodDispatch = "s3_method_dispatch" {
        /// The method's name.
        m: String,
        /// The package of the S3 generic.
        package: String,
    }
    |m, s| format!(
        "Method `{}` is an S3 method of `{}::{}`, which dispatches on its first argument only.",
        m.m, m.package, m.m
    );

    /// An impl leaves out a method of its trait that has no default.
    ImplMethodMissing = "impl_method_missing" {
        /// The trait's name.
        name: String,
        /// The type of the impl.
        type_name: String,
        /// The method without a default.
        m: String,
    }
    |m, s| format!(
        "The impl of `{}` for `{}` leaves out `{}`, which has no default.",
        m.name, m.type_name, m.m
    );

    /// A host class names an S4 class that its package does not define.
    HostClassS4Unknown = "host_class_s4_unknown" {
        /// The package.
        package: String,
        /// The class's name.
        x_class: String,
    }
    |m, s| format!(
        "'{}' defines no S4 class `{}`; an S3 class is named as a string, \"{}\".",
        m.package, m.x_class, m.x_class
    );

    /// An impl on a host class takes a method of an S4 generic.
    HostMethodS4 = "host_method_s4" {
        /// The method's name.
        m: String,
        /// The trait's name.
        name: String,
    }
    |m, s| format!(
        "`{}` of `{}` is an S4 generic; impls of S4 generics on host classes are not declared by R8.",
        m.m, m.name
    );

    /// A generic dispatches on more arguments than R8 dispatches on.
    DispatchCount = "dispatch_count" {
        /// The generic or the trait method.
        label: String,
        /// The most arguments a generic dispatches on.
        max_dispatch: i64,
    }
    |m, s| format!(
        "`{}` dispatches on at most {} arguments.",
        m.label, m.max_dispatch
    );

    /// A replacement generic dispatches on an argument other than its first.
    ReplacementGenericDispatch = "replacement_generic_dispatch" {
        /// The replacement generic or method.
        label: String,
    }
    |m, s| format!(
        "The replacement generic `{}` dispatches on its first argument only.",
        m.label
    );

    /// The argument `class` of a host class is not one class name.
    HostClassClassInvalid = "host_class_class_invalid" {}
    |m, s| "`class` is a class name, a string such as \"data.frame\".".to_string();

    /// The argument `package` of a host class is not one package name.
    HostClassPackageInvalid = "host_class_package_invalid" {}
    |m, s| "`package` is a package name, or \"\" for an S3 class of no package.".to_string();

    /// A host class names a class of R8.
    HostClassR8Value = "host_class_r8_value" {}
    |m, s| "A host class names a class of another class system; an R8 value matches the positions of its type and its ancestors.".to_string();

    /// A dispatched position names `NULL`, which is no type object or class.
    DispatchedPositionNull = "dispatched_position_null" {}
    |m, s| "A dispatched position names an R8 type object or a class; the class of NULL is written as the string \"NULL\".".to_string();

    /// The argument `extends` of a struct type is not a struct type of R8.
    ExtendsInvalid = "extends_invalid" {
        /// The type's name.
        name: String,
    }
    |m, s| format!(
        "`extends` of `{}` is an R8 struct type, such as `extends = Range`.",
        m.name
    );

    /// A struct type gives `defaults` without the type it extends.
    DefaultsWithoutExtends = "defaults_without_extends" {
        /// The type's name.
        name: String,
    }
    |m, s| format!(
        "`defaults` of `{}` changes inherited fields; set `extends =`, or give the defaults in `fields`.",
        m.name
    );

    /// The argument `typed` is neither `"mixed"` nor `"strict"`.
    TypedInvalid = "typed_invalid" {}
    |m, s| "`typed` is \"mixed\" or \"strict\".".to_string();
    /// A type's name is not an R8 name.
    TypeNameInvalid = "type_name_invalid" {
        /// The name given.
        name: GivenName,
        /// A type name of the kind declared.
        example: String,
    }
    |m, s| format!(
        "A type name is an R8 name, such as {}{}.",
        string_literal(s, &m.example),
        // A qualified example states the reason of a qualified name.
        if m.example.contains("::") { m.name.why_not_qualified() } else { m.name.why_not() }
    );

    /// A trait's name is not an R8 name.
    TraitNameInvalid = "trait_name_invalid" {
        /// The name given.
        name: GivenName,
    }
    |m, s| format!(
        "A trait name is an R8 name, such as {}{}.",
        string_literal(s, "Fit"),
        m.name.why_not()
    );

    /// A typed function's name is not an R8 name.
    FunctionNameInvalid = "function_name_invalid" {
        /// The name given.
        name: GivenName,
    }
    |m, s| format!(
        "A function's name is an R8 name, such as {}{}.",
        string_literal(s, "clip"),
        m.name.why_not()
    );

    /// A generic's name is neither a trait's name nor one followed by `<-`.
    GenericNameInvalid = "generic_name_invalid" {
        /// The name given, without `<-`.
        base: GivenName,
    }
    |m, s| format!(
        "A generic's name follows the rule of trait names in {}: a letter, then letters, digits, or underscores, such as {}, or such a name followed by `<-` for a replacement generic{}.",
        s.function("R8::new_trait"),
        string_literal(s, "describe"),
        m.base.why_not()
    );

    /// The argument `description` is not one string.
    DescriptionInvalid = "description_invalid" {}
    |m, s| "`description` is one string.".to_string();

    /// A declaration names a stale type, as the type of a `subtype()` or as the
    /// parent of a struct.
    TypeStaleDeclaration = "type_stale_declaration" {
        /// The type's qualified name.
        type_name: String = "type",
        /// The ancestor that changed.
        parent: String,
        /// The stale types between them, the type's parent first.
        through: Option<Vec<String>>,
    }
    |m, s| StaleNames {
        type_name: &m.type_name,
        changed: &m.parent,
        through: m.through.as_deref().unwrap_or_default(),
    }
    .text();

    /// The body of a generic, or the code around the body of a typed function,
    /// calls a function of base R that another function masks where it is
    /// declared.
    BaseMasked = "base_masked" {
        /// The function of base R.
        n: String,
        /// The name of the generic or of the typed function.
        method: String,
        /// `method` is a typed function.
        typed: bool,
    }
    |m, s| {
        let kind = if m.typed { "typed function" } else { "generic" };
        format!(
            "`{}` is masked where the {kind} `{}` is declared; a {kind} calls base R's `{}`, so the function that masks it takes another name.",
            m.n, m.method, m.n
        )
    };

    /// An argument that takes a function of R8 by its bare name holds a call
    /// that finds another function of that name.
    WordAmbiguous = "word_ambiguous" {
        /// The argument or the parameter that holds the call.
        argument: String,
        /// The qualified name of R8's function, such as `R8::arg`.
        word: String,
        /// Where the function found is.
        holder: WordHolder,
    }
    |m, s| {
        let word = s.function(&m.word);
        let found = m.holder.found("function", &word);
        format!("`{}` must use R8's `{word}`, not {found}.", m.argument)
    },
    suggests {
        let name = short_name(&m.word);
        let write = format!("write `R8::{name}()` to call R8's function");
        let other = match &m.holder {
            WordHolder::Package(Some(p)) => {
                Some(format!("write `{p}::{name}()` to call the function of '{p}'"))
            }
            WordHolder::Package(None) => None,
            WordHolder::Namespace(_) => {
                Some(format!("rename the function `{name}()` of your package"))
            }
            WordHolder::Global | WordHolder::Local => {
                Some(format!("rename your function `{name}()`"))
            }
            WordHolder::Attached(a) => Some(format!("rename the function `{name}()` in '{a}'")),
        };
        std::iter::once(write).chain(other).collect::<Vec<_>>()
    };

    /// A method given for a generic declares a parameter with `arg()`.
    MethodParamTyped = "method_param_typed" {
        /// The generic or the trait method.
        label: String,
        /// The parameter's name.
        a: String,
    }
    |m, s| format!(
        "The method of `{}` declares `{}` with {}; a parameter's type belongs to the generic or trait method, in {}.",
        m.label,
        m.a,
        s.function("R8::arg"),
        s.function("R8::params")
    );

    /// A method of a trait is not a call of `trait_method()`.
    MethodNotTraitMethod = "method_not_trait_method" {
        /// The method's name.
        m: String,
    }
    |m, s| format!(
        "Method `{}` is a {} call.",
        m.m,
        s.function("R8::trait_method")
    );

    /// `impl_method()` is given without a return type.
    ImplMethodWithoutReturn = "impl_method_without_return" {}
    |m, s| format!(
        "{} gives a method its own return type; a method without one is the function itself.",
        s.function("R8::impl_method")
    );

    /// `implement()` is given an S4 generic.
    ImplementGenericS4 = "implement_generic_s4" {
        /// The S4 generic's name.
        generic: String = "fact",
    }
    |m, s| format!(
        "`{}` is an S4 generic; {} declares methods of S3 generics and of R8 generics.",
        m.generic,
        s.function("R8::implement")
    );

    /// A trait method takes the name of an S4 generic whose dispatch reaches
    /// no S3 method, such as `methods::show`; the pair of
    /// `implement_generic_s4`. spec: R8/class-system#traits-equality-and-conformance-in-r
    TraitGenericS4 = "trait_generic_s4" {
        /// The method's name.
        method: String,
        /// The package of the S4 generic.
        package: String,
    }
    |m, s| format!(
        "`{}::{}` is an S4 generic, which dispatches no S3 method; a trait's method takes the name of an S3 generic, of an S4 generic made from one, or of no function, such as `{}_of`.",
        m.package, m.method, m.method
    );

    /// The type given to `implement()` is no type object and no class.
    ImplementTypeInvalid = "implement_type_invalid" {}
    |m, s| format!(
        "`type` is an R8 type object or a class: a string such as {}, {}, or an S4 class object.",
        string_literal(s, "data.frame"),
        s.function("R8::host_class")
    );

    /// A dispatched position names no type object and no class.
    DispatchedPositionInvalid = "dispatched_position_invalid" {}
    |m, s| format!(
        "A dispatched position names an R8 type object or a class: a string such as {}, {}, or an S4 class object.",
        string_literal(s, "data.frame"),
        s.function("R8::host_class")
    );

    /// A generic dispatches on a parameter whose name is an argument of
    /// `implement()`.
    DispatchNameReserved = "dispatch_name_reserved" {
        /// The generic or the trait method.
        label: String,
        /// The parameter's name.
        reserved: String,
    }
    |m, s| format!(
        "`{}` dispatches on `{}`, which names an argument of {}; name the parameter otherwise.",
        m.label,
        m.reserved,
        s.function("R8::implement")
    );

    /// `dispatch` names an argument that the generic does not take.
    UnknownDispatchArgument = "unknown_dispatch_argument" {
        /// The generic or the trait method.
        label: String,
        /// Its named arguments.
        args: Vec<String>,
        /// The names given that are none of them.
        unknown: Vec<String>,
    }
    |m, s| format!(
        "`{}` dispatches on its named arguments ({}); `{}` is not one.",
        m.label,
        m.args.join(", "),
        m.unknown.join("`, `")
    );

    /// An impl names no type for any dispatched argument.
    ImplWithoutType = "impl_without_type" {
        /// The generic or the trait method.
        label: String,
        /// Its dispatched arguments.
        dispatch: Vec<String>,
    }
    |m, s| format!(
        "An impl of `{}` names a type for at least one of its dispatched arguments ({}).",
        m.label,
        m.dispatch.join(", ")
    );

    /// An impl names more types than the generic dispatches on.
    ImplTypesCount = "impl_types_count" {
        /// The generic or the trait method.
        label: String,
        /// The number of its dispatched arguments.
        n_dispatch: i64,
        /// Its dispatched arguments.
        dispatch: Vec<String>,
        /// The number of types that the impl names.
        n_types: i64,
    }
    |m, s| format!(
        "`{}` dispatches on {} arguments ({}); this impl names {} types.",
        m.label,
        m.n_dispatch,
        m.dispatch.join(", "),
        m.n_types
    );

    /// An impl defines methods that its trait does not declare.
    UnknownImplMethod = "unknown_impl_method" {
        /// The methods that the trait does not declare.
        unknown: Vec<String>,
        /// The trait's name.
        name: String,
    }
    |m, s| format!(
        "`{}` is not a method of `{}`.",
        m.unknown.join("`, `"),
        m.name
    );

    /// A trait method of an S3 generic takes `"*"` in place of `"..."`.
    S3MethodBoundary = "s3_method_boundary" {
        /// The method's name.
        method: String,
        /// The package of the S3 generic.
        package: String,
    }
    |m, s| format!(
        "Method `{}` is an S3 method of `{}::{}`, whose `...` passes each entry to its methods: {} declares {} in place of {}.",
        m.method,
        m.package,
        m.method,
        s.function("R8::params"),
        string_literal(s, "..."),
        string_literal(s, "*")
    );

    /// The parameters of a trait method of an S3 generic begin otherwise
    /// than the generic's.
    S3MethodFormals = "s3_method_formals" {
        /// The method's name.
        method: String,
        /// The package of the S3 generic.
        package: String,
        /// The generic's arguments, a primitive's as `args()` gives them.
        formals: Vec<String>,
    }
    |m, s| format!(
        "Method `{}` is an S3 method of `{}::{}`, so its arguments {} ({}).",
        m.method,
        m.package,
        m.method,
        // A generic without `...` passes exactly its own arguments, so a
        // method's further argument is one that no call reaches.
        if m.formals.iter().any(|f| f == "...") {
            "begin with"
        } else {
            "are exactly"
        },
        m.formals.join(", ")
    );

    /// The trait of a generic is not registered.
    GenericTraitUnregistered = "generic_trait_unregistered" {
        /// The trait's qualified name.
        trait_name: String,
    }
    |m, s| format!(
        "The trait `{}` of this generic is not registered; load its package.",
        m.trait_name
    );

    /// The trait of a compiled impl is not registered.
    CompiledImplTraitUnregistered = "compiled_impl_trait_unregistered" {
        /// The trait's qualified name.
        trait_name: String,
    }
    |m, s| format!(
        "The trait `{}` of a compiled impl is not registered.",
        m.trait_name
    );

    /// A host class of the implicit system names no implicit class.
    HostClassNotImplicit = "host_class_not_implicit" {
        /// The implicit classes.
        implicit: Vec<String>,
        /// The class given.
        class_name: String,
    }
    |m, s| format!(
        "The implicit classes are {}; `{}` is not one.",
        m.implicit.join(", "),
        m.class_name
    );

    /// A host class names by its class object an S3 class registered with
    /// S4.
    HostClassS4OldClass = "host_class_s4_old_class" {
        /// The class's name.
        class_name: String = "fact",
    }
    |m, s| format!(
        "`{}` is an S3 class registered with S4; name it as a string, {}.",
        m.class_name,
        string_literal(s, &m.class_name)
    );

    /// `type_subtype()` is given a trait.
    SubtypeOfTrait = "subtype_of_trait" {}
    |m, s| format!(
        "{} takes a struct type object; any implementor of a trait is {} of the trait.",
        s.function("R8::subtype"),
        s.function("R8::dyn")
    );

    /// `type_dyn()` is given a generic that dispatches on several arguments.
    DynGenericDispatch = "dyn_generic_dispatch" {
        /// The generic's name.
        method: String,
        /// The number of its dispatched arguments.
        n: i64,
    }
    |m, s| format!(
        "{} of a generic holds a value with a method of it; `{}` dispatches on {} arguments, so no single value has one.",
        s.function("R8::dyn"),
        m.method,
        m.n
    );

    /// `type_dyn()` is given an enum.
    DynOfEnum = "dyn_of_enum" {
        /// The enum's qualified name.
        name: String,
    }
    |m, s| format!(
        "{} takes a trait object; `{}` is an enum, a closed set of variants: use it as the field type.",
        s.function("R8::dyn"),
        m.name
    );

    /// A newtype variant holds a struct of another namespace than its enum's.
    VariantStructForeign = "variant_struct_foreign" {
        /// The variant's name.
        name: String,
        /// The enum's qualified name.
        qname: String,
        /// The struct's qualified name.
        of: String,
    }
    |m, s| format!(
        "The variant `{}` of `{}` holds `{}`, a struct of another namespace; a newtype variant holds a struct of its enum's namespace.",
        m.name, m.qname, m.of
    );

    /// Declarations name each other in a cycle.
    DeclarationsCycle = "declarations_cycle" {
        /// The qualified names of the cycle, its first repeated at its end.
        path: Vec<String>,
    }
    |m, s| format!(
        "The declarations `{}` name each other in a cycle.",
        m.path.join("` -> `")
    );

    /// `new_table_type()` is given no type name.
    TableTypeNameMissing = "table_type_name_missing" {}
    |m, s| format!(
        "The first argument of {} is the type name, such as {}. A table type without a name is {}.",
        s.function("R8::new_table_type"),
        string_literal(s, "Vitals"),
        s.call(&call(
            "R8::table",
            &[("columns", call("base::list", &[("", elided())]))]
        ))
    );

    /// A replacement generic's last parameter is not `value`.
    ReplacementGenericParams = "replacement_generic_params" {
        /// The generic's name.
        name: String,
    }
    |m, s| format!(
        "A replacement generic takes the value it replaces in and the replacement, the last parameter `value`: {}.",
        s.call(&call(
            "R8::generic",
            &[
                ("", m.name.as_str().into()),
                (
                    "",
                    call("R8::params", &[("", variable("x")), ("", variable("value"))])
                ),
            ]
        ))
    );

    /// `implement()` is given a function that is not a generic.
    ImplementNotGeneric = "implement_not_generic" {}
    |m, s| format!(
        "This function is not a generic; declare one with {}, such as {}.",
        s.function("R8::generic"),
        s.call(&assign(
            "describe",
            call(
                "R8::generic",
                &[
                    ("", "describe".into()),
                    ("", call("R8::params", &[("", variable("x"))])),
                ]
            )
        ))
    );

    /// A method of a converter is declared for more or fewer than one source.
    ConverterSourceCount = "converter_source_count" {}
    |m, s| format!(
        "A converter's method is declared for one source: {}",
        s.call(&method(
            "as_target",
            &[type_object("Source")],
            function_literal(&[("x", None)], elided())
        ))
    );

    /// `dispatch` is not distinct names of a generic's arguments.
    DispatchInvalid = "dispatch_invalid" {
        /// The generic or the trait method.
        label: String,
    }
    |m, s| format!(
        "`dispatch` names the arguments of `{}` it dispatches on, distinct names such as {}.",
        m.label,
        s.call(&vec!["x", "y"].into())
    );

    /// A host class is written as a qualified name, `pkg::Class`.
    HostClassQualified = "host_class_qualified" {
        /// The class as given.
        class_name: String = "x_class",
        /// The class's name, after the last `::`.
        name: String = "parts",
        /// The package, before the first `::`.
        package: String = "parts_2",
    }
    |m, s| format!(
        "`{}` is written as an R8 type's qualified name; a position or source names an R8 type by its type object, and a class name has no `::`. An S7 class is {}, or its class object.",
        m.class_name,
        s.call(&call(
            "R8::host_class",
            &[
                ("", m.name.as_str().into()),
                ("package", m.package.as_str().into()),
                ("system", "s7".into()),
            ]
        ))
    );

    /// A host class names `ANY`, which matches any value.
    HostClassAny = "host_class_any" {}
    |m, s| format!(
        "A position that matches any value is left out of the impl, as {} for a method that specializes `y` only.",
        s.call(&call(
            "R8::implement",
            &[("", variable("f")), ("y", type_object("B"))]
        ))
    );

    /// A host class of S4 names no package.
    HostClassS4PackageMissing = "host_class_s4_package_missing" {
        /// The class's name.
        x_class: String,
    }
    |m, s| format!(
        "An S4 class names its package: {}.",
        s.call(&call(
            "R8::host_class",
            &[
                ("", m.x_class.as_str().into()),
                ("package", "pkg".into()),
                ("system", "s4".into()),
            ]
        ))
    );

    /// An implicit class is given another system.
    HostClassImplicitSystem = "host_class_implicit_system" {
        /// The class's name.
        x_class: String,
    }
    |m, s| format!(
        "`{}` is an implicit class: {}, or the string {}.",
        m.x_class,
        s.call(&call(
            "R8::host_class",
            &[("", m.x_class.as_str().into()), ("system", "implicit".into())]
        )),
        string_literal(s, &m.x_class)
    );

    /// An implicit class is given a package.
    HostClassImplicitPackage = "host_class_implicit_package" {
        /// The class's name.
        x_class: String,
    }
    |m, s| format!(
        "An implicit class belongs to no package; {} names it.",
        s.call(&call("R8::host_class", &[("", m.x_class.as_str().into())]))
    );

    /// A host class of S7 is given a value that is no S7 class. S7 is a class
    /// system of R, and the message names its functions and classes in R's
    /// words.
    HostClassS7Invalid = "host_class_s7_invalid" {}
    |m, s| "An S7 type is a class of S7::new_class(); a union, a base class such as class_double, and a class of new_S3_class() are not S7 classes.".to_string();

    /// A dispatched position names a field type with constraints, or one of
    /// no base kind.
    DispatchedPositionConstrained = "dispatched_position_constrained" {}
    |m, s| {
        let vec_of = |q: &str| s.call(&call("R8::vec", &[("", call(q, &[]))]));
        format!(
            "A dispatched position names a field type of a base kind, without constraints: {} of a scalar type, {}, {}, {}, {}, {}, or {}.",
            s.function("R8::vec"),
            s.function("R8::matrix"),
            s.function("R8::array"),
            vec_of("R8::factor_open"),
            vec_of("R8::date"),
            vec_of("R8::civil_datetime"),
            vec_of("R8::posixct_open")
        )
    };

    /// An enum's variants are not all named.
    VariantsUnnamed = "variants_unnamed" {}
    |m, s| format!(
        "An enum has named variants: {}.",
        named_argument(s, "Name", &call("R8::variant", &[("", elided())]))
    );

    /// `type_dyn()` is given neither a trait object nor a generic.
    DynOfInvalid = "dyn_of_invalid" {}
    |m, s| format!(
        "{} takes a trait object, such as {}, or a generic of one dispatched argument.",
        s.function("R8::dyn"),
        s.call(&call("R8::dyn", &[("", type_object("Planar"))]))
    );

    /// `type_subtype()` is given no struct type object.
    SubtypeOfInvalid = "subtype_of_invalid" {}
    |m, s| format!(
        "{} takes a struct type object, such as {}.",
        s.function("R8::subtype"),
        s.call(&call("R8::subtype", &[("", type_object("Interval"))]))
    );

    /// `type_table()` is given a name as its first argument.
    TypeTableNamed = "type_table_named" {
        /// The name given.
        first: String,
    }
    |m, s| format!(
        "{} declares a table type without a name; one with a name is {}.",
        s.function("R8::table"),
        s.call(&call(
            "R8::new_table_type",
            &[
                ("", m.first.as_str().into()),
                ("columns", call("base::list", &[("", elided())])),
            ]
        ))
    );

    /// A table's fields are not all named.
    TableFieldsUnnamed = "table_fields_unnamed" {}
    |m, s| format!(
        "Every field of a table is named: {} or {}.",
        named_argument(s, "name", &call("R8::double", &[])),
        named_argument(s, "name", &call("R8::field", &[("", elided())]))
    );

    /// `type_dyn()` is given a struct.
    DynOfStruct = "dyn_of_struct" {
        /// The struct's qualified name.
        name: String,
    }
    |m, s| format!(
        "{} takes a trait, as Rust's `dyn` does; a struct and the structs that extend it are {}.",
        s.function("R8::dyn"),
        s.call(&call("R8::subtype", &[("", type_object(&m.name))]))
    );

    /// `type_matrix()` is given a struct as its element type.
    MatrixOfStruct = "matrix_of_struct" {
        /// The struct's qualified name.
        name: String,
    }
    |m, s| format!(
        "A matrix whose columns are a struct's fields is {}.",
        s.call(&call("R8::matrix", &[("of", type_object(&m.name))]))
    );

    /// `type_table()` is given a struct as its columns.
    TableOfStruct = "table_of_struct" {
        /// The struct's qualified name.
        name: String,
    }
    |m, s| format!(
        "A table whose columns are a struct's fields is {}.",
        s.call(&call("R8::table", &[("of", type_object(&m.name))]))
    );

    /// A generic is declared under the name of an S3 generic of another
    /// package, whose methods `implement()` declares.
    GenericExists = "generic_exists" {
        /// The generic's name.
        name: String,
        /// The package of the S3 generic.
        package: String,
        /// The S3 generic's parameters.
        formals: Vec<String>,
    }
    |m, s| {
        let parameters: Vec<(&str, Option<CallExpr>)> =
            m.formals.iter().map(|f| (f.as_str(), None)).collect();
        format!(
            "`{}` is a generic of '{}'; declare its method for a type with {}",
            m.name,
            m.package,
            s.call(&method(
                &m.name,
                &[type_object("Type")],
                function_literal(&parameters, elided())
            ))
        )
    };

    /// A method of `print()` is declared for a type, which implements R8's
    /// trait `Print`.
    PrintImplemented = "info_print_implemented" {
        /// The name of the type, written as its type object.
        type_name: Option<String>,
    }
    |m, s| {
        let t = type_label(&m.type_name);
        format!(
            "{} implements R8's `Print` trait: {} calls this function and returns its argument invisibly. {} and the `Display` trait keep their own text; {} sets it.",
            s.call(&call(
                "R8::implement",
                &[("", variable("print")), ("", t.clone())]
            )),
            s.function("base::print"),
            s.function("base::format"),
            s.call(&call("R8::implement", &[("", variable("format")), ("", t)]))
        )
    };

    /// `implement()` is given a value that is no function as its generic.
    ImplementGenericInvalid = "implement_generic_invalid" {
        /// The name of the method's type, where the call names one type,
        /// written as its type object.
        type_name: Option<String>,
    }
    |m, s| format!(
        "{} takes a generic, written as its name: {}",
        s.function("R8::implement"),
        s.call(&method(
            "describe",
            &[type_label(&m.type_name)],
            function_literal(&[("x", None)], elided())
        ))
    );

    /// `implement()` is given a generic whose methods R8 holds for itself.
    ImplementGenericRefused = "implement_generic_refused" {
        /// Why R8 holds the generic's methods.
        refused: GenericRefused,
        /// The name of the method's type, where the call names one type,
        /// written as its type object.
        type_name: Option<String>,
    }
    |m, s| {
        let reason = match m.refused {
            GenericRefused::Read => "R8 reads the fields of a value through it".to_string(),
            GenericRefused::Write => "R8 validates every change to a value through it".to_string(),
            GenericRefused::Equality => format!(
                "equality of values is {}, with which {} agrees",
                s.function("R8::equal"),
                s.function("R8::hash")
            ),
            GenericRefused::Order => format!(
                "comparisons use the PartialOrd trait; {} defines the order",
                s.call(&method(
                    "R8::partial_cmp",
                    &[type_label(&m.type_name)],
                    function_literal(&[("x", None), ("y", None)], elided())
                ))
            ),
            GenericRefused::Operator => {
                "operators on R8 values are not implemented by types".to_string()
            }
        };
        format!(
            "{} does not declare this method: {reason}.",
            s.function("R8::implement")
        )
    };

    /// `implement()` is given `r8convert()` or `r8converter()` as its generic.
    ImplementGenericConvert = "implement_generic_convert" {
        /// The name of the method's type, where the call names one type,
        /// written as its type object.
        type_name: Option<String>,
    }
    |m, s| {
        let t = type_label(&m.type_name);
        format!(
            "A conversion is a method of the target's converter: {}, then {} declares the conversion from {} to Target, as {} does.",
            s.call(&assign(
                "as_target",
                call("R8::converter", &[("", type_object("Target"))])
            )),
            s.call(&method(
                "as_target",
                std::slice::from_ref(&t),
                function_literal(&[("x", None)], elided())
            )),
            s.call(&t),
            s.call(&call(
                "R8::impl",
                &[
                    ("", call("R8::From", &[("", variable("source"))])),
                    ("", type_object("Target")),
                    ("", elided()),
                ]
            ))
        )
    };

    /// `implement()` is given `nrow()` or `ncol()`, which follow `dim()`.
    ImplementFollowsDim = "implement_follows_dim" {
        /// The name of the method's type, where the call names one type,
        /// written as its type object.
        type_name: Option<String>,
    }
    |m, s| format!(
        "{} and {} follow {}; {} defines them.",
        s.function("base::nrow"),
        s.function("base::ncol"),
        s.function("base::dim"),
        s.call(&method(
            "dim",
            &[type_label(&m.type_name)],
            function_literal(&[("x", None)], elided())
        ))
    );

    /// `type_matrix(of = )` or `type_table(of = )` is given another argument.
    OfWithArguments = "of_with_arguments" {
        /// The qualified name of the type constructor.
        constructor: String = "fn",
    }
    |m, s| format!(
        "{} takes its columns from the struct and no other argument.",
        s.call(&call(&m.constructor, &[("of", hole("struct"))]))
    );

    /// A list of a declaration's members is not a list.
    MembersNotList = "members_not_list" {
        /// The argument that holds the members.
        what: String,
        /// The name of the declaration, where it has one.
        owner: Option<String>,
        /// The kind of the declaration.
        owner_kind: MembersOwner,
    }
    |m, s| format!(
        "`{}` of {} is a named list.",
        m.what,
        m.owner_kind.text(m.owner.as_deref())
    );

    /// A list of a declaration's members has a member without a name.
    MembersUnnamed = "members_unnamed" {
        /// The argument that holds the members.
        what: String,
        /// The name of the declaration, where it has one.
        owner: Option<String>,
        /// The kind of the declaration.
        owner_kind: MembersOwner,
    }
    |m, s| format!(
        "Every member of `{}` of {} is named: {}.",
        m.what,
        m.owner_kind.text(m.owner.as_deref()),
        s.call(&call("base::list", &[("name", elided())]))
    );

    /// A list of a declaration's members names a member twice.
    MembersNamedTwice = "members_named_twice" {
        /// The argument that holds the members.
        what: String,
        /// The name of the declaration, where it has one.
        owner: Option<String>,
        /// The kind of the declaration.
        owner_kind: MembersOwner,
        /// The names given twice.
        dup: Vec<String>,
    }
    |m, s| format!(
        "`{}` of {} names `{}` twice.",
        m.what,
        m.owner_kind.text(m.owner.as_deref()),
        m.dup.join("`, `")
    );

    /// A value was made under another declaration of its type than the
    /// registered one.
    DeclarationChanged = "declaration_changed" {
        /// The value, as the call holds it.
        subject: ChangedValue,
        /// What differs between the declarations.
        message: String,
    }
    |m, s| format!("{}.", changed(m.subject.text(), &m.message));

    /// An argument of a dispatched call is made under another declaration of
    /// its type than the registered one.
    DeclarationChangedDispatch = "declaration_changed_dispatch" {
        /// The qualified name of the generic or the trait called.
        trait_name: String,
        /// The method called.
        method: String,
        /// What differs between the declarations.
        message: String,
    }
    |m, s| {
        let subject = format!("An {}", dispatched_argument(&m.trait_name, &m.method));
        format!("{}.", changed(&subject, &m.message))
    };

    /// `impl()` of a trait method that dispatches on several arguments is
    /// given `target`.
    ImplTargetForSeveral = "impl_target_for_several" {
        /// The trait's qualified name.
        name: String,
        /// The dispatched arguments of its method.
        dispatch: Vec<String>,
    }
    |m, s| impl_targets_text(s, "`target` is the type of a trait of one dispatched argument", &m.name, &m.dispatch);

    /// `targets` of `impl()` of a trait method that dispatches on several
    /// arguments is not a named list of types.
    ImplTargetsInvalid = "impl_targets_invalid" {
        /// The trait's qualified name.
        name: String,
        /// The dispatched arguments of its method.
        dispatch: Vec<String>,
    }
    |m, s| impl_targets_text(s, "`targets` is a named list of types", &m.name, &m.dispatch);

    /// `impl()` of a trait method that dispatches on one argument is given
    /// `targets`.
    ImplTargetsForOne = "impl_targets_for_one" {
        /// The trait's qualified name.
        name: String,
        /// The dispatched argument of its method.
        dispatch: String,
    }
    |m, s| {
        let lead = format!(
            "`targets` names the types of several dispatched arguments; `{}` dispatches on `{}` alone",
            m.name, m.dispatch
        );
        impl_target_text(s, &lead, &m.name)
    };

    /// `target` of `impl()` is not a type.
    ImplTargetInvalid = "impl_target_invalid" {
        /// The trait's qualified name.
        name: String,
    }
    |m, s| impl_target_text(s, "`target` is one R8 type object or a class", &m.name);

    /// A method's formals differ from its generic's parameters.
    MethodFormals = "method_formals" {
        /// The generic or the trait method, or what the method implements.
        label: String,
        /// Whether the generic takes `...`.
        dots: bool,
        /// The generic's parameters; none for a primitive that states none.
        formals: Vec<String>,
    }
    |m, s| format!(
        "The method of `{}{}{}).",
        m.label,
        if m.formals.is_empty() {
            "` takes the value that the generic dispatches on as its first parameter: function(x"
        } else if m.dots {
            "` takes the generic's parameters first, `...` included, and may add named ones: function("
        } else {
            "` takes exactly the generic's parameters: function("
        },
        m.formals.join(", ")
    );

    /// A table type is given a method of a generic by which R8's own methods
    /// read a table, such as `[`.
    TableMethodReserved = "table_method_reserved" {
        /// The generic's name.
        name: String,
        /// The table type's qualified name.
        type_name: String,
    }
    |m, s| format!(
        "The method of `{}` for the table type `{}` is R8's own, by which R8 reads the rows and the columns of every table; a method of another generic reads the type in its own way.",
        m.name,
        m.type_name
    );

    /// `implement()` with a return type is given a generic that declares
    /// none.
    MethodReturnType = "method_return_type" {
        /// Whether the generic is a converter.
        converter: bool,
    }
    |m, s| format!(
        "A method's return type fits the one its R8 generic declares; {}",
        if m.converter {
            "a conversion returns a value of the converter's target."
        } else {
            "this generic declares none."
        }
    );

    /// `implement()` declares a method on a class of another class system
    /// for a generic that is not R8's.
    MethodOtherSystem = "method_other_system" {
        /// The generic's package, where it has one.
        package: Option<String>,
        /// The generic's name, where it has one.
        name: Option<String>,
    }
    |m, s| format!(
        "A method on a class of another class system is declared for an R8 generic or trait; a method of `{}{}{}` for a class R8 did not declare belongs to the package of the generic or of the class.",
        m.package.as_deref().unwrap_or_default(),
        if m.package.is_some() { "::" } else { "" },
        m.name.as_deref().unwrap_or("this generic")
    );

    /// A method gives a parameter of its generic a default.
    MethodDefault = "method_default" {
        /// The generic or the trait method.
        label: String,
        /// The parameter.
        param: String,
        /// The default, as the method writes it.
        default: Source,
        /// Whether the generic gives the parameter a type.
        typed: bool,
    }
    |m, s| {
        let p = &m.param;
        format!(
            "The method of `{}` gives `{p}` a default, which belongs to the generic: {} in its {}.",
            m.label,
            if m.typed {
                format!("`default = {}` in the type of `{p}`", m.default)
            } else {
                format!("`{p} = {}`", m.default)
            },
            s.function("R8::params")
        )
    };

    /// A method adds the parameter `verbosity`, which its generic does not
    /// declare.
    MethodVerbosity = "method_verbosity" {
        /// The generic or the trait method.
        label: String,
    }
    |m, s| format!(
        "The method of `{}` adds a parameter `verbosity`, which governs R8's messages of a call and which its generic does not declare: `{}` in the generic's {}.",
        m.label,
        named_argument(
            s,
            "verbosity",
            &call(
                "R8::arg",
                &[
                    (
                        "",
                        call(
                            "R8::integer",
                            &[("min", CallExpr::Integer(0)), ("whole_doubles", CallExpr::Logical(true))]
                        )
                    ),
                    ("", CallExpr::Integer(1)),
                ]
            )
        ),
        s.function("R8::params")
    );

    /// A trait declares a method whose name R8 reserves.
    MethodNameReserved = "method_name_reserved" {
        /// The method's name.
        reserved: String,
        /// The trait of R8 that defines the method for a type, where one
        /// does.
        trait_name: Option<String>,
    }
    |m, s| format!(
        "The method name `{}` is reserved for R8{}.",
        m.reserved,
        m.trait_name
            .as_ref()
            .map(|t| format!(
                "; a type defines it with {} or {}",
                s.call(&call(
                    "R8::impl",
                    &[("", type_object(t)), ("target", type_object("Type")), ("", elided())]
                )),
                s.call(&call(
                    "R8::implement",
                    &[("", variable(&m.reserved)), ("", type_object("Type"))]
                ))
            ))
            .unwrap_or_default()
    );

    /// A trait method that maps an existing S3 generic declares a type, a
    /// default, or a return type.
    S3MethodTyped = "s3_method_typed" {
        /// The method's name.
        method: String,
        /// The package of the existing generic.
        package: String,
        /// The first parameter with a type or a default, where one has.
        param: Option<String>,
        /// Whether that parameter has a type.
        typed: bool,
    }
    |m, s| format!(
        "Method `{}` is an S3 method of `{}::{}`, whose own arguments and whose methods' own defaults apply; {}.",
        m.method,
        m.package,
        m.method,
        match &m.param {
            None => "it declares no return type".to_string(),
            Some(p) => format!(
                "its parameter `{p}` takes no {}",
                if m.typed { "type" } else { "default" }
            ),
        }
    );

    /// An impl of `From(source)` for a type that `source` extends.
    FromReserved = "from_reserved" {
        /// The source's qualified name.
        source: String,
        /// The target's qualified name.
        type_name: String,
    }
    |m, s| format!(
        "`{}` extends `{}`, so {} upcasts it; an impl of {} for `{}` is reserved.",
        m.source,
        m.type_name,
        s.function("R8::convert"),
        s.call(&call("R8::From", &[("", type_object(&m.source))])),
        m.type_name
    );

    /// An impl for a host class omits a method that the class has already.
    HostMethodExists = "host_method_exists" {
        /// The class.
        class_name: String,
        /// The method.
        method: String,
        /// The package of the class's method, where it has one.
        package: Option<String>,
        /// The trait's qualified name.
        trait_name: String,
    }
    |m, s| {
        let (class, method) = (&m.class_name, &m.method);
        format!(
            "`{class}` has a method of `{method}`{}; the impl of `{}` for `{class}` omits `{method}` and takes that method, since registering another would replace it for every caller.",
            m.package
                .as_ref()
                .map(|p| format!(" in '{p}'"))
                .unwrap_or_default(),
            m.trait_name
        )
    };

    /// An impl takes a method from its host class, which has no method of the
    /// name in this session. Where the package of the class is not loaded, the
    /// method may be defined there, and loading it is the suggestion; where it
    /// is loaded, the method is gone, and the impl defines it. A class that
    /// states no package gets both.
    /// spec: R8/class-system#traits-equality-and-conformance-in-r
    HostMethodMissing = "host_method_missing" {
        /// The class.
        class_name: String,
        /// The method.
        method: String,
        /// The trait's qualified name.
        trait_name: String,
        /// The package of the class, where the impl states one.
        package: Option<String>,
        /// Whether that package is loaded.
        loaded: bool,
    }
    |m, s| format!(
        "The impl of `{}` for `{}` takes `{}` from the class, which has no method of it.",
        m.trait_name, m.class_name, m.method
    ),
    suggests {
        let define = format!("define `{}` in the impl, and install its package again", m.method);
        match &m.package {
            Some(p) if !m.loaded => vec![format!("load `{p}` before this one")],
            Some(_) => vec![define],
            None => vec![
                "load the package that defines the method before this one".to_string(),
                define,
            ],
        }
    };

    /// A struct and its parent differ in where their values are stored.
    StorageDiffers = "storage_differs" {
        /// The struct's name.
        name: String,
        /// The parent's qualified name.
        parent: String,
        /// Whether the parent is Rust-stored.
        parent_rust: bool,
    }
    |m, s| format!(
        "`{}` and its parent `{}` are both Rust-stored or both R-stored; set `storage = {}`.",
        m.name,
        m.parent,
        string_literal(s, if m.parent_rust { "rust" } else { "r" })
    );

    /// A declaration's problems, one line each: its message, its code and
    /// path, and the expression at the path where it is in a rule. A name
    /// that is no field in scope, no typed parameter, or no column of the
    /// table, which may be a variable of the caller, adds `val(name)`. Each
    /// fact but `qname` holds one element for each problem.
    /// spec: R8/class-system#rules
    DeclarationFailed = "declaration_failed" {
        /// The declaration's qualified name.
        qname: String,
        /// The message of each problem.
        messages: Vec<String>,
        /// Its code.
        codes: Vec<String>,
        /// Its path.
        paths: Vec<String>,
        /// The expression at its path as the host writes it, `""` where the
        /// path is in no rule.
        wheres: Vec<String>,
        /// The trait's method that its path is in, `""` for a path in none.
        methods: Vec<String>,
        /// The name that a rule reads and that is no field in scope, no typed
        /// parameter, or no column of the table, of an identifier's form
        /// ([`crate::rules::Fault::variable`]), `""` for another problem.
        variables: Vec<String>,
    }
    same_lengths(messages, codes, paths, wheres, methods, variables)
    |m, s| {
        let lines: Vec<String> = m
            .messages
            .iter()
            .zip(&m.codes)
            .zip(&m.paths)
            .zip(&m.wheres)
            .zip(&m.methods)
            .zip(&m.variables)
            .map(|(((((message, code), path), w), method), name)| {
                let mut text = message.clone();
                // A rule of the declaration reads its fields.
                if path.starts_with("/rules/") {
                    text = text.replace(
                        "is not a field in scope",
                        &format!("is not a field of `{}`", m.qname),
                    );
                }
                if !name.is_empty() {
                    text.push_str(&format!(
                        "; if `{name}` is an R variable, write `{}`",
                        s.call(&call("R8::val", &[("", variable(name))]))
                    ));
                }
                let mut line = one_line(format!("- {}", crate::ir::problem_line_in(&text, code, path, s)));
                if !w.is_empty() {
                    line.push_str(&format!("\n  in `{}`", one_line(w.clone())));
                }
                if !method.is_empty() {
                    line.push_str(&format!("\n  in the method `{}`", one_line(method.clone())));
                }
                line
            })
            .collect();
        format!("Declaration of `{}` failed:\n{}", one_line(m.qname.clone()), lines.join("\n"))
    };

    /// A converter's method is declared for an object that names no class.
    ConverterSourceInvalid = "converter_source_invalid" {
        /// The converter's target, by its qualified name.
        name: String,
    }
    |m, s| format!(
        "A converter's method is declared for the class of `x`: an R8 type object, a class name, {}, or an S4 class object, such as {}",
        s.function("R8::host_class"),
        s.call(&method(
            &format!("as_{}", short_name(&m.name).to_lowercase()),
            &[CallExpr::Text("character".to_string())],
            function_literal(&[("x", None)], elided())
        ))
    );

    /// A type object given to a declaration in an argument that takes
    /// another kind: as `columns` of `new_table_type()` or `fields` of
    /// `new_struct()`, which take a named list, or as `like`, which takes a
    /// table type.
    CopySourceKind = "copy_source_kind" {
        /// The argument that holds the type object: `like`, `columns`, or
        /// `fields`.
        arg: String,
        /// The declared type's name.
        name: String,
        /// The type object's qualified name; none for a field type.
        source: Option<String>,
        /// The type object's kind: `struct`, `enum`, `table`, or the kind of
        /// a field type.
        kind: String,
    }
    |m, s| {
        let what = copied(&m.source);
        let a = if m.kind.starts_with(['a', 'e', 'i', 'o', 'u']) { "an" } else { "a" };
        if m.arg == "like" {
            return format!("`like` of `{}` is a table type; {what} is {a} {}.", m.name, m.kind);
        }
        let takes = match (m.arg.as_str(), m.kind.as_str()) {
            ("columns", "table") => {
                format!(", which {} takes as `like`", s.function("R8::new_table_type"))
            }
            ("fields", "struct") => ", and `extends` gives a new struct its fields".to_string(),
            _ => String::new(),
        };
        format!("`{}` of `{}` is a named list; {what} is {a} {}{takes}.", m.arg, m.name, m.kind)
    };

    /// `like` of `new_table_type()` holds rules that the call does not
    /// state, which the copy of its columns leaves out.
    CopyOmitsRules = "copy_omits_rules" {
        /// The declared type's name.
        name: String,
        /// The copied type's qualified name; none for a table type of
        /// `type_table()`.
        source: Option<String>,
        /// The number of its rules.
        rules: i64,
    }
    |m, s| format!(
        "`like` of `{}` is {}, which holds {} {}, and {} copies its columns alone; state the rules in the call, as `{}` for none.",
        m.name,
        copied(&m.source),
        m.rules,
        if m.rules == 1 { "rule" } else { "rules" },
        s.function("R8::new_table_type"),
        named_argument(s, "rules", &call("list", &[]))
    );

    /// `like` of `new_table_type()` is open to other columns, and the call
    /// does not state `open`, which the copy of its columns leaves out.
    CopyOmitsOpen = "copy_omits_open" {
        /// The declared type's name.
        name: String,
        /// The copied type's qualified name; none for a table type of
        /// `type_table()`.
        source: Option<String>,
    }
    |m, s| format!(
        "`like` of `{}` is {}, which is open to other columns, and {} copies its columns alone; state `{}` or `{}` in the call.",
        m.name,
        copied(&m.source),
        s.function("R8::new_table_type"),
        named_argument(s, "open", &logical(true)),
        named_argument(s, "open", &logical(false))
    );

    /// Names of `columns` of `new_table_type()` that `like` declares.
    ColumnDeclaredTwice = "column_declared_twice" {
        /// The declared type's name.
        name: String,
        /// The copied type's qualified name; none for a table type of
        /// `type_table()`.
        source: Option<String>,
        /// The names, in the order of `columns`.
        columns: Vec<String>,
    }
    |m, s| {
        let listed = and_list(&listed_names(&m.columns, s));
        let what = copied(&m.source);
        if m.columns.len() == 1 {
            format!(
                "Column {listed} of `{}` is declared twice, by `like`, {what}, and by `columns`; remove it from `columns`, or give it another name.",
                m.name
            )
        } else {
            format!(
                "Columns {listed} of `{}` are declared twice, by `like`, {what}, and by `columns`; remove them from `columns`, or give them other names.",
                m.name
            )
        }
    };
}

/// The type object that a declaration copies: its qualified name in
/// backticks, or `the type object` for a type of a constructor.
fn copied(source: &Option<String>) -> String {
    source
        .as_ref()
        .map_or_else(|| "the type object".to_string(), |q| format!("`{q}`"))
}

/// The text of an impl of a trait method that dispatches on several
/// arguments, given `target` or `targets` that is not a named list of types:
/// `lead`, then the call that names a type for each dispatched argument.
fn impl_targets_text(s: &dyn Syntax, lead: &str, name: &str, dispatch: &[String]) -> String {
    let targets: Vec<(&str, CallExpr)> = dispatch
        .iter()
        .zip(["A", "B", "C"])
        .map(|(d, t)| (d.as_str(), type_object(t)))
        .collect();
    format!(
        "{lead}; `{name}` dispatches on `{}`: {} names a type for each dispatched argument that the impl specializes.",
        dispatch.join("` and `"),
        s.call(&call(
            "R8::impl",
            &[
                ("", type_object(name)),
                ("targets", call("list", &targets)),
                ("methods", elided()),
            ]
        ))
    )
}

/// The text of an impl of a trait method that dispatches on one argument,
/// given `targets` or a `target` that is not a type: `lead`, then the call
/// that implements it for one type.
fn impl_target_text(s: &dyn Syntax, lead: &str, name: &str) -> String {
    format!(
        "{lead}: {} implements it for `Type`.",
        s.call(&call(
            "R8::impl",
            &[
                ("", type_object(name)),
                ("target", type_object("Type")),
                ("methods", elided()),
            ]
        ))
    )
}

/// A stale type as a message names it: a type whose parent has changed since the
/// type was declared, or whose parent is stale itself.
/// spec: R8/class-system#inheritance
pub(crate) struct StaleNames<'a> {
    /// The type's qualified name.
    pub(crate) type_name: &'a str,
    /// The ancestor that changed.
    pub(crate) changed: &'a str,
    /// The stale types between them, the type's parent first; none where the
    /// parent changed.
    pub(crate) through: &'a [String],
}

impl StaleNames<'_> {
    /// What a stale type is, without a period.
    pub(crate) fn fact(&self) -> String {
        let (t, changed) = (self.type_name, self.changed);
        if self.through.is_empty() {
            return format!(
                "`{t}` is out of date: its parent `{changed}` has changed since `{t}` was declared"
            );
        }
        format!(
            "`{t}` is out of date: `{changed}`, which it extends through {}, has changed",
            and_list(&backticked(self.through.iter()))
        )
    }

    /// What to do about it, without a period: the types to declare again, each
    /// parent before its child.
    pub(crate) fn repair(&self) -> String {
        let t = self.type_name;
        // The namespace `global` belongs to the session, and no package.
        let of_package = |q: &str| !q.starts_with("global::");
        if self.through.is_empty() {
            let or = if of_package(t) {
                ", or reinstall the package that declares it"
            } else {
                ""
            };
            return format!("declare `{t}` again{or}");
        }
        let first = backticked(self.through.iter().rev());
        let comma = if first.len() > 1 { "," } else { "" };
        let or = if of_package(t) || self.through.iter().any(|q| of_package(q)) {
            ", or reinstall the packages that declare them"
        } else {
            ""
        };
        format!(
            "declare {}{comma} and then `{t}` again{or}",
            first.join(", ")
        )
    }

    /// The fact and the repair as two sentences, without the last period: the
    /// reason of a validator's `type_stale`.
    pub(crate) fn clause(&self) -> String {
        let repair = self.repair();
        let (first, rest) = repair.split_at(1);
        format!("{}. {}{rest}", self.fact(), first.to_uppercase())
    }

    /// [`StaleNames::clause`] with its last period: the refusal of a
    /// declaration or of a dispatched call that names the type.
    pub(crate) fn text(&self) -> String {
        format!("{}.", self.clause())
    }
}

/// The names `names`, each in backticks.
fn backticked<'a>(names: impl Iterator<Item = &'a String>) -> Vec<String> {
    names.map(|n| format!("`{n}`")).collect()
}

/// The type object of the type `name`, or `Type` where a message names no
/// type.
fn type_label(name: &Option<String>) -> CallExpr {
    type_object(name.as_deref().unwrap_or("Type"))
}

/// Why R8 holds the methods of a generic for itself, the fact `refused` of
/// `implement_generic_refused`, as the host gives it: `"read"`, `"write"`,
/// `"equality"`, `"order"`, or `"operator"`.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum GenericRefused {
    /// R8 reads a value's fields through the generic, such as `$`.
    Read,
    /// R8 validates every change to a value through the generic, such as
    /// `$<-`.
    Write,
    /// The generic is `==` or `!=`, which `r8equal()` defines.
    Equality,
    /// The generic is a comparison, which the trait `PartialOrd` defines.
    Order,
    /// The generic is an arithmetic or a logical operator.
    Operator,
}

impl Fact for GenericRefused {
    fn read(src: &dyn FactSource, name: &str) -> Result<Self, FactError> {
        match src.string(name)?.as_str() {
            "read" => Ok(GenericRefused::Read),
            "write" => Ok(GenericRefused::Write),
            "equality" => Ok(GenericRefused::Equality),
            "order" => Ok(GenericRefused::Order),
            "operator" => Ok(GenericRefused::Operator),
            _ => Err(FactError::new(src.key(), name, FactProblem::Unknown)),
        }
    }
}

/// Where the function is that a call of one of R8's words finds in place of
/// R8's, the fact `holder` of `word_ambiguous`. A host gives a kind, or a kind
/// and a name joined by `:`: `"package"`, `"package:demo"`,
/// `"namespace:demo"`, `"global"`, `"local"`, or `"attached:helpers"`.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum WordHolder {
    /// Another package, by its name where the host knows it.
    Package(Option<String>),
    /// The package whose code makes the call.
    Namespace(String),
    /// The global environment.
    Global,
    /// The frame of a function, or another environment of the calling code.
    Local,
    /// A list or an environment that the caller attached, by its name.
    Attached(String),
}

impl WordHolder {
    /// `(noun, word) -> phrase`: the function or the object `word`, by where it
    /// is, such as "the function `rule()` of the package 'cli'".
    fn found(&self, noun: &str, word: &str) -> String {
        match self {
            WordHolder::Package(Some(p)) => format!("the {noun} `{word}` of the package '{p}'"),
            WordHolder::Package(None) => format!("the {noun} `{word}` of another package"),
            WordHolder::Namespace(p) => format!("the {noun} `{word}` of your package '{p}'"),
            WordHolder::Global => {
                format!("the {noun} `{word}` that you defined in the global environment")
            }
            WordHolder::Local => {
                format!("your own {noun} `{word}`, defined in the function that contains this call")
            }
            WordHolder::Attached(name) => {
                format!("the {noun} `{word}` of '{name}', which you attached")
            }
        }
    }

    /// `(name, whether R8's is a function, corrected call) -> suggestion`: R8's
    /// function or trait `name` in place of the one that the refused call finds
    /// here: the corrected call, or, without one, the qualified name.
    /// spec: rule r8-words-in-r8-calls
    pub fn hint(&self, name: &str, function: bool, call: Option<CallExpr>) -> Suggestion {
        let (word, noun, purpose) = match function {
            true => ([name, "()"].concat(), "function", "call R8's function"),
            false => (name.to_string(), "object", "use R8's trait"),
        };
        let gloss = format!("to {purpose}: this call finds {}", self.found(noun, &word));
        match call {
            Some(c) => Suggestion::call(c, gloss),
            None => Suggestion::words(format!("write `R8::{word}` {gloss}")),
        }
    }
}

/// What of R8's a refused argument names, in which another's may stand.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum HintedWords {
    /// A trait, by its name alone.
    Trait,
    /// Calls of the constructors of types.
    Type,
}

/// `code -> (argument, function, what it names)`: the refusals that take the
/// suggestion [`WordHolder::hint()`], each of an argument that is plain code of
/// the host or in which the host does not look for R8's words; `function` is the
/// one whose argument that is, where others that raise the code look for them.
/// spec: rule r8-words-in-r8-calls
pub fn hinted_argument(code: &str) -> Option<(&'static str, Option<&'static str>, HintedWords)> {
    Some(match code {
        "dyn_of_invalid" | "not_trait" => ("trait", None, HintedWords::Trait),
        "not_rules_holder" => ("x", None, HintedWords::Type),
        "not_table_type" => ("type", Some("R8::validate"), HintedWords::Type),
        "not_column_types" => ("types", Some("R8::set"), HintedWords::Type),
        _ => return None,
    })
}

impl Fact for WordHolder {
    fn read(src: &dyn FactSource, name: &str) -> Result<Self, FactError> {
        let given = src.string(name)?;
        match given.split_once(':').unwrap_or((&given, "")) {
            ("package", "") => Ok(WordHolder::Package(None)),
            ("package", p) => Ok(WordHolder::Package(Some(p.to_string()))),
            ("namespace", p) => Ok(WordHolder::Namespace(p.to_string())),
            ("global", "") => Ok(WordHolder::Global),
            ("local", "") => Ok(WordHolder::Local),
            ("attached", l) => Ok(WordHolder::Attached(l.to_string())),
            _ => Err(FactError::new(src.key(), name, FactProblem::Unknown)),
        }
    }
}

/// The kind of a declaration whose members a list holds, the fact
/// `owner_kind` of the messages of members, as the host gives it: `"named"`
/// for a declaration of a name (a type, a trait, or a table type), and
/// `"variant"` for a variant of an enum. The core's builder of impls alone names
/// an impl.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum MembersOwner {
    /// A declaration of a name.
    Named,
    /// A variant of an enum.
    Variant,
    /// An impl.
    Impl,
}

impl MembersOwner {
    /// The declaration as a sentence names it: its name in backticks, `a
    /// variant`, or `an impl`.
    fn text(self, name: Option<&str>) -> String {
        match self {
            MembersOwner::Named => format!("`{}`", name.unwrap_or_default()),
            MembersOwner::Variant => "a variant".to_string(),
            MembersOwner::Impl => "an impl".to_string(),
        }
    }
}

impl Fact for MembersOwner {
    fn read(src: &dyn FactSource, name: &str) -> Result<Self, FactError> {
        match src.string(name)?.as_str() {
            "named" => Ok(MembersOwner::Named),
            "variant" => Ok(MembersOwner::Variant),
            _ => Err(FactError::new(src.key(), name, FactProblem::Unknown)),
        }
    }
}

/// The sentence of `declaration_changed` and `declaration_changed_dispatch`
/// without its end: `subject` is made under another declaration, as
/// `message` states.
fn changed(subject: &str, message: &str) -> String {
    format!("{subject} is {message}")
}

/// An argument of a dispatched call, by the trait and the method called.
fn dispatched_argument(trait_name: &str, method: &str) -> String {
    format!("argument of the call of `{trait_name}` (method `{method}`)")
}

/// `(refusal, trait, method) -> refusal`: the refusal of a value that is an
/// argument of a call dispatched on it, which a line after those of the refusal
/// states with the trait and the method.
/// spec: R8/class-system#rust-impls-and-rust-stored-types-rtemis-r8-api
pub fn refused_at_dispatch(mut d: Diagnostic, trait_name: &str, method: &str) -> Diagnostic {
    let line = format!("  in an {}", dispatched_argument(trait_name, method));
    d.detail = Some(match d.detail {
        Some(lines) => format!("{lines}\n{line}"),
        None => line,
    });
    d
}

/// The value of another declaration, the fact `subject` of
/// `declaration_changed`, as the host gives it: `"value"` for a value that a
/// call reads, and `"compared"` for one that `r8equal()` compares.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum ChangedValue {
    /// A value that a call reads.
    Value,
    /// A value that `r8equal()` compares.
    Compared,
}

impl ChangedValue {
    /// The value as the sentence's subject names it.
    fn text(self) -> &'static str {
        match self {
            ChangedValue::Value => "The value",
            ChangedValue::Compared => "A value that is compared",
        }
    }
}

impl Fact for ChangedValue {
    fn read(src: &dyn FactSource, name: &str) -> Result<Self, FactError> {
        match src.string(name)?.as_str() {
            "value" => Ok(ChangedValue::Value),
            "compared" => Ok(ChangedValue::Compared),
            _ => Err(FactError::new(src.key(), name, FactProblem::Unknown)),
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::diagnostic::messages::Message;
    use crate::problem::{Neutral, RSyntax};

    /// `s3_method_formals` states a prefix for a generic with `...` and the
    /// whole list for one without, as R's check of a trait method applies
    /// them (`formals_fit()`).
    #[test]
    fn an_s3_method_takes_exactly_the_formals_of_a_generic_without_dots() {
        let text = |formals: &[&str], s: &dyn Syntax| {
            S3MethodFormals {
                method: "dim".to_string(),
                package: "base".to_string(),
                formals: formals.iter().map(|f| f.to_string()).collect(),
            }
            .text(s)
        };
        assert_eq!(
            text(&["x"], &RSyntax),
            "Method `dim` is an S3 method of `base::dim`, so its arguments are exactly (x)."
        );
        assert_eq!(
            text(&["object", "..."], &Neutral),
            "Method `dim` is an S3 method of `base::dim`, so its arguments begin with (object, ...)."
        );
    }
}
