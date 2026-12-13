//! The messages of declarations: a type, a trait, a generic, a method, an
//! impl, a host class, a typed function, and a dispatched position that its
//! call declares otherwise than R8 takes it.
//!
//! spec: R8/cleanup#typed-messages

use super::{GivenName, messages, string_literal};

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
        /// The generic that holds the trait.
        other: String,
        /// The trait's qualified name.
        qname: String,
    }
    |m, s| format!(
        "The generics `{}` and `{}` share the trait `{}`: the trait of a replacement generic `f<-` is `with_f`; name the generic otherwise.",
        m.method, m.other, m.qname
    );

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
        "The impl of `{}` for `{}` defines `{}`, which has no default.",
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
        m.name.why_not()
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

    /// A type is declared against an earlier declaration of its parent.
    TypeStaleDeclaration = "type_stale_declaration" {
        /// The type's qualified name.
        type_name: String = "type",
        /// The parent's qualified name.
        parent: String,
    }
    |m, s| type_stale(&m.type_name, &m.parent);

    /// A generic's body calls a function of base R that another function
    /// masks where the generic is declared.
    BaseMasked = "base_masked" {
        /// The function of base R.
        n: String,
        /// The generic's name.
        method: String,
    }
    |m, s| format!(
        "`{}` is masked where the generic `{}` is declared; a generic calls base R's `{}`, so the function that masks it takes another name.",
        m.n, m.method, m.n
    );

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

    /// The type of an impl is neither a type object, a class, nor a list of
    /// them.
    ImplTypeInvalid = "impl_type_invalid" {
        /// The trait method's name.
        name: String,
        /// Its dispatched arguments.
        dispatch: Vec<String>,
    }
    |m, s| format!(
        "`type` is an R8 type object or a class, or a list of them, one per dispatched argument of `{}` ({}).",
        m.name,
        m.dispatch.join(", ")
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
        /// The generic's arguments.
        formals: Vec<String>,
    }
    |m, s| format!(
        "Method `{}` is an S3 method of `{}::{}`, so its arguments begin with ({}).",
        m.method,
        m.package,
        m.method,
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
}

/// The text of a type declared against an earlier declaration of its parent,
/// a declaration or a dispatched call that reads it.
pub(crate) fn type_stale(type_name: &str, parent: &str) -> String {
    format!(
        "`{type_name}` was declared against an earlier declaration of `{parent}`; declare `{type_name}` again, or reload or reinstall the package that declares it [type_stale]."
    )
}
