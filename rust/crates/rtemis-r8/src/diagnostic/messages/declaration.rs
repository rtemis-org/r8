//! The messages of declarations: a generic, a trait, a method, an impl, a
//! host class, a parameter, and a struct type that its call declares
//! otherwise than R8 takes it.
//!
//! spec: R8/cleanup#typed-messages

use super::messages;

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

    /// The first parameter of a generic is `...` or `*`.
    ParamsFirstNotName = "params_first_not_name" {}
    |m, s| "The first parameter is the value dispatched on, a name; \"*\" and \"...\" follow it.".to_string();

    /// A parameter is declared twice.
    ParamDeclaredTwice = "param_declared_twice" {
        /// The parameter's name.
        nms: String,
    }
    |m, s| format!("Parameter `{}` is declared twice.", m.nms);

    /// A parameter's name begins with `.r8_`, the prefix of R8's names in a
    /// generic's frame.
    ParamNameReservedPrefix = "param_name_reserved_prefix" {
        /// The parameter's name.
        given: String,
    }
    |m, s| format!(
        "`{}` is reserved: the names that begin with `.r8_` are those of R8 in a generic's frame.",
        m.given
    );

    /// A parameter's name is not a syntactic name of R.
    ParamNameInvalid = "param_name_invalid" {
        /// The parameter's name.
        given: String,
    }
    |m, s| format!(
        "`{}` is not a parameter's name, a syntactic R name.",
        m.given
    );

    /// A parameter's name is the name of a function that the body of a typed
    /// generic or function calls first.
    ParamNameReserved = "param_name_reserved" {
        /// The parameter's name.
        given: String,
    }
    |m, s| format!(
        "`{}` is reserved: the body of a typed generic or function calls `{}()` before its own code, and a parameter of that name would take its place.",
        m.given, m.given
    );

    /// The argument `typed` is neither `"mixed"` nor `"strict"`.
    TypedInvalid = "typed_invalid" {}
    |m, s| "`typed` is \"mixed\" or \"strict\".".to_string();
}
