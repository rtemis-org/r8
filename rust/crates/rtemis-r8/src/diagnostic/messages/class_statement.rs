//! The messages of the class statement by which Python declares a struct
//! (`class GBM(r8.Struct, namespace="demo")`), an enum (`r8.Enum`) with its variants
//! (`r8.Variant`), or a table type (`r8.Table`): the
//! annotation of a field or a column, its type, and the header of the class; and those
//! of the class's calls and of its values.

use super::{Fact, FactError, FactProblem, FactSource, ReceivedClause, Requirement, messages};
use crate::diagnostic::call::type_text;
use crate::diagnostic::{Diagnostic, Kind, Severity, Suggestion, one_line};
use crate::ir::FieldType;
use crate::message::more_items;
use crate::problem::{Syntax, and_list, or_list};
use crate::rules::ParseFault;

/// What a class statement declares, the fact `of`: `"struct"`, `"table"`, `"enum"`, or
/// `"variant"`.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Declares {
    /// A struct, a class of `r8.Struct`, whose annotations are its fields.
    Struct,
    /// A table type, a class of `r8.Table`, whose annotations are its columns.
    Table,
    /// An enum, a class of `r8.Enum`, whose nested classes are its variants.
    Enum,
    /// A variant, a class of `r8.Variant`, whose annotations are its fields.
    Variant,
}

impl Declares {
    /// The class's base.
    fn base(self) -> &'static str {
        match self {
            Declares::Struct => "r8.Struct",
            Declares::Table => "r8.Table",
            Declares::Enum => "r8.Enum",
            Declares::Variant => "r8.Variant",
        }
    }
    /// The word for what an annotation declares.
    fn member(self) -> &'static str {
        match self {
            Declares::Struct | Declares::Variant => "field",
            Declares::Table => "column",
            Declares::Enum => "variant",
        }
    }
    /// The word for what the class declares.
    fn kind(self) -> &'static str {
        match self {
            Declares::Struct => "struct",
            Declares::Table => "table type",
            Declares::Enum => "enum",
            Declares::Variant => "variant",
        }
    }
}

impl Fact for Declares {
    fn read(src: &dyn FactSource, name: &str) -> Result<Self, FactError> {
        match src.string(name)?.as_str() {
            "struct" => Ok(Declares::Struct),
            "table" => Ok(Declares::Table),
            "enum" => Ok(Declares::Enum),
            "variant" => Ok(Declares::Variant),
            _ => Err(FactError::new(src.key(), name, FactProblem::Unknown)),
        }
    }
}

/// `(class, types) -> refusal`: `declaration_changed`, where a class is called that was
/// declared with another declaration of its type, or of a type that it names, than the
/// registered one. A value of it would hold the earlier types, without a mark such as
/// `sensitive` that a later class statement adds. `types` names those that a later class
/// statement declares with a difference, none where it is the type of the class itself.
pub fn class_changed(class: &str, types: &[String]) -> Diagnostic {
    let named: Vec<_> = types.iter().map(|t| format!("`{t}`")).collect();
    let headline = match named.as_slice() {
        [] => format!("The class `{class}` was declared again after this one."),
        [one] => format!("`{class}` was declared with a {one} that was declared again later."),
        types => format!(
            "`{class}` was declared with {}, which were declared again later.",
            and_list(types)
        ),
    };
    let suggestion = match named.is_empty() {
        true => format!("use the newer `{class}`; import it again if this one came from an import"),
        false => format!(
            "declare `{class}` again, so that it takes the newer {}",
            and_list(&named)
        ),
    };
    Diagnostic {
        suggestions: vec![suggestion.into()],
        ..Diagnostic::new(
            "declaration_changed",
            Kind::OtherDeclaration,
            Severity::Error,
            headline,
        )
    }
    .checked()
}

messages! {
    /// The annotation of a field differs from the Python type as which its R8 type
    /// reads.
    FieldAnnotation = "field_annotation" {
        /// The name of the class.
        class: String,
        /// The field's name.
        name: String,
        /// The annotation as which the type reads.
        expected: String,
        /// The annotation given.
        given: String,
    }
    |m, s| {
        let (expected, given) = shown(&m.expected, &m.given);
        Requirement {
            subject: format!("The annotation of `{}.{}`", m.class, m.name),
            ..Requirement::must_be(s, "", format!("`{expected}`"))
        }
        .with_clause(ReceivedClause::Words(format!("`{given}`")))
    };

    /// A field or a column has a type and no annotation.
    FieldAnnotationMissing = "field_annotation_missing" {
        /// The name of the class.
        class: String,
        /// The field's name.
        name: String,
        /// The annotation as which the type reads.
        expected: String,
        /// The code of the type.
        code: String,
        /// The call is `r8.field()` or `r8.column()`, which states more than the type.
        more: bool,
        /// What the class declares.
        of: Declares,
    }
    |m, _s| format!("The {} `{}.{}` must have an annotation.", m.of.member(), m.class, m.name),
    suggests [{
        let value = match (m.more, m.of) {
            (false, Declares::Table) => format!("r8.column({})", m.code),
            (false, _) => m.code.clone(),
            (true, of) => format!("r8.{}({}, ...)", of.member(), m.code),
        };
        format!("write `{}: {} = {value}`", m.name, shown(&m.expected, "").0)
    }];

    /// A field or a column has an annotation, or a value, and no R8 type.
    FieldTypeMissing = "field_type_missing" {
        /// The name of the class.
        class: String,
        /// The field's name.
        name: String,
        /// The annotation given.
        given: String,
        /// The code of the value given in place of a type, where it is short.
        value: Option<String>,
        /// What the class declares.
        of: Declares,
    }
    |m, _s| format!(
        "The {} `{}.{}` must state its R8 type after `=`.",
        m.of.member(), m.class, m.name
    ),
    suggests [if m.of == Declares::Table {
        let cell = m.given.strip_prefix("r8.Vec[").and_then(|t| t.strip_suffix(']'));
        let cell = cell.unwrap_or(&m.given);
        match type_of_annotation(cell) {
            Some(ty) => format!("write `{}: r8.Vec[{cell}] = r8.column({ty})`", m.name),
            None => format!(
                "write a call such as `{}: r8.Vec[int] = r8.column(r8.type_integer())`",
                m.name
            ),
        }
    } else {
        let ty = type_of_annotation(&m.given);
        match (&m.value, ty) {
            (Some(v), Some(ty)) => format!("write `{}: {} = r8.field({ty}, default={v})`", m.name, m.given),
            (None, Some(ty)) => format!("write `{}: {} = {ty}`", m.name, m.given),
            (_, None) => format!("write a call such as `{}: int = r8.type_integer()`", m.name),
        }
    }];

    /// An annotation names something that is not defined.
    AnnotationUndefined = "annotation_undefined" {
        /// The name of the class.
        class: String,
        /// The field's name.
        name: String,
        /// The name that is not defined.
        undefined: String,
    }
    |m, _s| format!(
        "The annotation of `{}.{}` must name classes that are defined before the class statement, and `{}` is not defined.",
        m.class, m.name, m.undefined
    ),
    suggests [format!("define or import `{}` before the class", m.undefined)];

    /// The class of a script or a notebook states no namespace.
    ClassNamespaceMissing = "class_namespace_missing" {
        /// The class's name.
        name: String,
        /// What the class declares.
        of: Declares,
    }
    |m, s| format!(
        "The class `{0}` must state its namespace, the first part of the type's name, as in `demo::{0}`. A class of a package takes the namespace that the package states.",
        m.name
    ),
    suggests [format!(
        "write `class {}({}, namespace=\"demo\")`, with a namespace of your choice",
        m.name, m.of.base()
    )];

    /// The rules of a class are of another kind.
    ClassRules = "class_rules" {
        /// The place of the element of a list that is no rule, from 0.
        element: Option<u64>,
    }
    |m, s| match m.element {
        None => Requirement::must_be(s, "rules", "a rule of `r8.rule()`, or a list of such rules"),
        Some(i) => Requirement {
            subject: s.name(&format!("rules[{i}]")),
            ..Requirement::must_be(s, "", "a rule of `r8.rule()`")
        },
    };

    /// An annotation holds a class whose name a later class declares with other fields.
    ClassOutdated = "class_outdated" {
        /// The qualified name of both.
        name: String,
    }
    |m, _s| format!(
        "The annotation must use the latest class `{}`, not the class of an earlier class statement of that name.",
        m.name
    ),
    suggests ["use the class that the last statement made, or give one of the two classes another name".to_string()];

    /// `r8.Struct` or `r8.Table` is called, which declares nothing.
    ClassUndeclared = "class_undeclared" {
        /// What a class of it declares.
        of: Declares,
    }
    |m, _s| match m.of {
        Declares::Enum => "`r8.Enum` must be the base of a class, whose variants are then called.".to_string(),
        of => format!("`{}` must be the base of a class, which is then called.", of.base()),
    },
    suggests [match m.of {
        Declares::Enum => "write `class A(r8.Enum, namespace=\"demo\")` with its variants, and call a variant, such as `A.X(...)`".to_string(),
        Declares::Variant => "write `class X(r8.Variant)` with its fields within the class of an enum, `class A(r8.Enum)`, and call `A.X(...)`".to_string(),
        of => format!(
            "write `class A({}, namespace=\"demo\")` with its {}s, and call `A(...)`",
            of.base(), of.member()
        ),
    }];

    /// An enum is called, whose values its variants make.
    EnumCalled = "enum_called" {
        /// The enum's name.
        name: String,
        /// The name of its first variant.
        variant: String,
    }
    |m, _s| format!("A value of the enum `{0}` must be made by one of its variants, not by `{0}` itself.", m.name),
    suggests [format!("call a variant, such as `{}.{}(...)`", m.name, m.variant)];

    /// The alias `Value` of an enum is missing, or is not the union of its variants.
    EnumUnion = "enum_union" {
        /// The enum's name.
        name: String,
        /// The names of its variants, in order.
        variants: Vec<String>,
        /// The class states a `Value`, which differs.
        given: bool,
    }
    |m, _s| match m.given {
        true => format!("`Value` of the enum `{}` must be the union of all of its variants.", m.name),
        false => format!("The enum `{}` must state `Value`, the union of its variants.", m.name),
    },
    suggests [format!("write `type Value = {}` after the variants", m.variants.join(" | "))];

    /// A class of `r8.Variant` stands outside a class of `r8.Enum`.
    VariantOutside = "variant_outside" {
        /// The class's name.
        name: String,
    }
    |m, _s| format!("The variant `{}` must be declared within the class of its enum.", m.name),
    suggests [format!(
        "write `class A(r8.Enum, namespace=\"demo\")`, and move the class `{}` into its body",
        m.name
    )];

    /// A class extends an enum or a variant.
    EnumExtended = "enum_extended" {
        /// The class's name.
        name: String,
        /// The name of the class that it extends.
        parent: String,
        /// What that class declares.
        of: Declares,
    }
    |m, _s| format!("The class `{}` must not extend the {} `{}`, which has no subclasses.", m.name, m.of.kind(), m.parent),
    suggests [format!("write `class {}({})` with {}s of its own", m.name, m.of.base(), m.of.member())];

    /// A column of a table is read as an attribute.
    ColumnAttribute = "column_attribute" {
        /// The column's name.
        name: String,
    }
    |m, _s| format!(
        "The column `{0}` must be read by its name in brackets, not as the attribute `.{0}`.",
        m.name
    ),
    suggests [format!("write `x[\"{}\"]`", m.name)];

    /// The columns of `set()` or the calculations of `summarize()` and `pivot()` are no
    /// dictionary by name.
    ColumnsNotDict = "columns_not_dict" {
        /// The argument.
        argument: String,
        /// The class of what the call gives, or of a key that is no string.
        given: String,
        /// `given` is the class of a key.
        key: bool,
        /// A call that works.
        example: String,
    }
    |m, _s| match m.key {
        true => format!("The keys of `{}` must be names of columns, not an object of the class `{}`.", m.argument, m.given),
        false => format!("`{}` must be a dictionary with the name of each column as its key, not an object of the class `{}`.", m.argument, m.given),
    },
    suggests [format!("write a call such as `{}`", m.example)];

    /// `bind()` is called with what is no list of tables.
    TablesNotList = "tables_not_list" {
        /// The class of what the call gives, or of an item of its list.
        given: String,
        /// `given` is the class of an item.
        item: bool,
    }
    |m, _s| match m.item {
        true => format!("`tables` must hold tables alone, not an object of the class `{}`.", m.given),
        false => format!("`tables` must be a list of tables, not an object of the class `{}`.", m.given),
    },
    suggests ["write the tables in brackets, such as `r8.bind([x, y])`".to_string()];

    /// `rename()` is called with a dictionary.
    RenamePairs = "rename_pairs" {
        /// The first name to change.
        from: String,
        /// The new name of that column.
        to: String,
    }
    |m, _s| "`rename()` must have the old names and the new names as two arguments, not as one dictionary.".to_string(),
    suggests [format!("write `x.rename(\"{}\", \"{}\")`, or two lists of names", m.from, m.to)];

    /// `map()` of a `Vec` is called with a function of Python, or that of a table with one
    /// that r8 has.
    FunctionNotText = "function_not_text" {
        /// The function's name.
        name: String,
        /// r8 has the function under the same name.
        known: bool,
    }
    |m, _s| match crate::name::is_identifier(&m.name) {
        true => format!("`f` must be a template string of r8's text, not the function `{}`.", m.name),
        false => "`f` must be a template string of r8's text, not a function.".to_string(),
    },
    suggests [{
        let f = named(&m.name);
        match m.known {
            true => format!("write its name in a template string: `t\"{f}\"`"),
            false => format!("call it for each item: `[{f}(v) for v in x]`"),
        }
    }];

    /// `map()` of a table is called with a function of Python and no `return_type`.
    ReturnTypeMissing = "return_type_missing" {
        /// The function's name.
        name: String,
    }
    |m, _s| "`return_type` must be given where `f` is a function of Python.".to_string(),
    suggests [
        format!("write `x.map({}, return_type=r8.type_double())` for a function that returns one number for a column", named(&m.name)),
        "write `return_type=r8.type_vec(r8.type_double())` for a function that returns several".to_string()
    ];

    /// `map()` of a table is called with an expression of r8 and a `return_type`.
    ReturnTypeOfText = "return_type_of_text" {}
    |_m, _s| "`return_type` must be left out where `f` is a template string of r8's text, whose type r8 finds itself.".to_string(),
    suggests ["call `x.map(f)`, then `x.set(types={...})` for another type".to_string()];

    /// `view()` of a table is called outside a notebook.
    NoNotebook = "no_notebook" {}
    |_m, _s| "`view()` must be called in a notebook of Jupyter, such as in JupyterLab or in VS Code.".to_string(),
    suggests ["write `print(x)` to print the table `x`".to_string()];

    /// `map()` of a `Vec` whose items are arrays or values of a class.
    VecMapItems = "vec_map_items" {}
    |_m, _s| "The items of `x` must be single values for `map()`, not arrays or values of a class.".to_string(),
    suggests ["write a list: `[... for v in x]`".to_string()];

    /// A class is called with values that no name gives to a field.
    FieldsUnnamed = "fields_unnamed" {
        /// The class's name.
        name: String,
        /// The names of the class's fields or columns, as the call writes them.
        fields: Vec<String>,
        /// What the class declares.
        of: Declares,
    }
    |m, _s| format!("The {}s of `{}` must be given by name.", m.of.member(), m.name),
    suggests [{
        let mut shown: Vec<String> = m.fields.iter().take(3).map(|f| format!("{f}=...")).collect();
        if m.fields.len() > shown.len() {
            shown.push("...".to_string());
        }
        format!("write `{}({})`", m.name, shown.join(", "))
    }];

    /// A field of a value is assigned or deleted.
    ValueImmutable = "value_immutable" {
        /// The class's name.
        name: String,
        /// The field, as Python writes its attribute.
        field: String,
        /// The field is deleted, not assigned.
        deleted: bool,
    }
    |m, _s| format!(
        "The field `{}` of a value of `{}` cannot be {}.",
        m.field, m.name, if m.deleted { "deleted" } else { "assigned" }
    ),
    suggests [format!("make a changed copy: `copy.replace(x, {}=...)`", m.field)];

    /// A `Vec` is compared by `==` with a list, a tuple, an array, or a number.
    VecEquality = "vec_equality" {
        /// The class of the other object.
        class: String,
        /// The other object is an array or a number, not a list or a tuple.
        array: bool,
    }
    |m, _s| format!("`==` must compare a `Vec` with a `Vec`, not with an object of the class `{}`.", m.class),
    suggests [match m.array {
        true => "compare an array item by item: `np.asarray(x) == ...`".to_string(),
        false => format!("compare one class: `{}(x) == ...`", m.class),
    }];

    /// An operator is applied to a `Vec`.
    VecOperator = "vec_operator" {
        /// The operator.
        operator: String,
        /// The `Vec` stands on the right of the operator.
        right: bool,
        /// The items are numbers, which an array holds.
        numbers: bool,
    }
    |m, _s| format!("The operator `{}` does not apply to a `Vec`.", m.operator),
    suggests [{
        let (make, noun) = match m.numbers {
            true => ("np.asarray(x)", "an array"),
            false => ("list(x)", "a list"),
        };
        match m.right {
            true => format!("compute with {noun}: `... {} {make}`", m.operator),
            false => format!("compute with {noun}: `{make} {} ...`", m.operator),
        }
    }];

    /// A `Categorical` or an `Ordinal` is compared by `==` with a text, a list, a tuple, an
    /// array, or a number.
    LabelsEquality = "labels_equality" {
        /// The value is an `Ordinal`.
        ordered: bool,
        /// The class of the other object.
        class: String,
        /// The other object, where it is a short text.
        text: Option<String>,
    }
    |m, s| format!(
        "`==` must compare {0} with {0}, not with an object of the class `{1}`.",
        labels(m.ordered), m.class
    ),
    suggests [match &m.text {
        Some(text) => format!("compare each item: `[item == {} for item in x]`", s.string(text)),
        None => "compare each item: `[a == b for a, b in zip(x, y)]`".to_string(),
    }];

    /// An operator of an order is applied to a `Categorical` or an `Ordinal`.
    LabelsOperator = "labels_operator" {
        /// The value is an `Ordinal`.
        ordered: bool,
        /// The operator.
        operator: String,
    }
    |m, _s| match m.ordered {
        true => format!("The operator `{}` applies to the items of an `Ordinal`, not to the whole object.", m.operator),
        false => format!("The operator `{}` does not apply to a `Categorical`, whose levels are not ranked.", m.operator),
    },
    suggests [match m.ordered {
        true => format!("compare each item: `[a {} b for a, b in zip(x, y)]`", m.operator),
        false => "use `r8.Ordinal`, whose levels are ranked, and its type `r8.type_factor(levels, ordered=True)`".to_string(),
    }];

    /// A `Categorical` or an `Ordinal` is read as an array.
    LabelsArray = "labels_array" {
        /// The value is an `Ordinal`.
        ordered: bool,
    }
    |m, _s| format!("An array must be made of the codes or of the labels of {}, not of the whole object.", labels(m.ordered)),
    suggests [
        "write `np.asarray(x.codes)` for the codes, each the position of its level from 0".to_string(),
        "write `np.asarray(list(x))` for the labels".to_string(),
    ];

    /// An item of an `Ordinal` is compared with a text that names no level, or made of one.
    LevelUnknown = "level_unknown" {
        /// The text.
        label: String,
        /// The first levels, in order.
        levels: Vec<String>,
        /// The number of all levels.
        count: u64,
        /// The item is made, not compared.
        made: bool,
    }
    |m, s| {
        let mut levels: Vec<String> = m.levels.iter().map(|l| s.string(l)).collect();
        let more = m.count.saturating_sub(levels.len() as u64);
        if more > 0 {
            levels.push(more_items(more));
        }
        let (levels, label) = (or_list(&levels), s.string(&m.label));
        match m.made {
            true => format!("`label` must be one of the levels {levels}, not {label}."),
            false => format!("An item of an `Ordinal` must be compared with one of its levels, {levels}, not with {label}."),
        }
    };

    /// Items of two orders of levels are compared.
    LevelsDiffer = "levels_differ" {}
    |_m, _s| "Two items of an `Ordinal` must have the same levels in the same order to be compared.".to_string(),
    suggests ["make both of the same levels: `r8.Ordinal(list(y), levels=x.levels)`".to_string()];

    /// An operator or a function of numbers of Python is applied to `r8.missing`.
    MissingOperator = "missing_operator" {
        /// The operator, or the function, such as `abs()`.
        operator: String,
    }
    |m, _s| {
        let what = if m.operator.ends_with(')') { "function" } else { "operator" };
        format!("The {what} `{}` does not apply to `r8.missing`, a missing value.", m.operator)
    },
    suggests [
        "test one value first: `r8.is_missing(x)`".to_string(),
        "leave the missing items out: `[item for item in x if not r8.is_missing(item)]`".to_string(),
    ];

    /// `r8.missing` is a condition: of `if`, `while`, `not`, `and`, or `or`, or the argument
    /// of `bool()`.
    MissingCondition = "missing_condition" {}
    |_m, _s| "A condition must be `True` or `False`, not `r8.missing`, a missing value.".to_string(),
    suggests ["test the value first: `if r8.is_missing(x): ...`".to_string()];

    /// `r8.is_missing()` is given an object of several values.
    MissingItems = "missing_items" {
        /// The class of the object.
        class: String,
    }
    |m, _s| format!("`x` of `r8.is_missing()` must be one value, not an object of the class `{}`.", m.class),
    suggests ["test each item: `[r8.is_missing(item) for item in x]`".to_string()];
}

/// The class of the values of a factor, with its article.
fn labels(ordered: bool) -> &'static str {
    if ordered {
        "an `Ordinal`"
    } else {
        "a `Categorical`"
    }
}

/// Two annotations as a message shows them: each class of R8 by its name, and by its
/// qualified name where the names of both are equal.
fn shown(expected: &str, given: &str) -> (String, String) {
    let short = |t: &str| {
        let mut out = String::new();
        let mut rest = t;
        while let Some(at) = rest.find("::") {
            let start = rest[..at]
                .rfind(|c: char| !(c.is_alphanumeric() || c == '_'))
                .map_or(0, |i| i + 1);
            out.push_str(&rest[..start]);
            rest = &rest[at + 2..];
        }
        out + rest
    };
    match (short(expected), short(given)) {
        (e, g) if e == g => (expected.to_string(), given.to_string()),
        shown => shown,
    }
}

/// The call of the type whose values read as the annotation `text`, for a
/// suggestion; `None` for another annotation.
fn type_of_annotation(text: &str) -> Option<&'static str> {
    Some(match text {
        "bool" => "r8.type_logical()",
        "int" => "r8.type_integer()",
        "float" => "r8.type_double()",
        "str" => "r8.type_character()",
        "bytes" => "r8.type_raw()",
        "datetime.date" => "r8.type_date()",
        "datetime.datetime" => "r8.type_posixct()",
        _ => return None,
    })
}

/// `(argument, text, fault, syntax) -> record`: the refusal of the rule text `text`,
/// given to `r8.rule()` as `argument`, under the code of its fault, with the text.
pub fn rule_text(argument: &str, text: &str, fault: &ParseFault, s: &dyn Syntax) -> Diagnostic {
    let mut d = Diagnostic::new(
        fault.code.to_string(),
        Kind::Declaration,
        Severity::Error,
        format!(
            "{} must be an expression of r8; {}.",
            s.name(argument),
            one_line(fault.fault.sentence(s))
        ),
    );
    d.detail = Some(format!("  in `{}`", one_line(text.to_string())));
    d
}

/// A part of the class statement that Python's binding does not build.
#[derive(Debug, Clone, Copy)]
pub enum Unbuilt<'a> {
    /// The field or the column `name` of the type `ty`, a valid type whose values have no
    /// Python type yet.
    Field {
        /// The name of the class.
        class: &'a str,
        /// Its name.
        name: &'a str,
        /// Its type.
        ty: &'a FieldType,
        /// What the class declares.
        of: Declares,
    },
    /// The class `name`, a subclass of the declared class `parent`.
    Subclass {
        /// The class's name.
        name: &'a str,
        /// The name of the declared class.
        parent: &'a str,
        /// What the class declares.
        of: Declares,
    },
    /// The field or the column `name` of a value read from a file, of the type `ty`, whose
    /// values have no Python type yet.
    Read {
        /// Its name.
        name: &'a str,
        /// Its type.
        ty: &'a FieldType,
        /// What its class declares.
        of: Declares,
    },
}

impl FunctionNotText {
    /// `(name, from a library) -> refusal`: the refusal of the function `name`, which r8 has
    /// too where a library of Python gives it, such as `max` of `numpy`.
    pub fn of(name: String, is_library: bool) -> FunctionNotText {
        let read = rtemis_r8_parser::parse(&name).ok();
        let same = read.and_then(|e| crate::rules::bare_function(&e));
        FunctionNotText {
            known: is_library && same.is_some(),
            name,
        }
    }
}

/// `name -> name`: the name of a function as a call writes it: `name`, or `f` for one
/// without a name, such as a `lambda`.
pub fn named(name: &str) -> &str {
    match crate::name::is_identifier(name) {
        true => name,
        false => "f",
    }
}

/// `(function, column, syntax) -> note`: the note of the column on an exception
/// of the function `function`, which `map()` calls for each column of a table.
pub fn called_for(function: &str, column: &str, s: &dyn Syntax) -> String {
    format!(
        "`map()` called `{}()` for the column {}.",
        named(function),
        s.name(column)
    )
}

/// `(part, syntax) -> record`: the refusal `python_unbuilt` of a part of the class
/// statement.
pub fn unbuilt(part: Unbuilt<'_>, s: &dyn Syntax) -> Diagnostic {
    let in_r = || Some("read the value in R until then".to_string());
    let (text, instead) = match part {
        Unbuilt::Field {
            class,
            name,
            ty,
            of,
        } => (
            format!(
                "The {} `{class}.{name}` is of the type `{}`, whose values Python does not build yet.",
                of.member(),
                type_text(ty, s)
            ),
            Some(format!(
                "declare the {} in R, or leave the {} out until then",
                of.kind(),
                of.member()
            )),
        ),
        Unbuilt::Subclass { name, parent, of } => (
            format!(
                "The class `{name}` extends the {} `{parent}`, which Python does not build yet.",
                of.kind()
            ),
            Some(format!(
                "write `class {name}({})` with each of its {}s",
                of.base(),
                of.member()
            )),
        ),
        Unbuilt::Read { name, ty, of } => (
            format!(
                "The {} {} is of the type `{}`, whose values Python does not build yet.",
                of.member(),
                s.name(name),
                type_text(ty, s)
            ),
            in_r(),
        ),
    };
    let mut d = Diagnostic::new(
        "python_unbuilt".to_string(),
        Kind::Declaration,
        Severity::Error,
        text,
    );
    d.suggestions = instead.into_iter().map(Suggestion::from).collect();
    d
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::problem::PythonSyntax;

    /// The classes of two namespaces are told apart where their names are equal.
    #[test]
    fn an_annotation_shows_the_namespace_where_the_names_are_equal() {
        let text = |expected: &str, given: &str| {
            let m = FieldAnnotation {
                class: "S".into(),
                name: "a".into(),
                expected: expected.into(),
                given: given.into(),
            };
            Diagnostic::message(&m, &PythonSyntax).headline
        };
        assert_eq!(
            text("r8.Vec[demo::A] | None", "r8.Vec[demo::B]"),
            "The annotation of `S.a` must be `r8.Vec[A] | None`, not `r8.Vec[B]`."
        );
        assert_eq!(
            text("demo::A", "other::A"),
            "The annotation of `S.a` must be `demo::A`, not `other::A`."
        );
    }
}
