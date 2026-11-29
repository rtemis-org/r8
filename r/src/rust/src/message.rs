//! The messages of R8's functions in R, over `rtemis_r8::message`: the text
//! that the core words, and the line that R prints with base `message()`.
//!
//! spec: R8/raven#summaries

use extendr_api::prelude::*;
use extendr_api::{Error, Result};
use rtemis_r8::message::{Body, Path, Place, Size, line, map_ended, map_started};

/// The language of the host, in the texts of messages.
const HOST: &str = "R";

/// Whether a package registered the body of the function `qname` in compiled
/// code, by the lookup that a call uses.
pub(crate) fn in_rust(qname: &str) -> bool {
    std::ffi::CString::new(qname.as_bytes()).is_ok_and(|c| {
        let key = unsafe { extendr_ffi::Rf_install(c.as_ptr()) };
        crate::exports::native_body(key).is_some()
    })
}

/// Whether a package registered the body of each function in compiled code.
///
/// @param qnames Character: The qualified names, or a vector of length 0.
/// @return Logical: One for each name.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_body_in_rust(qnames: Robj) -> Logicals {
    // R's strings read element by element: the array of an empty vector is no
    // address that a slice takes.
    let registered: Vec<Rbool> = crate::rview::strings(unsafe { qnames.get() })
        .into_iter()
        .map(|q| Rbool::from(q.is_some_and(|q| in_rust(&q))))
        .collect();
    Logicals::from_values(registered)
}

/// The text of a message of a long map, and the engine of its work.
///
/// @param phase Character \{"start", "end"\}: The message.
/// @param fields List: `label`, the function's name; `path`, `"rust"` for a
///   table's map or `"host"` for a list's; `functions` and `in_rust`, the
///   functions called and whether each body is compiled code; for `"start"`,
///   `columns`, `groups`, `items`, and `calls`, each or `NULL`; for `"end"`,
///   `wall`, `cpu`, and `threads`.
/// @return List: `text` and `engine`.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_map_message(phase: &str, fields: List) -> Result<List> {
    let fields: Robj = fields.into();
    let get = |name: &str| crate::rview::element(&fields, name);
    // A number: an integer or a double.
    let number = |name: &str| {
        let v = get(name);
        v.as_real().or_else(|| v.as_integer().map(f64::from))
    };
    let count = |name: &str| number(name).map(|x| x.max(0.0) as u64);
    let functions: Vec<String> = get("functions")
        .as_str_vector()
        .map(|v| v.iter().map(|s| s.to_string()).collect())
        .unwrap_or_default();
    let in_rust: Vec<bool> = get("in_rust")
        .as_logical_vector()
        .map(|v| v.iter().map(|b| b.is_true()).collect())
        .unwrap_or_default();
    let place = Place {
        path: if get("path").as_str() == Some("host") {
            Path::Host
        } else {
            Path::Rust
        },
        bodies: functions
            .into_iter()
            .zip(in_rust.into_iter().chain(std::iter::repeat(false)))
            .map(|(function, in_rust)| Body { function, in_rust })
            .collect(),
    };
    let label = get("label").as_str().unwrap_or("f").to_string();
    let text = match phase {
        "start" => map_started(
            &label,
            &Size {
                columns: count("columns"),
                groups: count("groups"),
                items: count("items"),
                calls: count("calls"),
            },
            &place,
            HOST,
        ),
        "end" => map_ended(
            number("wall").unwrap_or(0.0),
            number("cpu").unwrap_or(0.0),
            count("threads").unwrap_or(1).max(1),
            &place,
            HOST,
        ),
        other => return Err(Error::Other(format!("no message `{other}`"))),
    };
    Ok(list!(text = text, engine = place.engine().name()))
}

/// The line of a message, `<timestamp> <text> [<caller>]`.
///
/// @param timestamp Character: The time, as `"%Y-%m-%d %H:%M:%S"` writes it.
/// @param text Character: The message.
/// @param caller Character: The function that writes it, or `""`.
/// @return Character.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_message_line(timestamp: &str, text: &str, caller: &str) -> String {
    line(timestamp, text, Some(caller))
}

/// The first string of the attribute `name` of `x`, or `""`.
fn attr_text(x: extendr_api::SEXP, name: extendr_api::SEXP) -> String {
    use crate::rview::{attr, sexptype, string_elt};
    let a = attr(x, name);
    if sexptype(a) == extendr_ffi::SEXPTYPE::STRSXP {
        string_elt(a, 0).map(|s| s.into_owned()).unwrap_or_default()
    } else {
        String::new()
    }
}

/// What the R object `x` is, as a message names it: `a data frame`, `a value of
/// `R8::Raven``.
fn input_text(x: extendr_api::SEXP) -> String {
    use crate::rview::{
        attr, inherits, is_null, sexptype, string_elt, sym_class, sym_r8_function, sym_r8_name,
        xlen,
    };
    use extendr_ffi::SEXPTYPE;
    if is_null(x) {
        return "NULL".to_string();
    }
    if let Some(t) = crate::value::type_name(x) {
        return format!("a value of `{t}`");
    }
    if inherits(x, "r8_function") {
        return format!("the typed function `{}`", attr_text(x, sym_r8_function()));
    }
    if inherits(x, "r8_type") {
        return format!("the R8 type `{}`", attr_text(x, sym_r8_name()));
    }
    if inherits(x, "r8_field_type") {
        return "a field type".to_string();
    }
    if inherits(x, "data.frame") {
        return "a data frame".to_string();
    }
    let class = attr(x, sym_class());
    if sexptype(class) == SEXPTYPE::STRSXP
        && let Some(c) = string_elt(class, 0)
    {
        return format!("an object of class `{c}`");
    }
    let n = xlen(x);
    let vector = |one: &str, many: &str| {
        if n == 1 {
            one.to_string()
        } else {
            format!("{many} of length {n}")
        }
    };
    match sexptype(x) {
        SEXPTYPE::CLOSXP | SEXPTYPE::BUILTINSXP | SEXPTYPE::SPECIALSXP => "a function".to_string(),
        SEXPTYPE::VECSXP => "a list".to_string(),
        SEXPTYPE::STRSXP => vector("a string", "a character vector"),
        SEXPTYPE::REALSXP | SEXPTYPE::INTSXP => vector("a number", "a numeric vector"),
        SEXPTYPE::LGLSXP => vector("a logical value", "a logical vector"),
        SEXPTYPE::ENVSXP => "an environment".to_string(),
        _ => "an object R8 does not hold".to_string(),
    }
}

/// What a function takes as an argument, by the key that its R code names:
/// the words, and what the argument is of R8's (a type object, a value, a
/// typed function, a table), which chooses the call that gives it.
fn expected(key: &str) -> (&'static str, Wants) {
    match key {
        "type" => ("an R8 type object", Wants::Type),
        "struct_type" => ("an R8 struct type object", Wants::Type),
        "struct_type_or_value" => ("an R8 struct type object or a value of one", Wants::Type),
        "struct_value" => ("a value of an R8 struct", Wants::Value),
        "value" => ("an R8 value", Wants::Value),
        "typed_function" => ("a typed function of new_function()", Wants::TypedFunction),
        "typed_functions" => (
            "a list of typed functions of new_function()",
            Wants::TypedFunctions,
        ),
        "function_body" => (
            "a function written in R, such as function(x = arg_double()) x",
            Wants::Other,
        ),
        "function" => ("a function", Wants::Other),
        "trait" => ("a trait object of new_trait()", Wants::Other),
        "generic_or_trait" => ("a generic of generic() or a trait object", Wants::Other),
        "named_fields" => ("a named list of fields", Wants::Other),
        "context" => ("a named list of the values of context fields", Wants::Other),
        "rows" => ("a number of rows, such as 1000", Wants::Other),
        "table" => (
            "a table, such as r8to_raven(data), or a data frame",
            Wants::Table,
        ),
        "tabular" => (
            "a value of dyn(R8::Tabular), such as a data frame or a table",
            Wants::Tabular,
        ),
        "check_type" => (
            "a table type, an R8 table type object or type_table()",
            Wants::CheckType,
        ),
        "rules" => (
            "a list of rules, such as list(rule(age >= 0))",
            Wants::Other,
        ),
        "layout" => ("an R8 value, a list, or a data frame", Wants::Other),
        "rule" => ("a rule, such as rule(age >= 18)", Wants::Other),
        "columns_list" => ("a named list, such as list(bmi = w / h^2)", Wants::Other),
        "column_name" => ("the name of a new column, one string", Wants::Other),
        "compression" => (
            "one of \"gzip\", \"none\", \"bzip2\", and \"xz\"",
            Wants::Compression,
        ),
        "flags_type" => (
            "type_double() with `infinite = TRUE`, `nan = TRUE`, or both, and no bounds",
            Wants::Other,
        ),
        "flag_infinite" => (
            "type_double(infinite = TRUE), with no bounds; a rule's expression gives no NaN, which it reads as missing",
            Wants::Other,
        ),
        "flags_types" => (
            "a named list of type_double() with `infinite = TRUE`, `nan = TRUE`, or both, by column",
            Wants::Other,
        ),
        "schema" => (
            "an R8 type, a typed function of new_function(), or an R8 value",
            Wants::Schema,
        ),
        "json" => (
            "an R8 value, an R8 type, a field type, or a typed function of new_function()",
            Wants::Json,
        ),
        _ => (
            "an R8 type or a typed function of new_function()",
            Wants::JsonSchema,
        ),
    }
}

/// What an argument is of R8's, for the call that gives it.
#[derive(Clone, Copy, PartialEq)]
enum Wants {
    Type,
    Value,
    TypedFunction,
    TypedFunctions,
    Table,
    Tabular,
    CheckType,
    Schema,
    Json,
    JsonSchema,
    Compression,
    Other,
}

/// The call that gives what an argument wants from what `x` is, or `""`.
fn hint(x: extendr_api::SEXP, arg: &str, wants: Wants) -> String {
    use crate::rview::{
        attr, inherits, is_null, sexptype, string_elt, sym_class, sym_dim, sym_r8_name, xlen,
    };
    use extendr_ffi::SEXPTYPE;
    let value = crate::value::type_name(x).is_some();
    let data_frame = inherits(x, "data.frame");
    let list = !data_frame && sexptype(x) == SEXPTYPE::VECSXP && is_null(attr(x, sym_class()));
    let function = matches!(
        sexptype(x),
        SEXPTYPE::CLOSXP | SEXPTYPE::BUILTINSXP | SEXPTYPE::SPECIALSXP
    ) && !inherits(x, "r8_type")
        && !inherits(x, "r8_function");
    let type_name = || {
        let n = attr(x, sym_r8_name());
        if sexptype(n) == SEXPTYPE::STRSXP {
            string_elt(n, 0).map(|s| s.into_owned()).unwrap_or_default()
        } else {
            String::new()
        }
    };
    let short = |q: String| q.rsplit("::").next().unwrap_or_default().to_string();
    match wants {
        Wants::Type if value => format!("; r8schema({arg}) gives the type of a value"),
        Wants::Value if inherits(x, "r8_type") => {
            format!(
                "; the type object constructs one, such as {}(...)",
                short(type_name())
            )
        }
        Wants::Value | Wants::Table if data_frame => {
            format!("; r8to_raven({arg}) makes a table of a data frame")
        }
        Wants::Value | Wants::Table | Wants::Tabular if list => {
            format!("; do.call(Raven, {arg}) makes a table of a named list of columns")
        }
        Wants::Tabular if sexptype(x) != SEXPTYPE::VECSXP && !is_null(attr(x, sym_dim())) => {
            format!("; as.data.frame({arg}) gives a data frame of a matrix")
        }
        Wants::CheckType if list || inherits(x, "r8_rule") => {
            "; `rules` takes a list of rules".to_string()
        }
        Wants::TypedFunction | Wants::TypedFunctions if function => {
            "; new_function() declares a typed function".to_string()
        }
        Wants::TypedFunctions if inherits(x, "r8_function") => {
            let q = attr_text(x, crate::rview::sym_r8_function());
            format!(": {arg} = list({})", crate::format::r_symbol(&short(q)))
        }
        Wants::Schema if data_frame => {
            format!("; r8schema(r8to_raven({arg})) gives the schema of its columns")
        }
        Wants::Schema if list => {
            format!("; r8schema(do.call(Raven, {arg})) gives the schema of its columns")
        }
        Wants::Json if data_frame => {
            format!("; r8to_json(r8to_raven({arg})) writes it as a table")
        }
        Wants::Json if list => {
            format!("; r8to_json(do.call(Raven, {arg})) writes it as a table")
        }
        Wants::Schema | Wants::Json if function => {
            "; new_function() declares a typed function".to_string()
        }
        Wants::JsonSchema if value || data_frame => {
            format!(
                "; declare the type of a table first, new_table_type(\"Name\", columns = r8schema({arg}))"
            )
        }
        Wants::JsonSchema if inherits(x, "r8_field_type") => {
            format!("; declare a type of it first, new_table_type(\"Name\", columns = {arg})")
        }
        Wants::JsonSchema if function => "; new_function() declares a typed function".to_string(),
        Wants::Compression if sexptype(x) == SEXPTYPE::LGLSXP && xlen(x) == 1 => {
            if unsafe { *extendr_ffi::LOGICAL(x) } == 0 {
                ": compression = \"none\" writes the file without one".to_string()
            } else {
                ": compression = \"gzip\" compresses the file".to_string()
            }
        }
        _ => String::new(),
    }
}

/// The message of the argument `arg` of the function `fun`, given `x`, where the
/// function takes what the key `expected` names: what `x` is, what the function
/// takes, and, where `x` is a common mistake, the call that gives what it takes.
///
/// @param fun Character: The function, such as `"r8upcast"`.
/// @param arg Character: The argument.
/// @param x The argument's value.
/// @param expected Character: The key of what the function takes, such as
///   `"struct_type"`.
/// @return Character: The message.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_argument_refused(fun: &str, arg: &str, x: Robj, expected: &str) -> String {
    let xs = unsafe { x.get() };
    let (takes, wants) = self::expected(expected);
    format!(
        "`{arg}` is {}; {fun}() takes {takes}{}.",
        input_text(xs),
        hint(xs, arg, wants)
    )
}

/// The message of the row names of a data frame, which a table does not hold:
/// `"refused"`, row names other than 1 to n; `"both"`, `r8to_raven()` given
/// `rownames_to` and `drop_rownames = TRUE`; `"exists"`, a `rownames_to` that names
/// a column of the data frame, `name`.
///
/// @param kind Character: The case.
/// @param name Character: The column that `rownames_to` names, for `"exists"`.
/// @return Character: The message.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_rownames_message(kind: &str, name: &str) -> String {
    match kind {
        "both" => "`rownames_to` keeps the row names in a column, and `drop_rownames = TRUE` drops them; a call gives one of them.".to_string(),
        "types" => format!(
            "`types` names `{name}`, which is not a column of `x`; it names columns of doubles of `x`."
        ),
        "exists" => format!(
            "`rownames_to` names `{name}`, which is a column of `x`; it names a new column, such as rownames_to = \"rowname\"."
        ),
        _ => "The data frame has row names other than 1 to n, which a table does not hold; r8to_raven(x, drop_rownames = TRUE) drops them, and r8to_raven(x, rownames_to = \"rowname\") keeps them in a column.".to_string(),
    }
}

/// A column name as R code writes it: as it is where it is a syntactic name,
/// and in backticks otherwise.
fn r_name(n: &str) -> String {
    let mut c = n.chars();
    let syntactic = c
        .next()
        .is_some_and(|f| f.is_ascii_alphabetic() || f == '.')
        && n.chars()
            .all(|ch| ch.is_ascii_alphanumeric() || ch == '.' || ch == '_');
    if syntactic {
        n.to_string()
    } else {
        format!("`{n}`")
    }
}

/// The closing line of the problems of a table whose extra columns of doubles
/// hold infinite values (`not_finite`) or NaN (`nan_value`): the call that admits
/// them, `r8to_raven(x, types = )` for a table made from data, and
/// `calc(type = )` for a computed column; `""` where no problem is of these.
///
/// @param codes Character: The codes of the problems.
/// @param paths Character: Their paths.
/// @param context Character \{"raven", "calc"\}.
/// @return Character: The line.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_flags_closing(codes: Vec<String>, paths: Vec<String>, context: &str) -> String {
    let mut columns: Vec<(String, bool, bool)> = Vec::new();
    for (code, path) in codes.iter().zip(&paths) {
        let (infinite, nan) = match code.as_str() {
            "not_finite" => (true, false),
            "nan_value" => (false, true),
            _ => continue,
        };
        let column = path
            .trim_start_matches('/')
            .split('/')
            .next()
            .unwrap_or_default()
            .replace("~1", "/")
            .replace("~0", "~");
        match columns.iter_mut().find(|(c, _, _)| *c == column) {
            Some(c) => {
                c.1 |= infinite;
                c.2 |= nan;
            }
            None => columns.push((column, infinite, nan)),
        }
    }
    if columns.is_empty() {
        return String::new();
    }
    let ty = |infinite: bool, nan: bool| match (infinite, nan) {
        (true, true) => "type_double(infinite = TRUE, nan = TRUE)",
        (true, false) => "type_double(infinite = TRUE)",
        _ => "type_double(nan = TRUE)",
    };
    if context == "calc" {
        let (_, infinite, nan) = columns.iter().fold((String::new(), false, false), |a, c| {
            (a.0, a.1 | c.1, a.2 | c.2)
        });
        return format!(
            "A computed column of doubles is finite; calc(expr, type = {}) admits these values.",
            ty(infinite, nan)
        );
    }
    let listed: Vec<String> = columns
        .iter()
        .map(|(c, i, n)| format!("{} = {}", r_name(c), ty(*i, *n)))
        .collect();
    format!(
        "A raven's column of doubles is finite; r8to_raven(x, types = list({})) admits these values.",
        listed.join(", ")
    )
}

extendr_module! {
    mod message;
    fn r8_flags_closing;
    fn r8_rownames_message;
    fn r8_argument_refused;
    fn r8_body_in_rust;
    fn r8_map_message;
    fn r8_message_line;
}
