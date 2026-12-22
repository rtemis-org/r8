# zzz.R
# ::R8::
# 2026- EDG rtemis.org

# The standard traits, declared by R8 in its namespace `R8`. They are built
# when R8 is installed and registered when it loads; this file is sourced
# last, after the functions it uses.

# %% Display ----
#' Standard traits
#'
#' Traits that R8 declares in its namespace `R8`, which a type implements
#' with `impl()` like any trait:
#'
#' Four are Rust's standard traits, with their Rust meaning:
#'
#' - `Display`: `format(x, ...)`, which `print()` shows for a type without
#'   a `Print` impl, and `format_line(x, ...)`, a provided method, the text on
#'   one line that another value's text shows for a nested value
#'   ([format_line()]).
#' - `Debug`: `str(object, ...)`.
#' - `PartialOrd`: `partial_cmp(x, y)`, which returns `-1L`, `0L`, or `1L`
#'   as `x` sorts before, with, or after `y`, and `NA` when the two are not
#'   ordered; a whole double converts, as in construction, and any other
#'   result raises `r8_result_error`. `<`, `<=`, `>`, and `>=` use it, and
#'   return `FALSE` for values that are not ordered, as Rust's do;
#'   `r8partial_cmp()` calls it. A result of `0L` agrees with `r8equal()`.
#' - `From(source)`: `from(x)`, which converts a value of the class or R8
#'   type `source` to the implementing type; `r8convert()`, `Type@from()`,
#'   and `r8converter()` use it.
#'
#' Two are R's host traits, for R's own functions:
#'
#' - `Print`: `print(x, ...)`, which `print()` calls before it returns `x`
#'   invisibly; `format()` keeps the `Display` text.
#' - `Shape`: `dim(x)`; `nrow()` and `ncol()` follow.
#'
#' Two are R8's own:
#'
#' - `Tabular`: `columns(x)`, the columns of `x`, a named list of vectors of
#'   one length, and `to_raven(x, ...)`, a provided method, the raven of those
#'   columns, which [r8to_raven()] calls. R8 implements it for every table type
#'   and for `host_class("data.frame")`, whose class tibbles and data.tables
#'   hold, each with its own `to_raven`; another package implements `columns`
#'   for a class of its own, and its values take the default `to_raven`.
#'   [r8check()] and [r8convert()] to a table type take a value of any
#'   implementor, and a parameter of `type_dyn(Tabular)` takes an object of a
#'   class with an impl. A list has no impl: `r8convert(x, Raven)` converts a
#'   named list of columns, by R8's impl of `From("list")` for [Raven].
#' - `Table`: no method; a value of a table type of [new_table_type()]. R8
#'   implements it for every table type, and no other package implements it,
#'   so a parameter of `type_dyn(Table)` takes a value of any table and no
#'   data frame. arrow also exports `Table`; with both packages attached, write
#'   `arrow::Table` for arrow's.
#'
#' Every type has, without an impl, the behavior of Rust's `PartialEq`
#' (`==` and `r8equal()`), `Hash` (`r8hash()`, the hash of the canonical
#' form), `Serialize` and `Deserialize` (`r8to_json()` and
#' `r8from_json()`), and, for a type whose required fields have defaults,
#' `Default` (the constructor called with no arguments); these are not
#' traits that a type implements.
#'
#' @param source The source converted from: an R8 type object, a field type
#'   such as `type_vec(type_double())`, a class name such as `"data.frame"`, a
#'   [host_class()], or an S4 class object, as a dispatched position takes it.
#' @param x,y Values of one R8 type, for `r8partial_cmp()`.
#'
#' @return A trait object. `From()` returns one of the internal class
#'   `r8_from_trait`, which holds its type parameter `source`.
#'
#' @examples
#' op <- options(r8.namespace = "demo")
#' Money <- new_struct("Money", fields = list(cents = type_integer()))
#' impl(Display, target = Money, methods = list(
#'   format = function(x, ...) sprintf("$%.2f", x$cents / 100)
#' ))
#' impl(PartialOrd, target = Money, methods = list(
#'   partial_cmp = function(x, y) sign(x$cents - y$cents)
#' ))
#' impl(From(type_vec(type_double())), target = Money, methods = list(
#'   from = function(x) Money(cents = as.integer(round(x * 100)))
#' ))
#' m <- r8convert(1.5, Money)
#' print(m)
#' m < Money(cents = 200L)
#' options(op)
#'
#' @name standard_traits
#' @export
Display <- build_trait(
  "Display",
  list(
    format = trait_method(
      params(x, "..."),
      description = "The text that print() shows."
    ),
    format_line = trait_method(
      params(x, "..."),
      description = "The one-line format.",
      default_impl = function(x, ...) format_line.default(x)
    )
  ),
  "A value's text for users.",
  NULL,
  "R8",
  environment()
)

#' @rdname standard_traits
#' @export
Debug <- build_trait(
  "Debug",
  list(
    str = trait_method(
      params(object, "..."),
      description = "The structure, for developers."
    )
  ),
  "A value's structure for developers.",
  NULL,
  "R8",
  environment()
)

#' @rdname standard_traits
#' @export
Shape <- build_trait(
  "Shape",
  list(dim = trait_method(params(x), description = "The dimensions.")),
  "A value's dimensions.",
  NULL,
  "R8",
  environment()
)

#' @rdname standard_traits
#' @export
PartialOrd <- build_trait(
  "PartialOrd",
  list(
    partial_cmp = trait_method(
      params(x, y),
      description = "The order of x relative to y, or NA when not ordered."
    )
  ),
  "An order between values of a type.",
  NULL,
  "R8",
  environment()
)

#' @rdname standard_traits
#' @export
Print <- build_trait(
  "Print",
  list(
    print = trait_method(
      params(x, "..."),
      description = "Writes the value to the console."
    )
  ),
  "A value's console output, in place of its format().",
  NULL,
  "R8",
  environment()
)

# R8 declares `Tabular` when it loads (`declare_tabular_trait()`): the
# parameters of its method `to_raven` have defaults, which the reader in Rust
# reads.

#' @rdname standard_traits
#' @export
Tabular <- NULL

#' @rdname standard_traits
#' @export
Table <- build_trait(
  "Table",
  list(),
  "A value of a table type.",
  NULL,
  "R8",
  environment()
)

#' @rdname standard_traits
#' @export
r8partial_cmp <- unclass(PartialOrd)[["generics"]][["partial_cmp"]]

# %% r8to_raven ----
# R8 binds the method `to_raven` of `Tabular` when it loads
# (`declare_tabular_trait()`).

#' A data frame, a table, or a named list of columns as a raven
#'
#' Converts a value that gives named columns ([Tabular]) to a raven: a data frame,
#' a tibble, a data.table, an R8 table, or an object of another class with an impl
#' of `Tabular`. `r8to_raven()` is the method `to_raven` of the standard trait
#' `Tabular`, a provided method: R8's impls for tables and for data frames define
#' their own, and an impl of another package that defines `columns` alone takes
#' the default, the raven of those columns. A value of a type without an impl of
#' `Tabular` and no impl of `From` of its class to [Raven] has no method
#' (`method_missing`). A value of a class with such an impl, such as a named
#' list of columns, R8's impl of `From("list")`, is converted by it, as
#' `r8convert(x, Raven)` converts it, under `reorder_levels` and
#' `round_to_microsecond`, and the raven then takes the other arguments.
#'
#' An R8 table of a declared type keeps the types, the units, and the descriptions
#' of its columns, and the rules of the type become the raven's own. `types` and
#' `rules` then change them. A rule that reads an optional column that
#' the table lacks is dropped, which a message states (`rules_dropped`).
#'
#' A column of any other value takes the type of its R vector, which is optional. A
#' factor's type holds its levels, in their order, and its ordered flag; a
#' date-time's type holds its zone, or an unset zone; and the type of doubles
#' admits `Inf` and `NaN`.
#'
#' `types` gives a column another column type, such as `type_double(na = TRUE)`,
#' which refuses `Inf` and `NaN`, or `type_factor_open()`, a factor of any levels.
#' The column's cells are checked against it, and the raven keeps it through
#' operations, documents, and saved values. A type equal to that of the vector's
#' kind, such as `type_r_double()`, is the type the column has without it.
#'
#' `rules` gives the raven's own rules, each over one row by the names of the
#' columns, in place of the rules that `x` has, its own and those of its type;
#' `list()` gives a raven without rules. Every row satisfies them at the
#' conversion and after each write.
#'
#' A table holds no row names. `r8to_raven()` takes a data frame whose row names
#' are the default integers, the compact form or `1:n`. It refuses any other, and
#' `rownames_to` keeps them in a new first column, or `drop_rownames` drops them.
#' A value of another class numbers its rows as those default integers.
#'
#' @param x A value of `type_dyn(Tabular)`, such as a data frame or an R8
#'   table, or a value with an impl of `From` to [Raven], such as a named list
#'   of columns.
#' @param ... Must be empty. Marks the end of the positional parameters:
#'   every parameter after it is passed by its full name; an entry here is
#'   refused, naming the parameter to use.
#' @param rownames_to Optional Character: The name of a new first column that
#'   holds the row names of a data frame, as R stores them, or the numbers of
#'   the rows of a value of another class, `1:n`; `NULL` for no such column.
#' @param drop_rownames Logical: Drop row names other than the default integers.
#' @param types Optional named list: A column type for each column by name: an
#'   atomic type or a factor type, with `na = TRUE` where its cells may be
#'   missing. The other columns of an R8
#'   table keep their types. The changes of storage that these types determine
#'   are made without a message.
#' @param rules Optional list of [rule()]: The raven's rules, each over one row,
#'   such as `list(rule(lo <= hi))`; a name in the list is the rule's ID. A
#'   rule that reads whole columns, such as `mean(x)`, is refused
#'   (`rule_aggregate`). They replace the rules of an R8 table; `NULL` keeps
#'   them, and `list()` removes them.
#' @param reorder_levels Logical: If TRUE, a factor whose levels are its
#'   type's levels in another order is re-coded to the declared order, which a
#'   message states (`levels_reordered`); otherwise it is refused
#'   (`levels_order`).
#' @param round_to_microsecond Logical: If TRUE, a date-time below the
#'   microsecond is rounded to the nearest microsecond, a tie to the even
#'   count, which a message states (`datetime_rounded`); otherwise it is
#'   refused (`not_microsecond`).
#' @param verbosity Integer [0, Inf): 0 writes no message and signals none, 1
#'   the rules that the raven leaves out and the summary of the changes that the
#'   call makes to the values given, grouped by kind, and 2 and above a line for
#'   each change.
#'
#' @return A value of `R8::Raven`.
#'
#' @examples
#' r8to_raven(iris)
#' r8to_raven(
#'   list(id = 1:3, dose = c(2.5, NA, 4)),
#'   types = list(dose = type_double(min = 0, na = TRUE))
#' )
#' r8to_raven(mtcars, rownames_to = "model")
#' r8to_raven(iris[51:53, ], drop_rownames = TRUE)
#' r8to_raven(data.frame(ratio = c(1, Inf, NaN)))
#' r8columns(
#'   r8to_raven(
#'     data.frame(ratio = c(0.5, NA), grade = factor(c("b", "a"))),
#'     types = list(ratio = type_double(na = TRUE), grade = type_factor_open())
#'   )
#' )
#' bp <- r8to_raven(
#'   data.frame(sbp = c(120, 135), dbp = c(80, 85)),
#'   rules = list(PRESSURES = rule(dbp < sbp, description = "dbp is below sbp."))
#' )
#' try(bp$dbp <- c(80, 140))
#'
#' @export
r8to_raven <- NULL

# The declaration of `From`, one trait whose impls carry their source as a
# type argument.
FROM_IR <- list(
  name = "From",
  description = "Conversion from a source class or type.",
  extra_type_params = 1L,
  methods = list(list(
    name = "from",
    description = "Converts x to the implementing type.",
    params = list("x")
  ))
)

#' @rdname standard_traits
#' @export
From <- function(source) {
  pos <- position_of(source)
  p <- pos[["ir"]]
  structure(
    list(
      name = "R8::From",
      ir = FROM_IR,
      generics = list(),
      defaults = list(),
      # The key of the source's impls: a qualified type name, a class, or a
      # base kind (`vector of double`).
      source = switch(
        p[["kind"]],
        named = p[["name"]],
        host_class = p[["class"]],
        pos[["key"]]
      ),
      source_ir = p
    ),
    class = c("r8_from_trait", "r8_trait")
  )
} # /R8::From


# %% r8convert ----
#' Convert a value to an R8 type
#'
#' Returns `x` when it is a value of `type`, and its upcast when `type` is an
#' ancestor of its type (`r8upcast()`). Otherwise calls the `From(source)`
#' impl of `type` for the nearest source with one: for an R8 value, its type,
#' then its ancestors through `extends`, nearest first; for an object with a
#' class, its class vector as [.class2()] gives it, with an S4 object's
#' superclasses; for an object without a class, its base kind, such as
#' `type_vec(type_double())`, then, for a matrix or an array, the shape of any
#' element, `type_matrix()`. The impl receives `x`
#' unchanged, and its result must be a value of `type`. Conversions are not
#' chained.
#'
#' A table type converts, after the impls of the sources, any value that gives
#' named columns ([Tabular]): a data frame or a value of another table. The
#' columns are checked as the constructor checks them, with every problem in
#' one error. [Raven] converts a table as [r8to_raven()] does: the raven keeps the
#' types, the units, the descriptions, and the rules.
#'
#' @section Tables of R8:
#' The type decides the columns that it declares. The result keeps everything
#' else of `x`, a raven or a value of another table type: the types, the units,
#' and the descriptions of the other columns, and the rules of `x`. A rule of `x`
#' that the type declares is held once, by the type. A rule whose ID another rule
#' of the type has takes a number, such as `BP_2`. A rule that reads a column that
#' `x` lacks is dropped, which a message states (`rules_dropped`).
#'
#' One message, of the condition class `r8_types`, lists what the declaration
#' replaces (`convert_replaced`): a bound, a set of values, a pattern, or the
#' absence of missing cells that the column states in `x` and the type does not
#' declare; a unit that the type does not declare; a description, an `of`, or a
#' source name that it declares otherwise or not at all; and each rule that takes
#' another ID or another description. A column without a unit takes the declared
#' one, and a column of another unit is refused (`unit_differs`).
#'
#' The conversion reads the cells of the columns whose types do not follow from
#' those of `x`, and of the columns that the rules to check read.
#'
#' @section Changes of storage:
#' The changes of storage that the type determines, such as a whole double
#' stored as an integer, are made without a message: the call names the type.
#' The changes that `reorder_levels` and `round_to_microsecond` permit are
#' stated in one message.
#'
#' @param x The value to convert.
#' @param type An R8 type object.
#' @param ... Must be empty. Marks the end of the positional parameters:
#'   every parameter after it is passed by its full name; an entry here is
#'   refused, naming the parameter to use.
#' @param reorder_levels Logical: If TRUE, a factor whose levels are its
#'   type's levels in another order is re-coded to the declared order, which a
#'   message states (`levels_reordered`); otherwise it is refused
#'   (`levels_order`).
#' @param round_to_microsecond Logical: If TRUE, a date-time below the
#'   microsecond is rounded to the nearest microsecond, a tie to the even
#'   count, which a message states (`datetime_rounded`); otherwise it is
#'   refused (`not_microsecond`).
#' @param verbosity Integer [0, Inf): 0 writes no message and signals none, 1
#'   the summary of the changes that the call makes to the values given,
#'   grouped by kind, and what a table type replaces, and 2 and above a line for
#'   each change.
#'
#' @return A value of `type`. A source without an impl raises
#'   `r8_dispatch_error`, and an impl's result of another type
#'   `r8_result_error`.
#'
#' @examples
#' op <- options(r8.namespace = "demo")
#' Pct <- new_struct("Pct", fields = list(p = type_double(min = 0, max = 100)))
#' impl(From(type_vec(type_double())), target = Pct, methods = list(
#'   from = function(x) Pct(p = x * 100)
#' ))
#' r8convert(0.25, Pct)$p
#' Ages <- new_table_type("Ages", columns = list(age = type_double(min = 0)))
#' r8convert(data.frame(age = c(40, 52)), Ages)
#' options(op)
#'
#' @export
r8convert <- function(
  x,
  type,
  ...,
  reorder_levels = FALSE,
  round_to_microsecond = FALSE,
  verbosity = 1L
) {
  if (...length() > 0L) {
    .refuse_dots(...)
  }
  if (!inherits(type, "r8_type")) {
    refuse_argument("type", type, "type")
  }
  check_flag(reorder_levels, "reorder_levels")
  check_flag(round_to_microsecond, "round_to_microsecond")
  mode <- .Call(
    .r8_c_enter,
    verbosity,
    FALSE, # explicit
    FALSE, # reorder_levels
    FALSE, # round_to_microsecond
    FALSE, # remove_attributes
    FALSE # drop_members
  )
  on.exit(.Call(.r8_c_leave, mode), add = TRUE)
  target <- attr(type, "r8_name")
  r8 <- is_value(x)
  if (r8) {
    require_current(x)
  }
  if (r8 && identical(value_type(x), target)) {
    return(x)
  }
  struct <- r8 && is.null(value_variant(x))
  ancestors <- if (struct) r8ancestors(x) else character()
  # A child converts to an ancestor by upcast.
  if (target %in% ancestors) {
    return(r8upcast(x, type))
  }
  key <- from_key(x, target)
  if (!is.null(key)) {
    return(convert_from(
      key,
      target,
      x,
      verbosity,
      reorder_levels,
      round_to_microsecond
    ))
  }
  if (r8 && identical(target, "R8::Raven") && inherits(x, "r8_table")) {
    return(r8to_raven(x, verbosity = verbosity))
  }
  if (inherits(type, "r8_table_type") && is_tabular(x)) {
    table <- r8 && inherits(x, "r8_table")
    given <- if (!table) tabular_value(x)
    check_rownames(x)
    # R8's own conversion to the type named: explicit, under the permissions;
    # an impl of `From` above is the code of its package.
    explicit <- .Call(
      .r8_c_enter,
      verbosity,
      TRUE, # explicit
      reorder_levels,
      round_to_microsecond,
      FALSE, # remove_attributes
      FALSE # drop_members
    )
    out <- table_new(
      target,
      given,
      type,
      verbosity,
      from = if (table) x
    )
    .Call(.r8_c_leave, explicit)
    return(out)
  }
  r8_fail(
    "from_impl_missing",
    target = target,
    sources = from_sources(x, ancestors)
  )
} # /R8::r8convert


# %% from_sources ----
#' The sources of the `From` impls that could convert a value, for a refusal
#'
#' In the order in which `r8convert()` prefers them: an R8 value's type, then
#' its ancestors, nearest first, and `R8::Raven` for a table; an object's class
#' vector, as `.class2()` gives it, with an S4 object's superclasses; or the
#' base keys of an object without a class (`r8_base_keys()`).
#'
#' @param x Any object.
#' @param ancestors Character: The ancestors of the type of the R8 value `x`.
#'
#' @return Character.
#'
#' @keywords internal
#' @noRd
from_sources <- function(x, ancestors = character()) {
  if (is_value(x)) {
    # Every table is a raven, the open table of no declared column.
    raven <- if (inherits(x, "r8_table")) "R8::Raven"
    unique(c(value_type(x), ancestors, raven))
  } else if (is.list(f <- dispatch_facts(x))) {
    gsub("\"", "", r8_base_keys(f[["typeof"]], f[["dims"]]), fixed = TRUE)
  } else {
    f
  }
} # /R8::from_sources


# %% from_key ----
#' The impl of `From` that converts a value to a type
#'
#' The dispatch cache holds the key by the type and the value's dispatch key
#' (`dispatch_key()`).
#'
#' @param x Any object.
#' @param target Character: The qualified name of the type.
#'
#' @return Character: The impl's key, or `NULL` where none converts `x`. Two
#'   impls that `x` fits equally, on classes of one name in two packages, raise
#'   `r8_dispatch_error`.
#'
#' @keywords internal
#' @noRd
from_key <- function(x, target) {
  at <- dispatch_key(x)
  if (!is.null(at)) {
    held <- if (.Call(.r8_c_current)) {
      .r8_dispatch[["R8::From|from"]][[target]][[at]]
    }
    if (!is.null(held)) {
      return(if (length(held) > 0L) held)
    }
  }
  generation <- .Call(.r8_c_generation)
  a <- dispatch_args(list(x))
  r <- unwrap(r8_from_key(target, a[["types"]], a[["chains"]]))
  if (!is.null(at)) {
    # `character()` states that no impl converts a value of the key `at`.
    held <- if (is.null(r)) character() else r
    cache_impl("R8::From|from", c(target, at), held, generation)
  }
  r
} # /R8::from_key


# %% convert_from ----
#' The value that an impl of `From` gives, checked to be of its target
#'
#' The one path of a conversion through `From`: of [r8convert()], and of an
#' argument that a method takes after its conversion (`converted_first()`). A
#' result that is no value of `target` raises `r8_result_error`
#' (`from_impl_result`).
#'
#' @param key Character: The key of the impl of `R8::From`.
#' @param target Character: The qualified name of the impl's type.
#' @param x The value to convert.
#' @param verbosity,reorder_levels,round_to_microsecond As [r8convert()] takes
#'   them.
#'
#' @return A value of the type `target`.
#'
#' @keywords internal
#' @noRd
convert_from <- function(
  key,
  target,
  x,
  verbosity,
  reorder_levels,
  round_to_microsecond
) {
  fn <- .r8_impls[[key]][["from"]]
  # An impl of another package is the code of that package and runs without the
  # permissions of the call.
  out <- if (identical(topenv(environment(fn)), topenv())) {
    from_call(fn, x, verbosity, reorder_levels, round_to_microsecond)
  } else {
    fn(x)
  }
  if (is_value(out) && identical(value_type(out), target)) {
    return(out)
  }
  s <- r8_key_positions(key)[[2L]]
  if (is_host_key(s)) {
    s <- host_key_class(s)
  }
  r8_fail(
    "from_impl_result",
    source = if (grepl("::", s, fixed = TRUE)) {
      paste0("`", s, "`")
    } else {
      encodeString(s, quote = "\"")
    },
    target = target,
    received = out
  )
} # /R8::convert_from


# %% from_call ----
#' Call an impl of `From` that R8 declares
#'
#' An impl that R8 declares, such as `From("list")` for [Raven], converts
#' under the permissions of the call, `reorder_levels` and
#' `round_to_microsecond`, as an explicit conversion.
#'
#' @param fn The function of an impl that R8 declares.
#' @param x The value to convert.
#' @param verbosity,reorder_levels,round_to_microsecond As [r8convert()] takes
#'   them.
#'
#' @return The impl's result.
#'
#' @keywords internal
#' @noRd
from_call <- function(fn, x, verbosity, reorder_levels, round_to_microsecond) {
  mode <- .Call(
    .r8_c_enter,
    verbosity,
    TRUE, # explicit
    reorder_levels,
    round_to_microsecond,
    FALSE, # remove_attributes
    FALSE # drop_members
  )
  on.exit(.Call(.r8_c_leave, mode), add = TRUE)
  fn(x)
} # /R8::from_call


# %% r8converter ----
#' A conversion function for an R8 type
#'
#' Returns `function(x) r8convert(x, type)`, which a type's package exports
#' under a name of its choice, such as `as_granges()`. The converter is also
#' the generic of the conversions to `type`: `implement(as_target, Source)
#' <- function(x) ...` declares the conversion from the R8 type `Source`, and
#' `implement(as_target, type_vec(type_character())) <- function(x) ...` the
#' conversion from character vectors, each an impl of `From(source)` for
#' `type`.
#'
#' @param type An R8 type object.
#'
#' @return `r8converter()`: A function of class `r8_converter`.
#'   `print()`: `x`, invisibly.
#'
#' @examples
#' op <- options(r8.namespace = "demo")
#' Pct <- new_struct("Pct2", fields = list(p = type_double(min = 0, max = 100)))
#' as_pct <- r8converter(Pct)
#' implement(as_pct, type_vec(type_double())) <- function(x) Pct(p = x * 100)
#' as_pct(0.5)$p
#' as_pct
#' options(op)
#'
#' @export
r8converter <- function(type) {
  if (!inherits(type, "r8_type")) {
    refuse_argument("type", type, "type")
  }
  force(type)
  structure(
    function(x) r8convert(x, type),
    class = c("r8_converter", "function")
  )
} # /R8::r8converter


# %% converter_target ----
#' The target type object of a converter
#'
#' @param f A function of class `r8_converter`.
#'
#' @return An R8 type object.
#'
#' @keywords internal
#' @noRd
converter_target <- function(f) {
  get("type", envir = environment(f), inherits = FALSE)
} # /R8::converter_target


# %% print.r8_converter ----
#' @rdname r8converter
#' @param x A function of class `r8_converter`.
#' @param ... Passed to `print()` of the text: `output_type` and `theme`.
#' @export
print.r8_converter <- function(x, ...) {
  target <- converter_target(x)
  text <- r8_converter_text(
    attr(target, "r8_name"),
    inherits(target, "r8_table_type")
  )
  print(new_r8_text(text), ...)
  invisible(x)
} # /R8::print.r8_converter


# %% declare_conversion ----
#' Declare a conversion through a converter
#'
#' `implement(converter, source) <- fn` lowers to `impl(From(source),
#' Target, methods = list(from = fn))`.
#'
#' @param converter A function of class `r8_converter`.
#' @param source An R8 type object, or Character: a class name.
#' @param fn Function: The conversion, of one argument `x`.
#' @param env Environment: The declaring environment.
#'
#' @return `NULL`, invisibly.
#'
#' @keywords internal
#' @noRd
declare_conversion <- function(converter, source, fn, env) {
  target <- converter_target(converter)
  if (!is_position(source)) {
    r8_fail(
      "converter_source_invalid",
      name = attr(target, "r8_name")
    )
  }
  check_method_formals(
    fn,
    "x",
    paste0("r8converter(", sub("^.*::", "", attr(target, "r8_name")), ")")
  )
  impl_declare(From(source), target, list(from = fn), NULL, env)
} # /R8::declare_conversion


# %% @.r8_struct_type ----
#' Items of a struct type
#'
#' `Type@from(x)` converts `x` with the type's `From` impls, as
#' `r8converter(Type)(x)` does.
#'
#' @param object A struct type object.
#' @param name The item's name.
#'
#' @return The item.
#'
#' @rdname new_struct
#' @export
`@.r8_struct_type` <- function(object, name) {
  name <- as.character(substitute(name))
  if (identical(name, "from")) {
    return(r8converter(object))
  }
  r8_fail(
    "unknown_item",
    name = name,
    type = attr(object, "r8_name")
  )
} # /R8::@.r8_struct_type


# %% declare_tabular_trait ----
#' Declare the standard trait `Tabular` and bind `r8to_raven()`
#'
#' `Tabular` has the required method `columns` and the provided method
#' `to_raven`, whose default implementation is the raven of the columns that
#' `columns` gives (`raven_from()`). R8's impls for tables and data frames
#' define their own `to_raven` (`declare_tabular()`).
#'
#' @param ns Environment: R8's namespace.
#'
#' @return `NULL`, invisibly.
#'
#' @keywords internal
#' @noRd
declare_tabular_trait <- function(ns) {
  # The arguments of `params()` as a quoted call, which R CMD check does not
  # read as variables.
  declared <- quote(
    params(
      x,
      "*",
      rownames_to = NULL,
      drop_rownames = arg(type_logical(), default = FALSE),
      types = NULL,
      rules = NULL,
      reorder_levels = arg(type_logical(), default = FALSE),
      round_to_microsecond = arg(type_logical(), default = FALSE),
      verbosity = arg(
        type_integer(min = 0L, whole_doubles = TRUE),
        default = 1L
      )
    )
  )
  tabular <- build_trait(
    "Tabular",
    list(
      columns = trait_method(
        read_params(list(quote(x)), environment()),
        description = "The columns, a named list of vectors of one length."
      ),
      to_raven = trait_method(
        read_params(as.list(declared)[-1L], environment()),
        description = "A raven of the columns.",
        # The provided method: the raven of the columns that `columns` gives.
        default_impl = function(
          x,
          rownames_to,
          drop_rownames,
          types,
          rules,
          reorder_levels,
          round_to_microsecond,
          verbosity
        ) {
          raven_from(
            x,
            "columns",
            rownames_to,
            drop_rownames,
            types,
            rules,
            reorder_levels,
            round_to_microsecond,
            verbosity
          )
        }
      )
    ),
    "A value that gives named columns.",
    NULL,
    "R8",
    ns
  )
  assign("Tabular", tabular, envir = ns)
  assign(
    "r8to_raven",
    unclass(tabular)[["generics"]][["to_raven"]],
    envir = ns
  )
  invisible(NULL)
} # /R8::declare_tabular_trait


# The native symbols of R8's C routines that R calls through `.Call()`
# (`r8_native_symbols()`), set when the package loads.
.r8_native <- new.env(parent = emptyenv())

# The functions of the rule dialect as R writes them, each bound to `TRUE`
# (`rule_word_names()`), set when the package loads.
.r8_rule_words <- new.env(parent = emptyenv())

# The native symbol of the C routine `invoke`, bound when the package loads,
# which a compiled method's wrapper calls.
.r8_c_invoke <- NULL

# %% .onAttach ----
.onAttach <- function(libname, pkgname) {
  # The threads of the table functions; an invalid option waits for the first
  # call that reads it. The text states the setting `string_writes` where it
  # is "direct", which no call states; an invalid value of it also waits for
  # the first call that reads it.
  threads <- tryCatch(threads_of(NULL), error = function(e) {
    r8_builtin_threads()
  })
  packageStartupMessage(r8_startup_text(
    getNamespaceVersion(pkgname)[["version"]],
    threads
  ))
}


# %% .onUnload ----
.onUnload <- function(libpath) {
  removeTaskCallback(R8_COMMAND_END)
  invisible(NULL)
} # /R8::.onUnload


# %% .onLoad ----
.onLoad <- function(libname, pkgname) {
  list2env(r8_native_symbols(), envir = .r8_native)
  .Call(.r8_native[["namespace"]], topenv())
  # The environment variables of R8's settings, whose values every later call
  # takes.
  r8_read_environment()
  # From here, the reader of parameters in Rust reads every declaration.
  .r8_reader[["loaded"]] <- TRUE
  # An unknown value of the option waits for the first call that reads it.
  try(sync_math(), silent = TRUE)
  for (w in rule_word_names()) {
    assign(w, TRUE, envir = .r8_rule_words)
  }
  ns <- topenv()
  assign(".r8_c_find", .r8_native[["find"]], envir = ns)
  assign(".r8_c_replaced", .r8_native[["replaced"]], envir = ns)
  assign(".r8_c_find2", .r8_native[["find2"]], envir = ns)
  assign(".r8_c_find3", .r8_native[["find3"]], envir = ns)
  assign(".r8_c_key", .r8_native[["key"]], envir = ns)
  assign(".r8_c_current", .r8_native[["current"]], envir = ns)
  assign(".r8_c_generation", .r8_native[["generation"]], envir = ns)
  assign(".r8_c_store", .r8_native[["store"]], envir = ns)
  assign(".r8_c_invoke", .r8_native[["invoke"]], envir = ns)
  assign(".r8_c_call", .r8_native[["call"]], envir = ns)
  assign(".r8_c_result", .r8_native[["result"]], envir = ns)
  assign(".r8_c_variant", .r8_native[["variant"]], envir = ns)
  assign(".r8_c_is_variant", .r8_native[["is_variant"]], envir = ns)
  assign(".r8_c_type", .r8_native[["type"]], envir = ns)
  assign(".r8_c_variant_of", .r8_native[["variant_of"]], envir = ns)
  assign(".r8_c_is_value", .r8_native[["is_value"]], envir = ns)
  assign(".r8_c_names", .r8_native[["names"]], envir = ns)
  assign(".r8_c_require", .r8_native[["require"]], envir = ns)
  assign(".r8_c_get", .r8_native[["get"]], envir = ns)
  assign(".r8_c_fields", .r8_native[["fields"]], envir = ns)
  assign(".r8_c_check", .r8_native[["check"]], envir = ns)
  assign(".r8_c_native", .r8_native[["native"]], envir = ns)
  assign(".r8_c_value", .r8_native[["value"]], envir = ns)
  assign(".r8_c_heard", .r8_native[["heard"]], envir = ns)
  assign(".r8_c_enter", .r8_native[["enter"]], envir = ns)
  assign(".r8_c_leave", .r8_native[["leave"]], envir = ns)
  assign(".r8_c_inform", .r8_native[["inform"]], envir = ns)
  assign(".r8_c_companion", .r8_native[["companion"]], envir = ns)
  assign(".r8_c_set", .r8_native[["set"]], envir = ns)
  assign(".r8_c_set_cells", .r8_native[["set_cells"]], envir = ns)
  assign(".r8_c_get_cells", .r8_native[["get_cells"]], envir = ns)
  claim_namespace("R8", "R8")
  declare_tabular_trait(ns)
  for (t in list(Display, Debug, Shape, PartialOrd, Print, Tabular, Table)) {
    register_trait(t, "R8")
  }
  register_trait(
    structure(
      list(
        name = "R8::From",
        ir = FROM_IR,
        generics = list(),
        defaults = list()
      ),
      class = "r8_trait"
    ),
    "R8"
  )
  # The type of the tables without declared columns.
  assign(
    "Raven",
    new_table_type(
      "Raven",
      open = TRUE,
      description = "A table of any columns."
    ),
    envir = ns
  )
  declare_tabular(ns)
  declare_report()
  declare_file_report()
  declare_columns()
  declare_style()
  declare_diagnostic()
  declare_changes()
  declare_settings()
  declare_own(ns)
  declare_map(ns)
  declare_selections(ns)
}
