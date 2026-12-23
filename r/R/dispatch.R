# dispatch.R
# ::R8::
# 2026- EDG rtemis.org

# Multiple dispatch in R: the dispatched arguments of a generic or trait
# method, the tuples of types an impl names, the keys of the dispatch tables,
# and the selection of a call's impl by the runtime's rule of dispatch.
# spec: R8/class-system#multiple-dispatch

# The most dispatched arguments a generic takes, one C routine per count.
MAX_DISPATCH <- 3L


# %% param_names ----
#' The names of an IR method's parameters
#'
#' @param params List: The `params` of an IR method, each a name or a list
#'   with `name`.
#'
#' @return Character.
#'
#' @keywords internal
#' @noRd
param_names <- function(params) {
  vapply(
    params,
    function(p) if (is.list(p)) p[["name"]] else p,
    character(1)
  )
} # /R8::param_names


# %% method_formal_names ----
#' The formals of a method of an IR method
#'
#' The generic calls a method with each of its parameters by name, and with
#' its `...` where `...` takes entries. A method's formals are the
#' parameters in the order of the generic's formals: the positional ones,
#' `...` where the declaration holds it, then the parameters that take their
#' arguments by name alone. A generic whose `...` marks the boundary alone
#' (`"*"`) passes no entry, and its methods take its parameters without `...`.
#' spec: R8/class-system#keyword-only-parameters
#'
#' @param m List: An IR method, with `params` and, where it has one,
#'   `positional`.
#'
#' @return Character.
#'
#' @keywords internal
#' @noRd
method_formal_names <- function(m) {
  names <- param_names(m[["params"]])
  k <- m[["positional"]]
  if (is.null(k)) {
    return(names)
  }
  named <- names[names != "..."]
  c(
    named[seq_len(k)],
    if (any(names == "...")) "...",
    named[seq_along(named) > k]
  )
} # /R8::method_formal_names


# %% dispatch_names ----
#' The parameters an IR method dispatches on
#'
#' Those marked `dispatch`, or else the first.
#'
#' @param params List: The `params` of an IR method.
#'
#' @return Character.
#'
#' @keywords internal
#' @noRd
dispatch_names <- function(params) {
  marked <- vapply(
    params,
    function(p) is.list(p) && isTRUE(p[["dispatch"]]),
    logical(1)
  )
  names <- param_names(params)
  if (any(marked)) names[marked] else names[1L]
} # /R8::dispatch_names


# %% check_dispatch ----
#' Check the dispatched arguments of a generic or trait method
#'
#' @param dispatch Optional Character: The names; `NULL` for the first
#'   argument.
#' @param args Character: The formal argument names.
#' @param label Character: The generic or method, for messages.
#' @param replacement Logical: A replacement generic or method.
#'
#' @return Character: The dispatched argument names, in formal order.
#'
#' @keywords internal
#' @noRd
check_dispatch <- function(dispatch, args, label, replacement = FALSE) {
  # The arguments of `implement<-` after the types it names.
  reserved <- intersect(dispatch %||% args[[1L]], c("return_type", "value"))
  if (length(reserved) > 0L) {
    r8_fail(
      "dispatch_name_reserved",
      label = label,
      reserved = reserved[[1L]]
    )
  }
  if (is.null(dispatch)) {
    return(args[[1L]])
  }
  if (
    !is.character(dispatch) ||
      length(dispatch) == 0L ||
      anyNA(dispatch) ||
      anyDuplicated(dispatch) > 0L
  ) {
    r8_fail(
      "dispatch_invalid",
      label = label
    )
  }
  unknown <- setdiff(dispatch, setdiff(args, "..."))
  if (length(unknown) > 0L) {
    r8_fail(
      "unknown_dispatch_argument",
      label = label,
      args = setdiff(args, "..."),
      unknown = unknown
    )
  }
  if (length(dispatch) > MAX_DISPATCH) {
    r8_fail(
      "dispatch_count",
      label = label,
      max_dispatch = MAX_DISPATCH
    )
  }
  # R calls a replacement as `f<-`(x, value = v), so it dispatches on its
  # first argument alone.
  if (replacement && !identical(dispatch, args[[1L]])) {
    r8_fail(
      "replacement_generic_dispatch",
      label = label
    )
  }
  args[args %in% dispatch]
} # /R8::check_dispatch


# %% dispatch_params ----
#' The IR parameters of a signature with its dispatched arguments
#'
#' A signature that dispatches on its first argument alone carries no mark.
#'
#' @param args Character: The formal argument names.
#' @param dispatch Character: The dispatched argument names.
#'
#' @return List: The IR `params`.
#'
#' @keywords internal
#' @noRd
dispatch_params <- function(args, dispatch) {
  if (identical(dispatch, args[[1L]])) {
    return(as.list(args))
  }
  lapply(args, function(a) {
    if (a %in% dispatch) list(name = a, dispatch = TRUE) else a
  })
} # /R8::dispatch_params


# %% tuple_key ----
#' The key of an impl's tuple of positions
#'
#' @param positions Character: Each position's qualified type name, or
#'   `"any"`.
#'
#' @return Character: The positions joined by commas; a single position is
#'   its name, the key of single dispatch.
#'
#' @keywords internal
#' @noRd
tuple_key <- function(positions) {
  paste(positions, collapse = ",")
} # /R8::tuple_key


# %% impl_tuple ----
#' The tuple of positions that an `implement()` or `impl()` call names
#'
#' Types are matched to the dispatched arguments as R matches a call's
#' arguments: by name, then the unnamed ones in order; an argument not given
#' is any.
#'
#' @param types List: R8 type objects or host classes (`position_of()`), each
#'   with a name or without one.
#' @param dispatch Character: The dispatched argument names.
#' @param label Character: The generic or trait, for messages.
#'
#' @return Character: One position key per dispatched argument, a qualified
#'   type name, a host class's name in double quotes, or `"any"`, with the
#'   positions' IR as the attribute `ir`.
#'
#' @keywords internal
#' @noRd
impl_tuple <- function(types, dispatch, label) {
  if (length(types) == 0L) {
    r8_fail(
      "impl_without_type",
      label = label,
      dispatch = dispatch
    )
  }
  nms <- names(types) %||% rep("", length(types))
  named <- nms[nzchar(nms)]
  bad <- setdiff(named, dispatch)
  if (length(bad) > 0L) {
    r8_fail(
      "impl_argument_not_dispatched",
      label = label,
      dispatch = dispatch,
      bad = bad
    )
  }
  if (anyDuplicated(named) > 0L) {
    r8_fail("impl_argument_twice", label = label, dispatch = dispatch)
  }
  out <- stats::setNames(rep("any", length(dispatch)), dispatch)
  ir <- stats::setNames(
    rep(list(list(kind = "any")), length(dispatch)),
    dispatch
  )
  for (n in named) {
    p <- position_of(types[[match(n, nms)]])
    out[[n]] <- p[["key"]]
    ir[[n]] <- p[["ir"]]
  }
  free <- setdiff(dispatch, named)
  unnamed <- types[!nzchar(nms)]
  if (length(unnamed) > length(free)) {
    r8_fail(
      "impl_types_count",
      label = label,
      n_dispatch = length(dispatch),
      dispatch = dispatch,
      n_types = length(types)
    )
  }
  for (k in seq_along(unnamed)) {
    p <- position_of(unnamed[[k]])
    out[[free[[k]]]] <- p[["key"]]
    ir[[free[[k]]]] <- p[["ir"]]
  }
  structure(unname(out), ir = unname(ir))
} # /R8::impl_tuple


# The implicit classes: the names that `.class2()` derives from an object
# without a class attribute, from its type and `dim` attribute.
IMPLICIT_CLASSES <- c(
  "NULL",
  "integer",
  "double",
  "numeric",
  "character",
  "logical",
  "complex",
  "raw",
  "list",
  "function",
  "matrix",
  "array",
  "environment",
  "name",
  "call"
)


# %% dispatch_facts ----
#' What dispatch reads of an object other than an R8 value
#'
#' @param x An object.
#'
#' @return For an object with a class attribute, an S4 object, or a language
#'   object, its class vector as `.class2()` gives it, and `s4_facts()` for an
#'   S4 object; for another, a list of `typeof`, its type, and `dims`, the
#'   number of elements of its `dim`, from which the core decides its base kind.
#'
#' @keywords internal
#' @noRd
dispatch_facts <- function(x) {
  if (isS4(x)) {
    return(s4_facts(x))
  }
  if (is.object(x) || is.language(x)) {
    return(.class2(x))
  }
  list(typeof = typeof(x), dims = length(dim(x)))
} # /R8::dispatch_facts


# %% s4_facts ----
#' The classes of an S4 object and the packages that define them
#'
#' The class attribute of the object states its own class and package, by which
#' `methods::getClassDef()` finds the definition: a name without the package
#' gives the class that R caches under the name, of whichever package, as
#' `.class2()` does. The definition holds the package of each class that the
#' class extends, and the class and the package for which it was recorded.
#'
#' @param x An S4 object.
#'
#' @return Character: The class vector, whose attribute `package` holds a
#'   package for each class, `""` for every class of an object that states no
#'   package. An object whose class R does not find has its own class alone.
#'
#' @keywords internal
#' @noRd
s4_facts <- function(x) {
  class <- attr(x, "class", exact = TRUE)
  own <- attr(class, "package", exact = TRUE)
  if (is.null(own)) {
    classes <- .class2(x)
    return(structure(classes, package = rep("", length(classes))))
  }
  def <- tryCatch(
    suppressMessages(methods::getClassDef(class)),
    error = function(e) NULL
  )
  if (is.null(def)) {
    return(structure(as.character(class), package = own))
  }
  # The classes of a conditional `setIs()` are left out, as `.class2()` does.
  extended <- methods::extends(def, maybe = FALSE)[-1L]
  # `setClassUnion()` writes the union into the class that R caches under each
  # member's name, of whichever package. Each extension states the class that it
  # was recorded for, and one recorded for another package's is left out.
  extended <- extended[vapply(
    def@contains[extended],
    function(e) {
      identical(attr(e@subClass, "package", exact = TRUE) %||% own, own)
    },
    NA
  )]
  packages <- vapply(
    def@contains[extended],
    function(e) attr(e@superClass, "package", exact = TRUE) %||% "",
    ""
  )
  structure(
    c(as.character(class), extended),
    package = c(own, unname(packages))
  )
} # /R8::s4_facts


# %% dispatch_args ----
#' What dispatch reads of the dispatched arguments of a call
#'
#' @param args List: The values of the dispatched arguments.
#'
#' @return List: `types`, the R8 type of each argument, `NA` for another
#'   object, and `chains`, for each other object, what `dispatch_facts()`
#'   gives, `NULL` for an R8 value.
#'
#' @keywords internal
#' @noRd
dispatch_args <- function(args) {
  if (length(args) == 1L) {
    x <- args[[1L]]
    if (is_value(x)) {
      return(list(types = value_type(x), chains = list(NULL)))
    }
    return(list(types = NA_character_, chains = list(dispatch_facts(x))))
  }
  r8 <- vapply(args, is_value, logical(1))
  list(
    types = ifelse(
      r8,
      vapply(args, function(a) value_type(a) %||% NA_character_, ""),
      NA_character_
    ),
    chains = lapply(seq_along(args), function(i) {
      if (!r8[[i]]) dispatch_facts(args[[i]])
    })
  )
} # /R8::dispatch_args


# %% host_class ----
#' A class of another class system
#'
#' Names a class that R8 did not declare: an S3 class, an implicit class of a
#' kind without a field type, such as `"list"`, `"function"`, or `"NULL"`, an
#' S4 class, or an S7 class. It is a dispatched position of an impl of an R8
#' generic or trait, and a field type inside `optional()`. A dispatched
#' position on a class matches an object whose class vector, as [.class2()]
#' reports it, contains the class; the nearer the class is to the front of that
#' vector, the more specific the impl. An implicit class matches an object of
#' its kind without a class attribute and without `dim`. In `implement()`,
#' `impl()`, `r8method()`, and `r8next_impl()`, a string is shorthand for
#' `host_class()` of an S3 or implicit class, and an S4 class object, as
#' `methods::getClass()` returns it, for `host_class()` of that S4 class.
#'
#' A dispatched position names the objects that a field type states by the
#' field type, which matches one kind exactly: `type_vec(type_double())` a
#' double vector without `dim`, `type_matrix(type = type_double())` a matrix of
#' doubles, `type_matrix()` a matrix of any element, after one of its element
#' type, and `type_factor_open()`, `type_date()`, `type_posixct_open()`, and
#' `type_civil_datetime()` the classes `factor`, `Date`, `POSIXct`, and
#' `r8_civil_datetime`. A type that constrains its class,
#' such as `type_double(min = 0)`, a factor of stated levels, or a date-time of
#' a stated or unset zone, names no position. A matrix matches no vector
#' position. The names of these kinds as strings,
#' such as `"double"`, `"numeric"`, or `"matrix"`, are refused with the field
#' type to write.
#'
#' An impl on a host class is declared by the package of the generic or
#' trait, or by the package that `package` names.
#'
#' Most uses name the class alone: `host_class("tbl_df")` for a tibble,
#' `host_class("data.table")`, or `host_class("lm")`. `package` and `system`
#' are needed for an S4 class, and an S7 class is given as its class object.
#'
#' @section A field of an R class:
#' A field of `optional(host_class(class))` holds an object whose class
#' vector contains `class`, unchanged: R8 neither checks its contents nor
#' converts it, so a grouped tibble keeps its groups and a `data.table`
#' its key and its reference semantics. The field is host-only: a document
#' writes it as `null`, [r8equal()] compares it with [identical()], and
#' [r8hash()] reads its place and not its contents. Since a document cannot carry it, the field is
#' declared inside [optional()], and `host_class()` outside one is
#' refused (`host_outside_option`). A class without a package whose objects a
#' field type states (`logical`, `integer`, `double`, `numeric`, `character`,
#' `raw`, `matrix`, `array`, `factor`, `Date`, `POSIXct`, and
#' `r8_civil_datetime`) is refused in a field, a parameter, and a return type
#' (`host_class_field_type`), and at a dispatched position
#' (`dispatched_position_field_type`), with that field type as the suggestion,
#' such as `type_vec(type_double())` for `"numeric"`. [r8validate()] checks such an object
#' against a table type where the code needs it. A field of [type_table()]
#' checks each column and stores a plain `data.frame`, converting a tibble
#' or a `data.table` with a message.
#'
#' @param class Character: The name of the class as `class(x)` lists it,
#'   such as `"tbl_df"` for a tibble, not `"tibble"`; an object matches when
#'   any element of its class vector is `class`, so `"data.frame"` also
#'   matches a tibble and a `data.table`. Or an S7 class object, which names
#'   its own class and package.
#' @param ... Must be empty. Marks the end of the positional parameters:
#'   every parameter after it is passed by its full name; an entry here is
#'   refused, naming the parameter to use.
#' @param package Character: The package that defines the class. It decides
#'   which package may declare an impl on the class (the package it names may,
#'   beside the package of the generic or trait), and appears where R8 prints
#'   the class. Required for an S4 class, which an object of the class of that
#'   package matches, or of a class that extends it. An object states no
#'   package of its S3 class: a field and a dispatched position match an S3
#'   class by its name, and a second impl on a class of the same name is
#'   refused. Not taken by an implicit class.
#' @param system Character: The class system. Left out, an S3 class, or the
#'   implicit class of one of the names below. `"s3"`: a name in an object's
#'   `class` attribute. `"implicit"`: a name that `.class2()` derives from
#'   an object without a class attribute, from its type and `dim` attribute:
#'   `NULL`, `integer`, `double`, `numeric`, `character`, `logical`,
#'   `complex`, `raw`, `list`, `function`, `matrix`, `array`,
#'   `environment`, `name`, or `call`; a string naming one of these is
#'   implicit, and `"s3"` given with one is refused. `"s4"`: a class defined
#'   with `methods::setClass()`, which requires `package`; `r8register()`
#'   checks at load that the package defines an S4 class of that name. Where
#'   `pkgload::load_all()` loads two packages that each define a class of one
#'   name, R may record the wrong one as the class of an object or as the class
#'   that a subclass extends. R's own S3 dispatch keeps the superclasses of an
#'   S4 class by its name alone, so an S3 generic called on an object of the
#'   second class of a name may look for the methods of the first one's
#'   superclasses.
#'   `"s7"`: a class of `S7::new_class()`, with `package` the package that
#'   defines it, or `""` for a class defined outside a package; an S7 class
#'   object given as `class` names its own name and package.
#'
#' @return An object of class `r8_host_class`, which is also a field type:
#'   `optional(host_class("lm"))` declares a field that holds an object whose
#'   class vector contains `"lm"`, host-only, absent from documents and from
#'   the content hash.
#'
#' @examples
#' op <- options(r8.namespace = "hosts")
#' shape_text <- generic("shape_text", params(x))
#' implement(shape_text, "data.frame") <- function(x) paste(nrow(x), "rows")
#' implement(shape_text, type_matrix()) <- function(x) {
#'   paste(nrow(x), "by", ncol(x))
#' }
#' shape_text(data.frame(a = 1:3))
#' shape_text(diag(2))
#' field(optional(host_class("lm")), context = TRUE)
#' # A field that holds a data frame of any class as given.
#' Snapshot <- new_struct(
#'   "Snapshot",
#'   fields = list(data = optional(host_class("data.frame")))
#' )
#' d <- data.frame(a = 1:3)
#' identical(Snapshot(data = d)$data, d)
#' options(op)
#'
#' @export
host_class <- function(
  class,
  ...,
  package = "",
  system = c("s3", "s4", "implicit", "s7")
) {
  if (...length() > 0L) {
    .refuse_dots(...)
  }
  if (inherits(class, S7_KINDS)) {
    return(s7_host_class(class))
  }
  given <- !missing(system)
  system <- match.arg(system)
  if (
    !is.character(class) ||
      length(class) != 1L ||
      is.na(class) ||
      !nzchar(class)
  ) {
    r8_fail("host_class_class_invalid")
  }
  if (!is.character(package) || length(package) != 1L || is.na(package)) {
    r8_fail("host_class_package_invalid")
  }
  if (grepl("::", class, fixed = TRUE)) {
    parts <- strsplit(class, "::", fixed = TRUE)[[1L]]
    r8_fail(
      "host_class_qualified",
      x_class = class,
      parts = parts[[length(parts)]],
      parts_2 = parts[[1L]]
    )
  }
  if (identical(class, "ANY")) {
    r8_fail("host_class_any")
  }
  if (identical(class, "r8_value")) {
    r8_fail("host_class_r8_value")
  }
  if (identical(system, "s4") && !nzchar(package)) {
    r8_fail(
      "host_class_s4_package_missing",
      x_class = class
    )
  }
  if (class %in% IMPLICIT_CLASSES) {
    if (given && !identical(system, "implicit")) {
      r8_fail(
        "host_class_implicit_system",
        x_class = class
      )
    }
    system <- "implicit"
  } else if (identical(system, "implicit")) {
    r8_fail(
      "host_class_not_implicit",
      implicit = IMPLICIT_CLASSES,
      class_name = class
    )
  }
  if (identical(system, "implicit") && nzchar(package)) {
    r8_fail(
      "host_class_implicit_package",
      x_class = class
    )
  }
  if (identical(system, "s7") && nzchar(package)) {
    # S7 writes a class of a package as `pkg::Class` in the class vector.
    class <- paste0(package, "::", class)
  }
  structure(
    list(
      kind = "host_class",
      host = "r",
      package = package,
      class = class,
      system = system
    ),
    class = c("r8_host_class", "r8_field_type")
  )
} # /R8::host_class


# The classes of the objects that S7 declares types with: a class, a union, a
# base class, and an S3 class.
S7_KINDS <- c("S7_class", "S7_union", "S7_base_class", "S7_S3_class")


# %% s7_host_class ----
#' The host class of an S7 class object
#'
#' Reads the attributes `name` and `package` of an object that
#' `S7::new_class()` returned, without a call of S7.
#'
#' @param x An S7 class object.
#'
#' @return An `r8_host_class` of the system `"s7"`.
#'
#' @keywords internal
#' @noRd
s7_host_class <- function(x) {
  name <- attr(x, "name", exact = TRUE)
  if (
    !inherits(x, "S7_class") ||
      !is.character(name) ||
      length(name) != 1L ||
      !nzchar(name)
  ) {
    r8_fail("host_class_s7_invalid")
  }
  package <- attr(x, "package", exact = TRUE) %||% ""
  host_class(name, package = package, system = "s7")
} # /R8::s7_host_class


# %% as_host_class ----
#' The host class that a string or an S4 class object names
#'
#' @param x A string, an `r8_host_class`, or an S4 class object.
#'
#' @return An `r8_host_class`, or `NULL` when `x` names no host class.
#'
#' @keywords internal
#' @noRd
as_host_class <- function(x) {
  if (inherits(x, "r8_host_class")) {
    return(x)
  }
  if (methods::is(x, "classRepresentation")) {
    if (methods::extends(x, "oldClass")) {
      r8_fail(
        "host_class_s4_old_class",
        fact = x@className
      )
    }
    return(host_class(x@className, package = x@package, system = "s4"))
  }
  if (inherits(x, S7_KINDS)) {
    return(s7_host_class(x))
  }
  if (is.character(x) && length(x) == 1L && !is.na(x)) {
    return(host_class(x))
  }
  NULL
} # /R8::as_host_class


# %% is_position ----
#' Whether an object names one dispatched position
#'
#' @param x An object.
#'
#' @return Logical: `TRUE` for an R8 type object, a field type, a string,
#'   an `r8_host_class`, an S4 class object, and an object of S7's classes of
#'   types (`S7_KINDS`), which `position_of()` reads or refuses.
#'   spec: R8/class-system#host-classes
#'
#' @keywords internal
#' @noRd
is_position <- function(x) {
  inherits(x, c("r8_type", "r8_field_type", "r8_host_class", S7_KINDS)) ||
    (is.character(x) && length(x) == 1L) ||
    methods::is(x, "classRepresentation")
} # /R8::is_position


# %% position_of ----
#' The dispatched position that an R8 type object, a field type, or a host
#' class names
#'
#' A field type names an object without a class of one base kind
#' (`type_vec(type_double())`, `type_matrix()`), or a class of R that a field
#' type states (`type_vec(type_factor_open())`, `type_vec(type_date())`); the
#' core decides which (`r8_position_of_field_type()`, `base_position()`). A
#' kind of a vector is written as `type_vec()` of its element: a scalar type
#' at a dispatched position, `type_double()` or `type_date()`, is refused as
#' `dispatched_position_scalar`, with its `type_vec()` form as the suggestion,
#' since R holds one value as a vector of one and dispatch reads the kind, not
#' the length. A class whose objects a field type states is refused as a
#' string or a `host_class()`.
#' spec: R8/class-system#host-classes
#'
#' @param type An R8 type object, a field type, a string naming a class, an
#'   `r8_host_class`, or an S4 class object.
#'
#' @return List: `key`, the position as R8's tables key it (a qualified type
#'   name, a host class's name in double quotes, or a base kind as
#'   `vector of double`), and `ir`, the position in the IR.
#'
#' @keywords internal
#' @noRd
position_of <- function(type) {
  if (inherits(type, "r8_type")) {
    ensure_registered(type)
    name <- attr(type, "r8_name")
    return(list(key = name, ir = list(kind = "named", name = name)))
  }
  if (is.null(type)) {
    r8_fail(
      "dispatched_position_null"
    )
  }
  # A host class is a field type too, and names its class.
  if (inherits(type, "r8_field_type") && !inherits(type, "r8_host_class")) {
    p <- unwrap(r8_position_of_field_type(type))
    if (is.null(p)) {
      r8_fail("dispatched_position_constrained", received = type)
    }
    if (!is.null(p[["scalar"]])) {
      r8_fail(
        "dispatched_position_scalar",
        received = type,
        write = p[["scalar"]]
      )
    }
    return(p)
  }
  h <- as_host_class(type)
  if (is.null(h)) {
    r8_fail(
      "dispatched_position_invalid"
    )
  }
  h <- unclass(h)
  # The classes whose objects a field type states are the core's table
  # (`rtemis_r8::ir::dispatch::FIELD_TYPE_CLASSES`).
  if (!nzchar(h[["package"]]) && h[["class"]] %in% r8_field_type_classes()) {
    r8_fail("dispatched_position_field_type", class = h[["class"]])
  }
  ir <- list(kind = "host_class", host = "r", class = h[["class"]])
  if (nzchar(h[["package"]])) {
    ir[["package"]] <- h[["package"]]
  }
  ir[["system"]] <- h[["system"]]
  list(key = paste0("\"", h[["class"]], "\""), ir = ir)
} # /R8::position_of


# %% is_host_key ----
#' Whether a position key names a host class
#'
#' @param key Character: Position keys.
#'
#' @return Logical.
#'
#' @keywords internal
#' @noRd
is_host_key <- function(key) {
  startsWith(key, "\"")
} # /R8::is_host_key


# %% host_key_class ----
#' The class name of a host class's position key
#'
#' @param key Character: A position key, `"\"data.frame\""`.
#'
#' @return Character: The class name.
#'
#' @keywords internal
#' @noRd
host_key_class <- function(key) {
  substr(key, 2L, nchar(key) - 1L)
} # /R8::host_key_class


# %% tuple_ir ----
#' The `target` and `type_args` of an impl's IR from its positions
#'
#' @param positions Character: Position keys, from `impl_tuple()`, which
#'   carries each position's IR as the attribute `ir`.
#'
#' @return List: `target` and `type_args`.
#'
#' @keywords internal
#' @noRd
tuple_ir <- function(positions) {
  pos <- attr(positions, "ir")
  list(target = pos[[1L]], type_args = pos[-1L])
} # /R8::tuple_ir


# %% dispatch_key ----
#' The key of a value in a dispatch index
#'
#' The keys the C routines `find`, `find2`, and `find3` read, each of which
#' determines the value's chain in a position: the value's `r8_type`; for an
#' object with a class attribute, `class:` and the whole class vector joined
#' by the byte 0x1F, followed for an S4 object by 0x1F, `@`, and the class's
#' package; for an object without one, `type:`, `matrix:`, or `array:` by
#' its `dim` attribute, and its `typeof()`.
#'
#' @param x The value.
#'
#' @return Character, or `NULL` for a language object, whose class depends
#'   on its head, and for a key longer than 255 bytes: such values are not
#'   cached.
#'
#' @keywords internal
#' @noRd
dispatch_key <- function(x) {
  type <- value_type(x)
  if (!is.null(type)) {
    return(type)
  }
  cls <- attr(x, "class", exact = TRUE)
  key <- if (!is.null(cls)) {
    k <- paste0("class:", paste(cls, collapse = "\x1f"))
    if (isS4(x)) {
      k <- paste0(k, "\x1f@", attr(cls, "package", exact = TRUE) %||% "")
    }
    k
  } else if (identical(typeof(x), "language")) {
    return(NULL)
  } else {
    d <- attr(x, "dim", exact = TRUE)
    prefix <- if (is.null(d)) {
      "type:"
    } else if (length(d) == 2L) {
      "matrix:"
    } else {
      "array:"
    }
    paste0(prefix, typeof(x))
  }
  if (nchar(key, type = "bytes") < 256L) key
} # /R8::dispatch_key


# %% resolve_method ----
#' What a call of a trait's method runs
#'
#' Resolves through the core's rule of dispatch over the registered impls
#' (`r8_resolve()`): the most specific applicable impl provides the method, or
#' the trait's default implementation when that impl omits it. A call that no
#' impl applies to has no method, as a provided method of a Rust trait serves
#' the types that implement the trait alone.
#'
#' @param trait_name Character: The trait's qualified name.
#' @param method Character: The method name.
#' @param args List: The values of the dispatched arguments.
#'
#' @return List: `provider` and `from`, as `r8_resolve()` gives them, or `NULL`
#'   when no impl applies. An ambiguous call, a stale argument, or an object
#'   with the class of an R8 value that is none raises `r8_dispatch_error`.
#'
#' @keywords internal
#' @noRd
resolve_method <- function(trait_name, method, args) {
  for (x in args) {
    if (is_value(x)) {
      other_abort(x, trait_name = trait_name, method = method)
    }
  }
  a <- dispatch_args(args)
  unwrap(r8_resolve(trait_name, method, a[["types"]], a[["chains"]]))
} # /R8::resolve_method


# %% provider_fn ----
#' The function of a provider of a method
#'
#' @param trait_name,method Character: The trait's qualified name and the
#'   method.
#' @param provider Optional Character: The provider, as `r8_resolve()` gives
#'   it.
#'
#' @return The function, or `NULL` where nothing provides the method.
#'
#' @keywords internal
#' @noRd
provider_fn <- function(trait_name, method, provider) {
  if (is.null(provider) || is.na(provider)) {
    NULL
  } else if (nzchar(provider)) {
    .r8_impls[[provider]][[method]]
  } else {
    default_impl(trait_name, method)
  }
} # /R8::provider_fn


# %% select_tuple ----
#' The impl that follows a running one for the values of its arguments
#'
#' @param trait_name Character: The trait's qualified name.
#' @param method Character: The method name.
#' @param args List: The values of the dispatched arguments.
#' @param above Character: The key of the running impl.
#'
#' @return The impl function, or `NULL` when nothing follows. An ambiguous
#'   call or a stale argument raises `r8_dispatch_error`.
#'
#' @keywords internal
#' @noRd
select_tuple <- function(trait_name, method, args, above) {
  for (x in args) {
    if (is_value(x)) {
      other_abort(x, trait_name = trait_name, method = method)
    } else if (inherits(x, "r8_value")) {
      r8_fail(
        "object_altered_dispatch",
        trait_name = trait_name,
        method = method
      )
    }
  }
  a <- dispatch_args(args)
  r <- r8_dispatch_select(trait_name, a[["types"]], a[["chains"]], above)
  if (!is.list(r)) {
    return(
      (if (!is.null(r)) .r8_impls[[r]][[method]]) %||%
        default_impl(trait_name, method)
    )
  }
  switch(
    r[["kind"]],
    ambiguous = r8_fail(
      "dispatch_ambiguous",
      trait_name = trait_name,
      method = method,
      types = a[["types"]],
      above = TRUE,
      tuple = r[["tuple"]],
      other = r[["other"]],
      meet = r[["meet"]]
    ),
    stale = stale_abort(
      r[["stale"]],
      ancestry(r[["stale"]])[["parent"]],
      "type_stale_dispatch"
    )
  )
} # /R8::select_tuple


# %% r8ambiguities ----
#' The ambiguous pairs of impls of a generic or trait
#'
#' Lists the pairs of registered impls of a generic or trait that are each
#' more specific in one dispatched position, with no impl at their meet, the
#' tuple whose impl disambiguates them, and the pairs on S3 classes of one name
#' in two packages, which no call can tell apart. A package's tests call it to check that
#' its impls, with those of the packages it uses, leave no call ambiguous.
#'
#' @param x A generic of class `r8_generic`, or a trait object.
#'
#' @return A data frame with one row per pair: `first` and `second`, the two
#'   impls' tuples, `meet`, the tuple to implement, each written as
#'   `"(ns::A, ns::B)"`, `NA` for two classes of one name, and `namespaces`, the
#'   namespaces that declare them.
#'   Zero rows when no call is ambiguous.
#'
#' @examples
#' op <- options(r8.namespace = "demo")
#' A <- new_struct("A", fields = list(a = type_double()))
#' A1 <- new_struct("A1", fields = list(a1 = type_double()), extends = A)
#' combine <- generic("combine", params(x, y), dispatch = c("x", "y"))
#' implement(combine, A1, A) <- function(x, y) "A1, A"
#' implement(combine, A, A1) <- function(x, y) "A, A1"
#' r8ambiguities(combine)
#' options(op)
#'
#' @export
r8ambiguities <- function(x) {
  trait_name <- if (inherits(x, "r8_generic")) {
    attr(x, "r8_trait")
  } else if (inherits(x, "r8_trait")) {
    unclass(x)[["name"]]
  } else {
    refuse_argument("x", x, "generic_or_trait")
  }
  r8_dispatch_ambiguities(trait_name)
} # /R8::r8ambiguities
