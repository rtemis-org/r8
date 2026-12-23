# roclet.R
# ::R8::
# 2026- EDG rtemis.org

# The roxygen2 roclet `r8rd()`, which a package lists in place of `rd`. It adds
# to each `implement()` block the tags that place the method in an Rd file,
# and to each enum block a usage of its variants, then runs the `rd` roclet.
# spec: R8/class-system#generics-and-methods-in-r

# %% r8rd ----
#' Rd files for R8 declarations
#'
#' A roxygen2 roclet that writes the Rd files of the `rd` roclet and adds R8
#' methods and enum variants to them. A package lists it in place of `rd`:
#' `Roxygen: list(roclets = c("collate", "namespace", "R8::r8rd"))` in its
#' `DESCRIPTION`.
#'
#' Each `implement(generic, Type) <- function(...)` call adds an entry to the
#' usage section of an Rd file, `## R8 method for struct 'Type'` (or `enum`)
#' followed by the call with the method's arguments. The entry goes to the Rd
#' file of the generic when the package declares and documents the generic,
#' an R8 generic or an S3 generic, and otherwise to the Rd file of the type. A roxygen block above the call
#' adds its `@param` entries to that file; a call without a block is found by
#' scanning `R/`, and is left out when neither the generic nor the type has an
#' Rd file in the package. A method the package implements in Rust, registered when roxygen2 loads the package, takes an entry by the
#' same rules, with the formals of the trait's method. A replacement method
#' is written as its call, `labels(x) <- value`. A method of a converter
#' from `r8converter()`, `implement(as_target, type_vec(type_character()))
#' <- function(x) ...`, takes the entry `## R8 method for kind 'vector of
#' character'` in the Rd
#' file of the converter, or else of its target type. The usage of an enum
#' lists its variants, such as `Method@KFold(k)` and `Method@Bootstrap`.
#'
#' In the block of a typed generic, each `@param` of a typed parameter begins
#' with the parameter's type, such as `Integer [0, Inf):`, which a package
#' leaves out of the tag, and a block without `@return` takes the return type
#' as its value. The block of a method with a return type of its own adds it
#' to the value of the generic's Rd file. A type that the package documents is
#' a link.
#'
#' @return A roxygen2 roclet, of class `roclet_r8_rd`.
#'
#' @examples
#' # The help of an enum, whose usage lists its variants
#' if (requireNamespace("roxygen2", quietly = TRUE)) {
#'   roxygen2::roc_proc_text(r8rd(), "
#'     #' Severity of an event
#'     Severity <- R8::new_enum('Severity', variants = list(
#'       Mild = R8::variant(),
#'       Severe = R8::variant(fields = list(score = R8::type_integer()))
#'     ))
#'   ")
#' }
#'
#' @export
r8rd <- function() {
  if (!requireNamespace("roxygen2", quietly = TRUE)) {
    r8_fail(
      "package_not_installed",
      package = "roxygen2",
      received = "roxygen2"
    )
  }
  roxygen2::roclet(c("r8_rd", "rd"))
} # /R8::r8rd


# %% is_implement_call ----
#' A call `implement(generic, Type) <- fn`
#'
#' @param call A call.
#'
#' @return Logical.
#'
#' @keywords internal
#' @noRd
is_implement_call <- function(call) {
  is.call(call) &&
    (identical(call[[1L]], quote(`<-`)) || identical(call[[1L]], quote(`=`))) &&
    is.call(call[[2L]]) &&
    paste(deparse(call[[2L]][[1L]]), collapse = "") %in%
      c("implement", "R8::implement")
} # /R8::is_implement_call


# %% type_kind ----
#' The kind of an R8 type, as its usage entry names it
#'
#' @param type An R8 type object.
#'
#' @return Character: `"struct"` or `"enum"`.
#'
#' @keywords internal
#' @noRd
type_kind <- function(type) {
  if (inherits(type, "r8_enum_type")) {
    "enum"
  } else if (inherits(type, "r8_table_type")) {
    "table"
  } else {
    "struct"
  }
} # /R8::type_kind


# %% roxy_tag_of ----
#' A roxygen2 tag at a block's location
#'
#' @param block A roxygen2 block.
#' @param tag Character: The tag name.
#' @param val The tag's value.
#'
#' @return A roxygen2 tag.
#'
#' @keywords internal
#' @noRd
roxy_tag_of <- function(block, tag, val) {
  roxygen2::roxy_tag(
    tag,
    raw = paste(as.character(val), collapse = " "),
    val = val,
    file = block$file,
    line = block$line
  )
} # /R8::roxy_tag_of


# %% call_text ----
#' The usage text of a call with a function's formals
#'
#' @param name Character: The function name.
#' @param formals List: The formals.
#'
#' @return Character.
#'
#' @keywords internal
#' @noRd
call_text <- function(name, formals) {
  replacement <- endsWith(name, "<-") && length(formals) >= 2L
  args <- vapply(
    names(formals),
    function(n) {
      if (identical(formals[[n]], quote(expr = ))) {
        n
      } else {
        paste0(n, " = ", paste(deparse(formals[[n]]), collapse = ""))
      }
    },
    character(1)
  )
  if (replacement) {
    # A replacement function is called as f(x) <- value.
    n <- length(args)
    return(paste0(
      substr(name, 1L, nchar(name) - 2L),
      "(",
      paste(args[-n], collapse = ", "),
      ") <- ",
      args[[n]]
    ))
  }
  paste0(name, "(", paste(args, collapse = ", "), ")")
} # /R8::call_text


# %% rd_stem ----
#' The Rd file name, without `.Rd`, that roxygen2 writes for a topic
#'
#' roxygen2 names the file of a replacement function `f<-` `f-set`.
#'
#' @param topic Character: The topic.
#'
#' @return Character.
#'
#' @keywords internal
#' @noRd
rd_stem <- function(topic) {
  sub("<-$", "-set", topic)
} # /R8::rd_stem


# %% topic_of ----
#' The Rd file name of the block that documents an object
#'
#' @param blocks List: roxygen2 blocks.
#' @param value The object.
#'
#' @return Character, or `NULL` when no block documents `value`.
#'
#' @keywords internal
#' @noRd
topic_of <- function(blocks, value) {
  for (b in blocks) {
    if (
      !is.null(b$object) &&
        identical(roxygen_value(b$object$value), value) &&
        !roxygen2::block_has_tags(b, "noRd")
    ) {
      rdname <- roxygen2::block_get_tag_value(b, "rdname")
      if (!is.null(rdname)) {
        return(rdname)
      }
      name <- roxygen2::block_get_tag_value(b, "name")
      return(if (is.null(name)) b$object$alias else name)
    }
  }
  NULL
} # /R8::topic_of


# %% roxygen_value ----
#' A block's object value without the class roxygen2 adds
#'
#' roxygen2 8.1.1 adds the class `s3generic` to the value of an S3 generic's
#' block.
#'
#' @param x The value.
#'
#' @return `x` without that class.
#'
#' @keywords internal
#' @noRd
roxygen_value <- function(x) {
  if (inherits(x, "s3generic")) {
    cls <- setdiff(class(x), c("s3generic", "function"))
    class(x) <- if (length(cls) > 0L) c(cls, "function") else NULL
  }
  x
} # /R8::roxygen_value


# %% scan_calls_without_block ----
#' The `implement()` calls of a package without a roxygen block
#'
#' @param blocks List: roxygen2 blocks.
#' @param base_path Character: The package directory.
#'
#' @return List: An empty block per call.
#'
#' @keywords internal
#' @noRd
scan_calls_without_block <- function(blocks, base_path) {
  key <- function(file, call) {
    paste(basename(file), paste(deparse(call), collapse = ""))
  }
  seen <- vapply(blocks, function(b) key(b$file, b$call), character(1))
  out <- list()
  files <- list.files(
    file.path(base_path, "R"),
    pattern = "[.][Rr]$",
    full.names = TRUE
  )
  for (f in files) {
    exprs <- parse(f, keep.source = TRUE)
    lines <- utils::getSrcLocation(exprs, "line")
    for (i in seq_along(exprs)) {
      if (is_implement_call(exprs[[i]]) && !key(f, exprs[[i]]) %in% seen) {
        out <- c(
          out,
          list(roxygen2::roxy_block(
            list(),
            file = f,
            line = lines[[i]],
            call = exprs[[i]]
          ))
        )
      }
    }
  }
  out
} # /R8::scan_calls_without_block


# %% method_block ----
#' Add the tags of an R8 method to an `implement()` block
#'
#' @param block A roxygen2 block of an `implement()` call.
#' @param blocks List: Every block of the package.
#' @param env Environment: The package environment.
#'
#' @return The block with its tags, or `NULL` when it documents nothing.
#'
#' @keywords internal
#' @noRd
method_block <- function(block, blocks, env) {
  call <- block$call
  generic <- eval(call[[2L]][[2L]], env)
  # The types after the generic, by position or by name.
  type_calls <- as.list(call[[2L]])[-(1:2)]
  type_calls <- type_calls[names(type_calls) %||% "" != "return_type"]
  if (!any(nzchar(names(type_calls)))) {
    names(type_calls) <- NULL
  }
  types <- lapply(type_calls, eval, env)
  type <- types[[1L]]
  fn <- eval(call[[3L]], env)
  gcall <- call[[2L]][[2L]]
  # A symbol such as `tag<-` names the generic without its backticks.
  gname <- if (is.symbol(gcall)) {
    as.character(gcall)
  } else {
    paste(deparse(gcall), collapse = "")
  }
  converter <- inherits(generic, "r8_converter")
  host <- !inherits(type, "r8_type")
  # A field type names a base kind, `vector of character`.
  base <- inherits(type, "r8_field_type") && !inherits(type, "r8_host_class")
  label <- if (base) {
    "kind"
  } else if (host) {
    "class"
  } else {
    type_kind(type)
  }
  tname <- if (is.character(type)) {
    type
  } else if (host) {
    key <- as.vector(impl_tuple(list(type), "x", gname))
    if (base) key else host_key_class(key)
  } else {
    sub("^.*::", "", attr(type, "r8_name"))
  }
  target <- if (converter) {
    list(kind = "converter")
  } else {
    unwrap(r8_generic_target(observed_generic(generic), tname))
  }
  topic <- NULL
  if (converter) {
    topic <- topic_of(blocks, generic) %||%
      topic_of(blocks, converter_target(generic))
  } else if (identical(target[["kind"]], "trait")) {
    trait_ns <- sub("::.*", "", target[["trait_name"]])
    if (identical(trait_ns, declaring_namespace(env))) {
      topic <- topic_of(blocks, generic)
    }
  } else if (identical(target[["package"]], declaring_package(env))) {
    topic <- topic_of(blocks, generic)
  }
  # A method in its type's Rd file leaves that file's value as it is.
  in_type_file <- is.null(topic)
  if (in_type_file) {
    for (t in Filter(function(x) inherits(x, "r8_type"), types)) {
      topic <- topic %||% topic_of(blocks, t)
    }
    in_type_file <- !is.null(topic)
  }
  documented <- length(block$tags) > 0L
  # A block whose @param entries join the generic's Rd file.
  if (!in_type_file && !is.null(topic)) {
    refuse_described_param(block, generic_descriptions(generic))
  }
  if (is.null(topic)) {
    if (!documented) {
      return(NULL)
    }
    topic <- paste0(rd_stem(gname), "-", tname)
  }
  # A method of several types names each position: its kind and type, or
  # any.
  tuple <- if (length(types) > 1L || !is.null(names(types))) {
    positions <- impl_tuple(types, attr(generic, "r8_dispatch"), gname)
    positions_text(positions, function(p) {
      Filter(function(x) identical(attr(x, "r8_name"), p), types)[[1L]]
    })
  }
  usage <- paste0(
    "## R8 method for ",
    if (!is.null(tuple)) {
      tuple
    } else {
      paste0(label, " '", tname, "'")
    },
    "\n\\special{",
    call_text(gname, formals(fn)),
    "}"
  )
  new <- list(
    roxy_tag_of(block, "usage", structure(usage, class = "rd")),
    roxy_tag_of(block, ".formals", names(formals(fn)))
  )
  returned <- as.list(call[[2L]])[["return_type"]]
  if (
    !is.null(returned) &&
      !in_type_file &&
      !roxygen2::block_has_tags(block, c("return", "returns"))
  ) {
    notation <- r8_type_notation(return_type_ir(eval(returned, env), FALSE))
    new <- c(
      new,
      list(roxy_tag_of(
        block,
        "return",
        paste0(
          "The method for ",
          if (is.null(tuple)) {
            paste0(label, " '", tname, "'")
          } else {
            tuple
          },
          ": ",
          rd_notation(notation, blocks, env),
          "."
        )
      ))
    )
  }
  if (!roxygen2::block_has_tags(block, c("name", "rdname", "describeIn"))) {
    new <- c(
      new,
      list(
        roxy_tag_of(block, "name", topic),
        roxy_tag_of(block, "rdname", rd_stem(topic))
      )
    )
  } else if (!roxygen2::block_has_tags(block, "name")) {
    new <- c(
      new,
      list(roxy_tag_of(
        block,
        "name",
        roxygen2::block_get_tag_value(block, "rdname")
      ))
    )
  }
  block$tags <- c(block$tags, new)
  block
} # /R8::method_block


# %% positions_text ----
#' The positions of a method as its entry in a help page names them
#'
#' @param positions Character: The key of each position.
#' @param type_of Function: The type object of a qualified name, or `NULL`.
#'
#' @return Character: Each position's kind and name, or `any`, joined by
#'   commas.
#'
#' @keywords internal
#' @noRd
positions_text <- function(positions, type_of) {
  paste(
    vapply(
      positions,
      function(p) {
        if (identical(p, "any")) {
          return("any")
        }
        if (is_host_key(p)) {
          return(paste0("class '", host_key_class(p), "'"))
        }
        # The key of a base kind, `vector of double`, names no namespace.
        if (!grepl("::", p, fixed = TRUE)) {
          return(paste0("kind '", p, "'"))
        }
        type <- type_of(p)
        kind <- if (is.null(type)) "type" else type_kind(type)
        paste0(kind, " '", sub("^.*::", "", p), "'")
      },
      character(1)
    ),
    collapse = ", "
  )
} # /R8::positions_text


# %% compiled_blocks ----
#' Blocks of the methods a package implements in compiled code
#'
#' One block per compiled method that the package registered: its usage
#' entry goes to the Rd file of the generic when the trait belongs to the
#' package's namespace and the package documents the generic, and otherwise
#' to the Rd file of the type; a method neither has a file for is left out.
#'
#' @param blocks List: The package's roxygen2 blocks.
#' @param env Environment: The package's namespace.
#' @param base_path Character: The package's root directory.
#'
#' @return List: The blocks.
#'
#' @keywords internal
#' @noRd
compiled_blocks <- function(blocks, env, base_path) {
  package <- declaring_package(env)
  # A text given to `roxygen2::roc_proc_text()` belongs to no package.
  if (!nzchar(package)) {
    return(list())
  }
  methods <- .r8_compiled_methods[[package]]
  if (is.null(methods)) {
    return(list())
  }
  ns <- declaring_namespace(env)
  out <- list()
  for (i in seq_len(nrow(methods))) {
    trait <- .r8_traits[[methods[["trait_name"]][[i]]]]
    positions <- r8_key_positions(methods[["key"]][[i]])
    type <- .r8_types[[positions[[1L]]]]
    # A conversion is documented by its converter.
    if (
      is.null(trait) ||
        is.null(type) ||
        identical(methods[["trait_name"]][[i]], "R8::From")
    ) {
      next
    }
    t <- unclass(trait)
    method <- methods[["method"]][[i]]
    decl <- Filter(
      function(m) identical(m[["name"]], method),
      trait_ir(t)[["methods"]]
    )
    params <- method_formal_names(decl[[1L]])
    formals <- stats::setNames(
      rep(list(quote(expr = )), length(params)),
      params
    )
    topic <- NULL
    if (identical(sub("::.*", "", methods[["trait_name"]][[i]]), ns)) {
      topic <- topic_of(blocks, t[["generics"]][[method]])
    }
    if (is.null(topic)) {
      topic <- topic_of(blocks, type)
    }
    if (is.null(topic)) {
      next
    }
    block <- roxygen2::roxy_block(
      list(),
      file = file.path(base_path, "src"),
      line = 1L,
      call = NULL
    )
    usage <- paste0(
      "## R8 method for ",
      positions_text(positions, function(p) .r8_types[[p]]),
      "\n\\special{",
      call_text(method, formals),
      "}"
    )
    block$tags <- list(
      roxy_tag_of(block, "usage", structure(usage, class = "rd")),
      roxy_tag_of(block, ".formals", params),
      roxy_tag_of(block, "name", topic),
      roxy_tag_of(block, "rdname", rd_stem(topic))
    )
    out <- c(out, list(block))
  }
  out
} # /R8::compiled_blocks


# %% enum_block ----
#' Add the usage of an enum's variants to its block
#'
#' Replaces the usage that roxygen2 generates for a function object, a tag
#' without raw text; a usage written in the block is kept.
#'
#' @param block A roxygen2 block of an enum.
#'
#' @return The block.
#'
#' @keywords internal
#' @noRd
enum_block <- function(block) {
  type <- block$object$value
  name <- block$object$alias
  qname <- attr(type, "r8_name")
  variants <- type_ir(type)[["variants"]]
  lines <- vapply(
    variants,
    function(v) {
      item <- paste0(name, "@", v[["name"]])
      text <- switch(
        v[["kind"]],
        unit = item,
        struct = call_text(item, r8_variant_formals(qname, v[["name"]])),
        newtype = call_text(item, formals(.r8_types[[v[["of"]]]]))
      )
      paste0("\\special{", text, "}")
    },
    character(1)
  )
  block$tags <- c(
    Filter(function(t) !(t$tag == "usage" && is.null(t$raw)), block$tags),
    list(roxy_tag_of(
      block,
      "usage",
      structure(paste(lines, collapse = "\n"), class = "rd")
    ))
  )
  block
} # /R8::enum_block


# %% rd_escape ----
#' Text as Rd text
#'
#' @param x Character: Plain text.
#'
#' @return Character: `x` with `\\`, `%`, and braces escaped.
#'
#' @keywords internal
#' @noRd
rd_escape <- function(x) {
  gsub("([\\\\%{}])", "\\\\\\1", x)
} # /R8::rd_escape


# %% rd_notation ----
#' The notation of a type as Rd text
#'
#' Its names are code, a type or trait that the package documents a link, and
#' its first letter a capital.
#'
#' @param notation Character: A notation.
#' @param blocks List: Every block of the package.
#' @param env Environment: The package environment.
#'
#' @return Character.
#'
#' @keywords internal
#' @noRd
rd_notation <- function(notation, blocks, env) {
  escape <- rd_escape
  ns <- paste0(declaring_namespace(env), "::")
  code <- function(name) {
    bare <- sub("^.*::", "", name)
    own <- startsWith(name, ns)
    object <- .r8_types[[name]] %||% .r8_traits[[name]]
    if (own && !is.null(object) && !is.null(topic_of(blocks, object))) {
      return(paste0("\\code{\\link{", bare, "}}"))
    }
    paste0("\\code{", escape(if (own) bare else name), "}")
  }
  # The text between backticks is at the even positions.
  parts <- strsplit(notation, "`", fixed = TRUE)[[1L]]
  even <- seq_along(parts) %% 2L == 0L
  parts[!even] <- escape(parts[!even])
  parts[even] <- vapply(parts[even], code, character(1))
  first <- parts[[1L]]
  if (nzchar(first)) {
    parts[[1L]] <- paste0(toupper(substr(first, 1L, 1L)), substring(first, 2L))
  }
  paste(parts, collapse = "")
} # /R8::rd_notation


# %% return_notation ----
#' The notation of a return type
#'
#' @param return_type The return type's IR: a field type, or `"Self"`.
#' @param dispatch Character: The dispatched parameters.
#'
#' @return Character.
#'
#' @keywords internal
#' @noRd
return_notation <- function(return_type, dispatch) {
  if (identical(return_type, "Self")) {
    return(paste0("the type of `", dispatch[[1L]], "`"))
  }
  r8_type_notation(return_type)
} # /R8::return_notation


# %% generic_block ----
#' Add the types of a typed generic or function to its block
#'
#' @param block A roxygen2 block of a generic or a function.
#' @param blocks List: Every block of the package.
#' @param env Environment: The package environment.
#'
#' @return The block.
#'
#' @keywords internal
#' @noRd
generic_block <- function(block, blocks, env) {
  g <- roxygen_value(block$object$value)
  m <- if (inherits(g, "r8_function")) {
    r8_function_ir(attr(g, "r8_function"))
  } else {
    trait <- .r8_traits[[attr(g, "r8_trait")]]
    if (!is.null(trait)) {
      Filter(
        function(m) identical(m[["name"]], attr(g, "r8_method")),
        trait_ir(trait)[["methods"]]
      )[[1L]]
    }
  }
  if (is.null(m)) {
    return(block)
  }
  types <- list()
  descriptions <- character()
  for (p in m[["params"]]) {
    if (is.list(p) && !is.null(p[["type"]])) {
      types[[p[["name"]]]] <- rd_notation(
        r8_type_notation(p[["type"]]),
        blocks,
        env
      )
    }
    if (is.list(p) && nzchar(p[["description"]] %||% "")) {
      descriptions[[p[["name"]]]] <- p[["description"]]
    }
  }
  refuse_described_param(block, descriptions)
  block$tags <- lapply(block$tags, function(tag) {
    if (!identical(tag$tag, "param")) {
      return(tag)
    }
    # A tag of several parameters takes their type when they share one.
    names <- trimws(strsplit(tag$val$name, ",", fixed = TRUE)[[1L]])
    text <- unique(types[names])
    if (
      length(text) == 1L &&
        !is.null(text[[1L]]) &&
        !startsWith(tag$val$description, text[[1L]])
    ) {
      tag$val$description <- paste0(text[[1L]], ": ", tag$val$description)
    }
    tag
  })
  # A described parameter's @param, from its declaration.
  for (n in names(descriptions)) {
    text <- rd_escape(descriptions[[n]])
    if (!is.null(types[[n]])) {
      text <- paste0(types[[n]], ": ", text)
    }
    block$tags <- c(
      block$tags,
      list(roxy_tag_of(block, "param", list(name = n, description = text)))
    )
  }
  if (
    !is.null(m[["return_type"]]) &&
      !roxygen2::block_has_tags(block, c("return", "returns"))
  ) {
    notation <- return_notation(
      m[["return_type"]],
      dispatch_names(m[["params"]])
    )
    block$tags <- c(
      block$tags,
      list(roxy_tag_of(
        block,
        "return",
        paste0(rd_notation(notation, blocks, env), ".")
      ))
    )
  }
  block
} # /R8::generic_block


# %% refuse_described_param ----
#' Refuse an `@param` of a parameter that its declaration describes
#'
#' @param block A roxygen2 block of a generic, a function, or a method, whose
#'   `@param` entries join the generic's Rd file.
#' @param descriptions Named character: The declared descriptions, by
#'   parameter.
#'
#' @return `NULL`, invisibly; raises `r8_declaration_error`.
#'
#' @keywords internal
#' @noRd
refuse_described_param <- function(block, descriptions) {
  for (tag in block$tags) {
    if (!identical(tag$tag, "param")) {
      next
    }
    names <- trimws(strsplit(tag$val$name, ",", fixed = TRUE)[[1L]])
    described <- intersect(names, names(descriptions))
    if (length(described) > 0L) {
      n <- described[[1L]]
      r8_fail(
        "param_described_twice",
        fact = block$file,
        fact_2 = block$line,
        n = n,
        descriptions = descriptions[[n]],
        fact_3 = tag$val$description
      )
    }
  }
  invisible(NULL)
} # /R8::refuse_described_param


# %% generic_descriptions ----
#' The declared descriptions of the parameters of an R8 generic
#'
#' @param g A generic.
#'
#' @return Named character: The descriptions, by parameter.
#'
#' @keywords internal
#' @noRd
generic_descriptions <- function(g) {
  trait <- if (inherits(g, "r8_generic")) .r8_traits[[attr(g, "r8_trait")]]
  if (is.null(trait)) {
    return(character())
  }
  m <- Filter(
    function(m) identical(m[["name"]], attr(g, "r8_method")),
    trait_ir(trait)[["methods"]]
  )
  out <- character()
  for (p in if (length(m) > 0L) m[[1L]][["params"]]) {
    if (is.list(p) && nzchar(p[["description"]] %||% "")) {
      out[[p[["name"]]]] <- p[["description"]]
    }
  }
  out
} # /R8::generic_descriptions


# %% roclet_process.roclet_r8_rd ----
#' @exportS3Method roxygen2::roclet_process
roclet_process.roclet_r8_rd <- function(x, blocks, env, base_path) {
  blocks <- c(blocks, scan_calls_without_block(blocks, base_path))
  compiled <- compiled_blocks(blocks, env, base_path)
  out <- list()
  for (block in blocks) {
    if (is_implement_call(block$call)) {
      if (roxygen2::block_has_tags(block, "noRd")) {
        next
      }
      block <- method_block(block, blocks, env)
    } else if (
      inherits(
        roxygen_value(block$object$value),
        c("r8_generic", "r8_function")
      ) &&
        !roxygen2::block_has_tags(block, "noRd")
    ) {
      block <- generic_block(block, blocks, env)
    } else if (
      inherits(block$object$value, "r8_enum_type") &&
        !roxygen2::block_has_tags(block, "noRd") &&
        !any(vapply(
          block$tags,
          function(t) t$tag == "usage" && !is.null(t$raw),
          logical(1)
        ))
    ) {
      block <- enum_block(block)
    }
    if (!is.null(block)) {
      out <- c(out, list(block))
    }
  }
  out <- c(out, compiled)
  roxygen2::roclet_process(roxygen2::rd_roclet(), out, env, base_path)
} # /R8::roclet_process.roclet_r8_rd


# %% roclet_output.roclet_r8_rd ----
#' @exportS3Method roxygen2::roclet_output
roclet_output.roclet_r8_rd <- function(x, results, base_path, ...) {
  roxygen2::roclet_output(roxygen2::rd_roclet(), results, base_path, ...)
} # /R8::roclet_output.roclet_r8_rd


# %% roclet_clean.roclet_r8_rd ----
#' @exportS3Method roxygen2::roclet_clean
roclet_clean.roclet_r8_rd <- function(x, base_path) {
  roxygen2::roclet_clean(roxygen2::rd_roclet(), base_path)
} # /R8::roclet_clean.roclet_r8_rd
