# generate.R
# ::R8::
# 2026- EDG rtemis.org

# The generator of R/r8-types.R: the R declarations of the types and traits a
# package declares in Rust, read from the IR document of the package's compiled
# exports (R8.h). Each field type, rule, and default renders as the R
# declaration call that compiles to it; JSON without an R form renders as
# json_ir(). The generated file is checked by declaring it and comparing the
# declaration hash of every type with the exports' hash.
# spec: R8/class-system#types-declared-in-rust

# %% r8document_rust ----
#' Generate the R declarations of types declared in Rust
#'
#' Writes `R/r8-types.R`, the R declaration of each type and trait that a
#' package declares in Rust and lists in its compiled exports: one
#' `new_struct()` or `new_enum()` call per type, Rust-stored types with
#' `storage = "rust"`, and one `generic()` or `new_trait()` call per trait, with
#' a binding for each of a trait's generics, with roxygen comments from the
#' Rust doc comments. The R code of the package then has the type objects,
#' their constructors, the generics, and their declarations at install, before
#' the shared object loads, and `r8register()` checks at load that each R
#' declaration has the hash of its Rust declaration.
#'
#' A `type_dyn()` field names its trait's object. A trait that the package declares
#' in R is bound to its name there, in a file that precedes `R/r8-types.R` in
#' the `Collate` field of `DESCRIPTION`. A trait of another package is its
#' exported object.
#'
#' The generator reads the IR document from the compiled shared object,
#' `src/<package><dynlib.ext>`, which it loads with `dyn.load()` and unloads
#' when it finishes; the package itself is not loaded, so the generator runs
#' while its R declarations are absent or differ from the Rust ones. Before it
#' writes, it declares the rendered file in the session and compares the
#' declaration hash of every type with the exports' hash, so it runs in an R
#' session of its own, without the package loaded:
#' `Rscript -e "R8::r8document_rust()"`, after `pkgbuild::compile_dll()`
#' and before roxygen.
#'
#' A rule or a computed expression whose constant R's source cannot spell, an
#' array that holds an array or a missing value, or a string that holds U+0000, is
#' refused (`rule_constant_unspellable`); such a declaration reads in r8's rule
#' text and from its record.
#'
#' @param ... Must be empty. Marks the end of the positional parameters:
#'   every parameter after it is passed by its full name; an entry here is
#'   refused, naming the parameter to use.
#' @param path Character: The package's root directory.
#' @param check Logical: Compare the rendered file with `R/r8-types.R` and
#'   signal an error when they differ, without writing.
#'
#' The file is current when its code and comments, token by token, equal the
#' rendered file's; a formatter that changes only the layout, such as air,
#' leaves it current, and the generator does not rewrite it.
#'
#' @return The path of `R/r8-types.R`, invisibly.
#'
#' @examples
#' \dontrun{
#' pkgbuild::compile_dll()
#' system2("Rscript", c("-e", shQuote("R8::r8document_rust()")))
#' roxygen2::roxygenise()
#' }
#'
#' @export
r8document_rust <- function(..., path = ".", check = FALSE) {
  if (...length() > 0L) {
    .refuse_dots(...)
  }
  desc <- read.dcf(
    file.path(path, "DESCRIPTION"),
    fields = c("Package", "Config/R8/namespace")
  )
  pkg <- unname(desc[1L, "Package"])
  namespace <- unname(desc[1L, "Config/R8/namespace"])
  if (is.na(namespace)) {
    namespace <- pkg
  }
  if (isNamespaceLoaded(pkg)) {
    r8_fail(
      "package_loaded",
      pkg = pkg
    )
  }
  if (!pkg %in% names(getLoadedDLLs())) {
    so <- file.path(path, "src", paste0(pkg, .Platform[["dynlib.ext"]]))
    if (!file.exists(so)) {
      r8_fail(
        "shared_object_missing",
        so = so,
        pkg = pkg
      )
    }
    # The package's R_init_<pkg>() registers `r8_exports` with
    # R_RegisterCCallable().
    dyn.load(so)
    on.exit(dyn.unload(so), add = TRUE)
  }
  ptr <- tryCatch(
    .Call(.r8_native[["exports"]], pkg),
    error = function(e) NULL
  )
  if (is.null(ptr)) {
    r8_fail(
      "exports_unregistered",
      pkg = pkg
    )
  }
  unwrap(r8_exports_unspellable(ptr, namespace))
  doc <- r8_exports_document(ptr, namespace)
  .r8_render_refs[["map"]] <- c(
    foreign_refs(doc, path),
    replacement_refs(doc[["traits"]], namespace)
  )
  .r8_render_refs[["types"]] <- stats::setNames(
    doc[["types"]],
    vapply(
      doc[["types"]],
      function(t) paste0(namespace, "::", t[["name"]]),
      character(1)
    )
  )
  on.exit(
    {
      .r8_render_refs[["map"]] <- NULL
      .r8_render_refs[["types"]] <- NULL
    },
    add = TRUE
  )
  codecs <- r8_exports_compare(ptr, namespace)
  codecs <- codecs[["type_name"]][codecs[["codec"]]]
  lines <- render_document(doc, pkg, codecs)
  own_traits <- dyn_traits(c(doc[["types"]], doc[["traits"]]))
  own_traits <- own_traits[startsWith(own_traits, paste0(namespace, "::"))]
  declared_here <- vapply(
    doc[["traits"]],
    function(t) paste0(namespace, "::", t[["name"]]),
    character(1)
  )
  own_traits <- setdiff(own_traits, declared_here)
  verify_document(lines, doc[["namespace"]], ptr, own_traits)
  file <- file.path(path, "R", "r8-types.R")
  old <- if (file.exists(file)) readLines(file, warn = FALSE) else character()
  # A formatter such as air changes the file's layout and none of its tokens.
  current <- same_code(old, lines)
  if (check) {
    if (!current) {
      r8_fail(
        "generated_file_stale",
        file = file,
        pkg = pkg
      )
    }
  } else if (!current) {
    writeLines(lines, file)
  }
  invisible(file)
} # /R8::r8document_rust


# While r8document_rust() renders: `map`, the R objects of the types and
# traits of other namespaces that the rendered file names and those of its
# replacement generics, and `types`, the IR of the document's types, both by
# qualified name. `bare` is TRUE while a message renders a declaration, which
# names each type and trait without its namespace.
.r8_render_refs <- new.env(parent = emptyenv())


# %% foreign_refs ----
#' The R objects of the types and traits of other namespaces that a document
#' names
#'
#' For each type, and each trait of a `type_dyn()` field, of another namespace that
#' the document's types reach, the exported binding of the package that owns
#' the namespace, as R source: `"r8resample::Resampler"`. A trait's binding is
#' its trait object or its generic. The owner is found among the packages of the
#' `Imports` and `Depends` of the package's `DESCRIPTION`, each loaded, by
#' R8's registry of namespace claims.
#'
#' @param doc List: The IR document.
#' @param path Character: The package's root directory.
#'
#' @return Named character: R source by qualified name.
#'
#' @keywords internal
#' @noRd
foreign_refs <- function(doc, path) {
  prefix <- paste0(doc[["namespace"]], "::")
  refs <- unique(unlist(lapply(
    c(doc[["types"]], doc[["traits"]]),
    named_refs
  )))
  refs <- refs[!startsWith(refs, prefix)]
  if (length(refs) == 0L) {
    return(character())
  }
  fields <- read.dcf(
    file.path(path, "DESCRIPTION"),
    fields = c("Imports", "Depends")
  )
  deps <- unlist(strsplit(paste(fields[!is.na(fields)], collapse = ","), ","))
  deps <- trimws(sub("\\(.*", "", deps))
  deps <- setdiff(deps[nzchar(deps)], "R")
  for (d in deps) {
    loadNamespace(d)
  }
  out <- character()
  for (q in refs) {
    ns <- sub("::.*", "", q)
    owner <- r8_namespace_owner(ns)
    if (!nzchar(owner) || !owner %in% deps) {
      r8_fail("namespace_not_imported", q = q, ns = ns)
    }
    # A generic of one method is a trait without an object of its own.
    values <- lapply(
      stats::setNames(nm = sort(getNamespaceExports(owner))),
      function(e) getExportedValue(owner, e)
    )
    names_it <- function(v) {
      inherits(v, "r8_type") &&
        identical(attr(v, "r8_name"), q) ||
        inherits(v, "r8_trait") && identical(unclass(v)[["name"]], q)
    }
    binding <- names(Filter(names_it, values))
    if (length(binding) == 0L) {
      of_trait <- function(v) {
        inherits(v, "r8_generic") && identical(attr(v, "r8_trait"), q)
      }
      binding <- names(Filter(of_trait, values))
    }
    if (length(binding) == 0L) {
      r8_fail(
        "import_object_missing",
        owner = owner,
        ns = ns,
        q = q
      )
    }
    out[[q]] <- paste0(owner, "::", backtick(binding[[1L]]))
  }
  out
} # /R8::foreign_refs


# %% same_code ----
#' Whether two R sources hold the same tokens
#'
#' @param a,b Character: The lines of each source.
#'
#' @return Logical: `TRUE` when both parse and their terminal tokens,
#'   comments included, are the same in the same order.
#'
#' @keywords internal
#' @noRd
same_code <- function(a, b) {
  tokens <- function(lines) {
    exprs <- tryCatch(
      parse(text = lines, keep.source = TRUE),
      error = function(e) NULL
    )
    if (is.null(exprs)) {
      return(NULL)
    }
    pd <- utils::getParseData(exprs)
    if (is.null(pd)) {
      return(character())
    }
    pd <- pd[pd[["terminal"]], ]
    pd <- pd[order(pd[["line1"]], pd[["col1"]]), ]
    trimws(pd[["text"]], which = "right")
  }
  ta <- tokens(a)
  !is.null(ta) && identical(ta, tokens(b))
} # /R8::same_code


# %% verify_document ----
#' Check that a rendered file reproduces the exports
#'
#' Declares the rendered declarations in the session, in the exports'
#' namespace, and compares the declaration hash of every type of the exports
#' with the hash of its R declaration.
#'
#' @param lines Character: The rendered file.
#' @param namespace Character: The exports' namespace.
#' @param ptr The external pointer that `r8_exports` returned.
#' @param own_traits Character: The qualified names of the namespace's traits
#'   that `type_dyn()` fields name.
#'
#' @return `NULL`, invisibly; signals `r8_declaration_error` naming each type
#'   whose rendering differs.
#'
#' @keywords internal
#' @noRd
verify_document <- function(lines, namespace, ptr, own_traits) {
  env <- new.env(parent = globalenv())
  # A trait of the package, which its R code declares, is known by its name.
  for (q in own_traits) {
    assign(
      sub("^.*::", "", q),
      structure(list(name = q), class = "r8_trait"),
      envir = env
    )
  }
  op <- options(r8.namespace = namespace)
  on.exit(options(op), add = TRUE)
  eval(parse(text = lines, keep.source = FALSE), envir = env)
  compared <- r8_exports_compare(ptr, namespace)
  bad <- compared[["type_name"]][compared[["status"]] != "same"]
  if (length(bad) > 0L) {
    r8_fail(
      "rendered_declarations_differ",
      bad = bad
    )
  }
  invisible(NULL)
} # /R8::verify_document


# %% render_document ----
#' The lines of R/r8-types.R
#'
#' @param doc List: The IR document.
#' @param pkg Character: The package.
#' @param codecs Character: The qualified names of the types with a codec.
#'
#' @return Character: The lines.
#'
#' @keywords internal
#' @noRd
render_document <- function(doc, pkg, codecs) {
  ns <- doc[["namespace"]]
  declarations <- type_order(c(doc[["types"]], doc[["traits"]]), ns)
  blocks <- lapply(declarations, function(t) {
    rust_stored <- paste0(ns, "::", t[["name"]]) %in% codecs
    if (is.null(t[["kind"]])) {
      render_trait(t, ns)
    } else if (identical(t[["kind"]], "struct")) {
      render_struct(t, ns, rust_stored)
    } else {
      render_enum(t, ns, rust_stored)
    }
  })
  text <- c(
    "# r8-types.R",
    paste0("# ::", pkg, "::"),
    "# R8::r8document_rust() writes this file from the R8 declarations in",
    "# the package's Rust code, and replaces it when they change.",
    unlist(lapply(blocks, function(b) c("", b)))
  )
  # One element per line: a rendered argument spans several lines.
  unlist(lapply(text, function(l) {
    if (nzchar(l)) strsplit(l, "\n", fixed = TRUE)[[1L]] else ""
  }))
} # /R8::render_document


# %% type_order ----
#' Declarations in an order that declares each after those it names
#'
#' @param types List: The IR declarations of types and traits.
#' @param ns Character: The namespace.
#'
#' @return List: The declarations, reordered.
#'
#' @keywords internal
#' @noRd
type_order <- function(types, ns) {
  names <- vapply(types, function(t) t[["name"]], character(1))
  deps <- lapply(types, function(t) {
    refs <- unique(named_refs(t))
    local <- startsWith(refs, paste0(ns, "::"))
    intersect(substring(refs[local], nchar(ns) + 3L), names)
  })
  names(deps) <- names
  out <- character()
  visit <- function(n, path) {
    if (n %in% out) {
      return(invisible(NULL))
    }
    if (n %in% path) {
      r8_fail(
        "declarations_cycle",
        path = c(path, n)
      )
    }
    for (d in deps[[n]]) {
      visit(d, c(path, n))
    }
    out <<- c(out, n)
  }
  for (n in names) {
    visit(n, character())
  }
  types[match(out, names)]
} # /R8::type_order


# %% named_refs ----
#' The qualified names an IR value refers to
#'
#' @param x An IR value: a declaration, field, or field type.
#'
#' @return Character: The names of types and of the traits of `type_dyn()` fields.
#'
#' @keywords internal
#' @noRd
named_refs <- function(x) {
  if (!is.list(x)) {
    return(character())
  }
  kind <- x[["kind"]]
  own <- if (!is.character(kind)) {
    character()
  } else {
    switch(
      kind,
      named = x[["name"]],
      dyn = x[["trait"]],
      matrix_of = ,
      table_of = ,
      subtype = ,
      newtype = x[["of"]],
      struct = x[["extends"]],
      character()
    )
  }
  c(own, unlist(lapply(unname(x), named_refs)))
} # /R8::named_refs


# %% dyn_traits ----
#' The traits that the `type_dyn()` fields of an IR value name
#'
#' @param x An IR value: a declaration, field, or field type.
#'
#' @return Character: The qualified names, each once.
#'
#' @keywords internal
#' @noRd
dyn_traits <- function(x) {
  if (!is.list(x)) {
    return(character())
  }
  own <- if (identical(x[["kind"]], "dyn")) x[["trait"]] else character()
  unique(c(own, unlist(lapply(unname(x), dyn_traits))))
} # /R8::dyn_traits


# %% check_renderable ----
#' Abort for IR members that have no argument in the R declaration calls
#'
#' @param x List: An IR declaration.
#' @param members Character: The members to check.
#' @param declaration Optional Character: The qualified name of the
#'   declaration, where `x` is one, for the message.
#' @param field Optional Character: The field's name, where `x` is a field,
#'   for the message.
#'
#' @return `NULL`, invisibly.
#'
#' @keywords internal
#' @noRd
check_renderable <- function(x, members, declaration = NULL, field = NULL) {
  present <- members[vapply(
    members,
    function(m) {
      v <- x[[m]]
      !is.null(v) && !identical(v, FALSE) && length(v) > 0L
    },
    logical(1)
  )]
  if (length(present) > 0L) {
    r8_fail(
      "members_not_renderable",
      declaration = declaration,
      field = field,
      present = present
    )
  }
  invisible(NULL)
} # /R8::check_renderable


# %% render_struct ----
#' The lines of a struct's declaration
#'
#' @param t List: The IR declaration.
#' @param ns Character: The namespace.
#' @param rust_stored Logical: The type has a codec.
#'
#' @return Character: The lines.
#'
#' @keywords internal
#' @noRd
render_struct <- function(t, ns, rust_stored) {
  qname <- paste0(ns, "::", t[["name"]])
  check_renderable(
    t,
    "extensions",
    declaration = qname
  )
  # A child's declaration lists the fields and rules it adds; its constructor
  # takes the inherited fields too.
  own <- function(x) Filter(function(m) is.null(m[["inherited_from"]]), x)
  fields <- own(t[["fields"]])
  rules <- own(t[["rules"]])
  params <- vapply(
    t[["fields"]],
    function(f) {
      d <- f[["description"]]
      paste0(
        "#' @param ",
        f[["name"]],
        " ",
        if (is.null(d) || !nzchar(d)) {
          paste0("The field `", f[["name"]], "`.")
        } else {
          roxygen_text(d)
        }
      )
    },
    character(1)
  )
  args <- c(
    deparse_string(t[["name"]]),
    paste0("fields = ", render_fields(fields, ns, "  ")),
    if (nzchar(t[["description"]] %||% "")) {
      paste0("description = ", deparse_string(t[["description"]]))
    },
    paste0("version = ", t[["version"]], "L"),
    if (length(rules) > 0L) {
      paste0("rules = ", render_rules(rules, "  "))
    },
    render_extends(t, ns),
    if (rust_stored) "storage = \"rust\""
  )
  c(
    roxygen_block(t, qname),
    params,
    paste0("#' @return A `", qname, "` value."),
    "#' @export",
    paste0(t[["name"]], " <- R8::new_struct("),
    paste0("  ", args, c(rep(",", length(args) - 1L), "")),
    ")"
  )
} # /R8::render_struct


# %% render_extends ----
#' The arguments `extends` and `defaults` of a child's declaration
#'
#' @param t List: The IR declaration.
#' @param ns Character: The namespace.
#'
#' @return Character: The arguments; none for a struct without a parent.
#'
#' @keywords internal
#' @noRd
render_extends <- function(t, ns) {
  if (is.null(t[["extends"]])) {
    return(character())
  }
  parent <- .r8_render_refs[["types"]][[t[["extends"]]]] %||%
    r8_type_ir(t[["extends"]])
  of_parent <- stats::setNames(
    parent[["fields"]],
    vapply(parent[["fields"]], function(f) f[["name"]], character(1))
  )
  default_ir <- function(f) {
    if (is.null(f[["default"]])) "" else canonical_ir(f[["default"]])
  }
  defaults <- character()
  for (f in t[["fields"]]) {
    if (is.null(f[["inherited_from"]])) {
      next
    }
    p <- of_parent[[f[["name"]]]]
    changed <- c(
      if (!identical(f[["sensitive"]], p[["sensitive"]])) "sensitive",
      if (!identical(f[["description"]], p[["description"]])) "description"
    )
    if (length(changed) > 0L) {
      r8_fail(
        "inherited_field_changed",
        ns = ns,
        name = t[["name"]],
        changed = changed,
        field = f[["name"]]
      )
    }
    if (!identical(default_ir(f), default_ir(p))) {
      defaults <- c(
        defaults,
        paste0(
          backtick(f[["name"]]),
          " = ",
          if (is.null(f[["default"]])) {
            "NULL"
          } else {
            render_default(f[["default"]], f[["type"]], ns)
          }
        )
      )
    }
  }
  c(
    paste0("extends = ", type_ref(t[["extends"]], ns)),
    if (length(defaults) > 0L) {
      paste0("defaults = list(", paste(defaults, collapse = ", "), ")")
    }
  )
} # /R8::render_extends


# %% render_enum ----
#' The lines of an enum's declaration
#'
#' @param t List: The IR declaration.
#' @param ns Character: The namespace.
#' @param rust_stored Logical: The type has a codec.
#'
#' @return Character: The lines.
#'
#' @keywords internal
#' @noRd
render_enum <- function(t, ns, rust_stored = FALSE) {
  qname <- paste0(ns, "::", t[["name"]])
  check_renderable(
    t,
    "extensions",
    declaration = qname
  )
  variants <- vapply(
    t[["variants"]],
    function(v) {
      args <- switch(
        v[["kind"]],
        unit = character(),
        struct = c(
          paste0("fields = ", render_fields(v[["fields"]], ns, "      ")),
          if (length(v[["rules"]]) > 0L) {
            paste0("rules = ", render_rules(v[["rules"]], "      "))
          }
        ),
        newtype = {
          # The runtime's declaration check finds a newtype's struct within
          # the document's namespace only.
          if (!startsWith(v[["of"]], paste0(ns, "::"))) {
            r8_fail(
              "variant_struct_foreign",
              name = v[["name"]],
              qname = qname,
              of = v[["of"]]
            )
          }
          paste0("of = ", type_ref(v[["of"]], ns))
        }
      )
      if (nzchar(v[["description"]] %||% "")) {
        args <- c(
          args,
          paste0("description = ", deparse_string(v[["description"]]))
        )
      }
      paste0(
        backtick(v[["name"]]),
        " = R8::variant(",
        paste(args, collapse = ", "),
        ")"
      )
    },
    character(1)
  )
  args <- c(
    deparse_string(t[["name"]]),
    paste0(
      "variants = list(\n    ",
      paste(variants, collapse = ",\n    "),
      "\n  )"
    ),
    if (nzchar(t[["description"]] %||% "")) {
      paste0("description = ", deparse_string(t[["description"]]))
    },
    paste0("tag = ", deparse_string(t[["tag"]] %||% "type")),
    paste0("version = ", t[["version"]], "L"),
    if (rust_stored) "storage = \"rust\""
  )
  c(
    roxygen_block(t, qname),
    paste0("#' @return The type object of `", qname, "`."),
    "#' @export",
    paste0(t[["name"]], " <- R8::new_enum("),
    paste0("  ", args, c(rep(",", length(args) - 1L), "")),
    ")"
  )
} # /R8::render_enum


# %% replacement_refs ----
#' The R objects of the replacement generics that a document declares
#'
#' The trait of a replacement generic `f<-` is `with_f`, and its object the
#' generic.
#'
#' @param traits List: The IR of the document's traits.
#' @param ns Character: The namespace.
#'
#' @return Named character: R source by the trait's qualified name.
#'
#' @keywords internal
#' @noRd
replacement_refs <- function(traits, ns) {
  out <- character()
  for (t in traits) {
    if (!isTRUE(t[["generic"]])) {
      next
    }
    m <- t[["methods"]][[1L]][["name"]]
    if (endsWith(m, "<-")) {
      out[[paste0(ns, "::", t[["name"]])]] <- backtick(m)
    }
  }
  out
} # /R8::replacement_refs


# %% render_arg ----
#' A typed parameter as `arg()`
#'
#' @param p List: The IR parameter.
#' @param ns Character: The namespace.
#'
#' @return Character.
#'
#' @keywords internal
#' @noRd
render_arg <- function(p, ns) {
  type <- p[["type"]]
  default <- if (!is.null(p[["default"]])) {
    render_default(p[["default"]], type, ns)
  } else if (identical(type[["kind"]], "option") && "default" %in% names(p)) {
    # An absent value is the default NULL of an optional parameter.
    "NULL"
  }
  paste0(
    "R8::arg(",
    paste(c(render_type(type, ns), default), collapse = ", "),
    ")"
  )
} # /R8::render_arg


# %% params_in_r_order ----
#' The parameters of a method in the order of R's formals
#'
#' The IR holds `...` last and the number of parameters before it in
#' `positional`; R's formals hold `...` after those parameters, and `params()`
#' writes an empty `...` that ends them as `"*"`.
#'
#' spec: R8/class-system#keyword-only-parameters
#'
#' @param m List: The IR method.
#'
#' @return List: The parameters, with `"*"` in place of an empty `...`.
#'
#' @keywords internal
#' @noRd
params_in_r_order <- function(m) {
  params <- m[["params"]]
  k <- m[["positional"]]
  if (is.null(k)) {
    return(params)
  }
  names <- vapply(params, function(p) if (is.list(p)) p[["name"]] else p, "")
  dots <- names == "..."
  rest <- params[!dots]
  boundary <- if (any(dots)) params[dots] else list("*")
  c(rest[seq_len(k)], boundary, rest[seq_along(rest) > k])
} # /R8::params_in_r_order


# %% render_params ----
#' The parameters of a method as `params()`
#'
#' @param params List: The parameters, in the order of R's formals
#'   (`params_in_r_order()`).
#' @param ns Character: The namespace.
#'
#' @return Character.
#'
#' @keywords internal
#' @noRd
render_params <- function(params, ns) {
  args <- vapply(
    params,
    function(p) {
      name <- if (is.list(p)) p[["name"]] else p
      if (name %in% c("...", "*")) {
        paste0("\"", name, "\"")
      } else if (is.list(p) && !is.null(p[["type"]])) {
        paste0(backtick(name), " = ", render_arg(p, ns))
      } else {
        backtick(name)
      }
    },
    character(1)
  )
  paste0("R8::params(", paste(args, collapse = ", "), ")")
} # /R8::render_params


# %% render_method ----
#' The arguments of `generic()` and `trait_method()` that a method's IR states
#'
#' @param m List: The IR method.
#' @param ns Character: The namespace.
#'
#' @return Character: The arguments.
#'
#' @keywords internal
#' @noRd
render_method <- function(m, ns) {
  marked <- Filter(
    function(p) is.list(p) && isTRUE(p[["dispatch"]]),
    m[["params"]]
  )
  ret <- m[["return_type"]]
  c(
    render_params(params_in_r_order(m), ns),
    if (nzchar(m[["description"]] %||% "")) {
      paste0("description = ", deparse_string(m[["description"]]))
    },
    if (length(marked) > 0L) {
      names <- vapply(marked, function(p) p[["name"]], character(1))
      paste0("dispatch = ", r_vector(vapply(names, deparse_string, "")))
    },
    if (identical(ret, "Self")) {
      "return_type = \"Self\""
    } else if (!is.null(ret)) {
      paste0("return_type = ", render_type(ret, ns))
    }
  )
} # /R8::render_method


# %% render_trait ----
#' The lines of a trait's declaration
#'
#' A trait of one method with the trait's name is a `generic()`; any other is
#' a `new_trait()`, with a binding for each generic that it makes.
#'
#' @param t List: The IR declaration.
#' @param ns Character: The namespace.
#'
#' @return Character: The lines.
#'
#' @keywords internal
#' @noRd
render_trait <- function(t, ns) {
  qname <- paste0(ns, "::", t[["name"]])
  check_renderable(t, "supertraits", declaration = qname)
  call_lines <- function(binding, fn, args) {
    c(
      paste0(backtick(binding), " <- R8::", fn, "("),
      paste0("  ", args, c(rep(",", length(args) - 1L), "")),
      ")"
    )
  }
  if (isTRUE(t[["generic"]])) {
    m <- t[["methods"]][[1L]]
    # A generic's description is its method's.
    m[["description"]] <- generic_description(t)
    return(c(
      generic_roxygen(
        m,
        ns,
        paste0("The generic `", qname, "`, declared in Rust.")
      ),
      call_lines(
        m[["name"]],
        "generic",
        c(deparse_string(m[["name"]]), render_method(m, ns))
      )
    ))
  }
  methods <- vapply(
    t[["methods"]],
    function(m) {
      paste0(
        backtick(m[["name"]]),
        " = R8::trait_method(",
        paste(render_method(m, ns), collapse = ", "),
        ")"
      )
    },
    character(1)
  )
  required <- vapply(
    t[["required_fields"]],
    function(f) paste0(backtick(f[["name"]]), " = ", render_field(f, ns)),
    character(1)
  )
  args <- c(
    deparse_string(t[["name"]]),
    paste0(
      "methods = list(\n    ",
      paste(methods, collapse = ",\n    "),
      "\n  )"
    ),
    if (nzchar(t[["description"]] %||% "")) {
      paste0("description = ", deparse_string(t[["description"]]))
    },
    if (!is.null(t[["tag"]])) paste0("tag = ", deparse_string(t[["tag"]])),
    if (length(required) > 0L) {
      paste0("required_fields = list(", paste(required, collapse = ", "), ")")
    }
  )
  # A method of an S3 generic is called by that generic.
  own <- Filter(
    function(m) is.null(existing_generic(m[["name"]], globalenv())),
    t[["methods"]]
  )
  c(
    roxygen_block(c(list(kind = "trait"), t), qname),
    "#' @return The trait object.",
    "#' @export",
    call_lines(t[["name"]], "new_trait", args),
    unlist(lapply(own, function(m) {
      c(
        "",
        generic_roxygen(m, ns, paste0("A generic of the trait `", qname, "`.")),
        paste0(
          backtick(m[["name"]]),
          " <- ",
          backtick(t[["name"]]),
          "@",
          backtick(m[["name"]])
        )
      )
    }))
  )
} # /R8::render_trait


# %% generic_description ----
#' The description of a generic that Rust declares
#'
#' @param t List: The IR of its trait.
#'
#' @return Character: The description of the Rust trait's method, or else of the
#'   trait.
#'
#' @keywords internal
#' @noRd
generic_description <- function(t) {
  own <- t[["methods"]][[1L]][["description"]] %||% ""
  if (nzchar(own)) own else t[["description"]] %||% ""
} # /R8::generic_description


# %% generic_roxygen ----
#' The roxygen block of a generic
#'
#' @param m List: The IR method.
#' @param ns Character: The namespace.
#' @param what Character: The sentence that says what it is.
#'
#' @return Character: The lines.
#'
#' @keywords internal
#' @noRd
generic_roxygen <- function(m, ns, what) {
  d <- m[["description"]] %||% ""
  dispatched <- dispatch_names(m[["params"]])
  params <- vapply(
    params_in_r_order(m),
    function(p) {
      name <- if (is.list(p)) p[["name"]] else p
      text <- if (is.list(p)) p[["description"]] %||% "" else ""
      if (identical(name, "*")) {
        name <- "..."
        text <- paste(
          "Must be empty. Marks the end of the positional parameters: every",
          "parameter after it is passed by its full name; an entry here is",
          "refused, naming the parameter to use."
        )
      }
      if (!nzchar(text)) {
        text <- if (identical(name, "...")) {
          "Arguments of the method."
        } else if (name %in% dispatched) {
          "A value, whose type selects the method."
        } else {
          paste0("The parameter `", name, "`.")
        }
      }
      paste0("#' @param ", name, " ", roxygen_text(text))
    },
    character(1)
  )
  ret <- m[["return_type"]]
  value <- if (endsWith(m[["name"]], "<-")) {
    "The value with the replacement, of its type."
  } else if (is.null(ret)) {
    "The result of the method."
  } else if (identical(ret, "Self")) {
    paste0("A value of the type of `", dispatched[[1L]], "`.")
  } else {
    paste0(
      "The result of the method: ",
      plain_notation(r8_type_notation(ret)),
      "."
    )
  }
  c(
    paste0("#' ", m[["name"]]),
    "#'",
    if (nzchar(d)) {
      c(
        paste0("#' ", strsplit(roxygen_text(d), "\n", fixed = TRUE)[[1L]]),
        "#'"
      )
    },
    paste0("#' ", what),
    "#'",
    params,
    paste0("#' @return ", value),
    "#' @export"
  )
} # /R8::generic_roxygen


# %% roxygen_block ----
#' The title and description lines of a type's roxygen block
#'
#' @param t List: The IR declaration.
#' @param qname Character: The qualified name.
#'
#' @return Character: The lines.
#'
#' @keywords internal
#' @noRd
roxygen_block <- function(t, qname) {
  d <- t[["description"]] %||% ""
  c(
    paste0("#' ", t[["name"]]),
    "#'",
    if (nzchar(d)) {
      c(
        paste0("#' ", strsplit(roxygen_text(d), "\n", fixed = TRUE)[[1L]]),
        "#'"
      )
    },
    paste0("#' The ", t[["kind"]], " `", qname, "`, declared in Rust."),
    "#'"
  )
} # /R8::roxygen_block


# %% roxygen_text ----
#' Text for a roxygen comment, with Rd's `%` escaped
#'
#' @param x Character: The text.
#'
#' @return Character.
#'
#' @keywords internal
#' @noRd
roxygen_text <- function(x) {
  gsub("%", "\\%", x, fixed = TRUE)
} # /R8::roxygen_text


# %% render_fields ----
#' The R list of fields
#'
#' @param fields List: The IR fields.
#' @param ns Character: The namespace.
#' @param indent Character: The indentation of the enclosing call's arguments.
#'
#' @return Character: One string, possibly over several lines.
#'
#' @keywords internal
#' @noRd
render_fields <- function(fields, ns, indent) {
  if (length(fields) == 0L) {
    return("list()")
  }
  items <- vapply(
    fields,
    function(f) paste0(backtick(f[["name"]]), " = ", render_field(f, ns)),
    character(1)
  )
  paste0(
    "list(\n",
    paste0(indent, "  ", items, collapse = ",\n"),
    "\n",
    indent,
    ")"
  )
} # /R8::render_fields


# %% render_field ----
#' A field as `field(...)`, or as its bare type when it has no other facts
#'
#' @param f List: The IR field.
#' @param ns Character: The namespace.
#'
#' @return Character.
#'
#' @keywords internal
#' @noRd
render_field <- function(f, ns) {
  check_renderable(f, "inherited_from", field = f[["name"]])
  type <- render_type(f[["type"]], ns)
  args <- c(
    if (!is.null(f[["default"]])) {
      paste0("default = ", render_default(f[["default"]], f[["type"]], ns))
    },
    if (nzchar(f[["description"]] %||% "")) {
      paste0("description = ", deparse_string(f[["description"]]))
    },
    if (isTRUE(f[["sensitive"]])) "sensitive = TRUE",
    if (!is.null(f[["unit"]])) paste0("unit = ", deparse_string(f[["unit"]])),
    switch(
      f[["resolve"]][["policy"]] %||% "",
      computed = paste0(
        "compute = calc(",
        render_logic(f[["resolve"]][["expr"]]),
        ")"
      ),
      context = "context = TRUE"
    ),
    if (isTRUE(f[["unique"]])) "unique = TRUE",
    if (isFALSE(f[["required"]])) "required = FALSE",
    if (length(f[["extensions"]]) > 0L) {
      paste0("extensions = ", deparse_value(f[["extensions"]]))
    }
  )
  if (length(args) == 0L) {
    return(type)
  }
  # A column's own facts take column(); everything else is field().
  fn <- if (isTRUE(f[["unique"]]) || isFALSE(f[["required"]])) {
    "column"
  } else {
    "field"
  }
  paste0("R8::", fn, "(", paste(c(type, args), collapse = ", "), ")")
} # /R8::render_field


# %% render_type ----
#' A field type as the R call that declares it
#'
#' @param t List: The IR field type.
#' @param ns Character: The namespace.
#'
#' @return Character.
#'
#' @keywords internal
#' @noRd
render_type <- function(t, ns) {
  kind <- t[["kind"]]
  call <- function(fn, ...) {
    args <- c(...)
    paste0("R8::", fn, "(", paste(args, collapse = ", "), ")")
  }
  arg <- function(name, value) {
    if (is.null(value)) NULL else paste0(name, " = ", value)
  }
  int <- function(x) if (is.null(x)) NULL else r_number(x, integer = TRUE)
  dbl <- function(x) if (is.null(x)) NULL else r_number(x)
  ints <- function(x) {
    if (is.null(x)) NULL else r_vector(vapply(x, r_number, "", integer = TRUE))
  }
  bounds <- function(f) {
    c(
      arg("min", f(t[["min"]])),
      arg("max", f(t[["max"]])),
      arg("exclusive_min", f(t[["exclusive_min"]])),
      arg("exclusive_max", f(t[["exclusive_max"]]))
    )
  }
  strings <- function(x) {
    if (is.null(x)) NULL else r_vector(vapply(x, deparse_string, ""))
  }
  switch(
    kind,
    logical = call("type_logical"),
    raw = call("type_raw"),
    date = call("type_date"),
    position = call("type_position"),
    posixct = call(
      "type_posixct",
      arg("zone", if (!is.null(t[["zone"]])) deparse_string(t[["zone"]])),
      if (isTRUE(t[["round_to_microsecond"]])) "round_to_microsecond = TRUE"
    ),
    posixct_open = call(
      "type_posixct_open",
      if (isTRUE(t[["round_to_microsecond"]])) "round_to_microsecond = TRUE"
    ),
    semi_structured = call("type_semi_structured"),
    integer = call(
      "type_integer",
      bounds(int),
      arg("values", ints(t[["values"]])),
      if (isTRUE(t[["whole_doubles"]])) "whole_doubles = TRUE"
    ),
    double = call(
      "type_double",
      bounds(dbl),
      if (isTRUE(t[["infinite"]])) "infinite = TRUE",
      if (isTRUE(t[["nan"]])) "nan = TRUE",
      arg(
        "values",
        if (!is.null(t[["values"]])) {
          r_vector(vapply(t[["values"]], r_number, ""))
        }
      ),
      if (isTRUE(t[["integers"]])) "integers = TRUE"
    ),
    character = call(
      "type_character",
      arg(
        "pattern",
        if (!is.null(t[["pattern"]])) deparse_string(t[["pattern"]])
      ),
      arg("values", strings(t[["values"]]))
    ),
    factor = call(
      "type_factor",
      arg("levels", strings(t[["levels"]])),
      if (isTRUE(t[["ordered"]])) "ordered = TRUE",
      if (isTRUE(t[["missing"]])) "missing = TRUE"
    ),
    factor_open = call(
      "type_factor_open",
      if (isTRUE(t[["ordered"]])) "ordered = TRUE",
      if (isTRUE(t[["missing"]])) "missing = TRUE"
    ),
    host_class = call(
      "host_class",
      deparse_string(t[["class"]]),
      if (nzchar(t[["package"]] %||% "")) {
        arg("package", deparse_string(t[["package"]]))
      },
      if (identical(t[["system"]], "s4")) "system = \"s4\""
    ),
    vec = call(
      "type_vec",
      render_type(t[["element"]], ns),
      arg("min_length", int(t[["min_length"]])),
      arg("max_length", int(t[["max_length"]])),
      if (isTRUE(t[["unique"]])) "unique = TRUE"
    ),
    option = call("type_option", render_type(t[["inner"]], ns)),
    btree_map = ,
    index_map = call(
      paste0("type_", kind),
      render_type(t[["value"]], ns),
      if (length(t[["keys"]]) > 0L) {
        arg(
          "keys",
          render_type(c(list(kind = "character"), t[["keys"]]), ns)
        )
      }
    ),
    named = type_ref(t[["name"]], ns),
    subtype = call("type_subtype", type_ref(t[["of"]], ns)),
    dyn = call("type_dyn", type_ref(t[["trait"]], ns)),
    matrix = call(
      "type_matrix",
      arg("type", render_type(t[["element"]], ns)),
      arg("nrow", int(t[["nrow"]])),
      arg("ncol", int(t[["ncol"]]))
    ),
    matrix_of = call("type_matrix", arg("of", type_ref(t[["of"]], ns))),
    array = call(
      "type_array",
      arg("type", render_type(t[["element"]], ns)),
      arg("dim", ints(t[["dim"]]))
    ),
    sparse_matrix = call(
      "type_sparse_matrix",
      arg("type", render_type(t[["element"]], ns)),
      arg("nrow", int(t[["nrow"]])),
      arg("ncol", int(t[["ncol"]]))
    ),
    table = call(
      "type_table",
      paste0(
        "columns = list(",
        paste(
          vapply(
            t[["columns"]],
            function(f) {
              paste0(backtick(f[["name"]]), " = ", render_field(f, ns))
            },
            ""
          ),
          collapse = ", "
        ),
        ")"
      ),
      if (isTRUE(t[["open"]])) "open = TRUE",
      if (length(t[["rules"]]) > 0L) {
        arg("rules", render_rules(t[["rules"]], ""))
      }
    ),
    table_of = call("type_table", arg("of", type_ref(t[["of"]], ns))),
    r8_fail(
      "field_type_not_renderable",
      kind = kind
    )
  )
} # /R8::render_type


# %% type_ref ----
#' The R object of a named type or trait
#'
#' A type of the namespace `ns` is the object the rendered file defines, and a
#' trait of it the object of the trait's name that the package defines; a type
#' or a trait of another namespace is the exported object that
#' `foreign_refs()` found, such as `r8resample::Resampler`.
#'
#' @param qname Character: The qualified name.
#' @param ns Character: The namespace.
#'
#' @return Character: The object as R source.
#'
#' @keywords internal
#' @noRd
type_ref <- function(qname, ns) {
  if (isTRUE(.r8_render_refs[["bare"]])) {
    return(backtick(sub("^.*::", "", qname)))
  }
  foreign <- .r8_render_refs[["map"]]
  if (qname %in% names(foreign)) {
    return(foreign[[qname]])
  }
  prefix <- paste0(ns, "::")
  if (startsWith(qname, prefix)) {
    return(backtick(substring(qname, nchar(prefix) + 1L)))
  }
  r8_fail("namespace_not_imported", q = qname, ns = sub("::[^:]*$", "", qname))
} # /R8::type_ref


# %% render_rules ----
#' The R list of rules
#'
#' @param rules List: The IR rules.
#' @param indent Character: The indentation of the enclosing call's arguments.
#'
#' @return Character: One string, possibly over several lines.
#'
#' @keywords internal
#' @noRd
render_rules <- function(rules, indent) {
  items <- vapply(
    rules,
    function(r) {
      paste0(
        "R8::rule(",
        paste(
          c(
            render_logic(r[["invariant"]]),
            if (!is.null(r[["when"]])) {
              paste0("when = ", render_logic(r[["when"]]))
            },
            if (!is.null(r[["description"]])) {
              paste0("description = ", deparse_string(r[["description"]]))
            },
            if (!is.null(r[["id"]])) {
              paste0("id = ", deparse_string(r[["id"]]))
            }
          ),
          collapse = ", "
        ),
        ")"
      )
    },
    character(1)
  )
  if (!nzchar(indent)) {
    return(paste0("list(", paste(items, collapse = ", "), ")"))
  }
  paste0(
    "list(\n",
    paste0(indent, "  ", items, collapse = ",\n"),
    "\n",
    indent,
    ")"
  )
} # /R8::render_rules


# %% render_logic ----
#' A JSONLogic expression as the R expression that compiles to it
#'
#' Renders the expression as R, compiles the rendering as `rule()` does, and
#' keeps it when the compiled expression is identical to `x`, each constant of
#' the same kind; otherwise the expression renders as `R8::json_ir()` of its
#' text in R8's JSON form, an integer as `{"$integer": n}` and a double as a
#' plain number, which `json_ir()` reads back in the same kinds.
#' spec: R8/cleanup#the-json-form-of-a-number-without-a-declared-type
#'
#' @param x The JSONLogic expression, as `r8_exports_document()` returns it.
#'
#' @return Character.
#'
#' @keywords internal
#' @noRd
render_logic <- function(x) {
  e <- logic_to_r(x)
  if (!is.null(e)) {
    text <- paste(deparse(e, width.cutoff = 500L), collapse = " ")
    compiled <- r8_logic(parse(text = text, keep.source = FALSE)[[1L]])
    if (identical(compiled, x)) {
      return(text)
    }
  }
  render_json_ir(r8_logic_json(x))
} # /R8::render_logic


# %% logic_to_r ----
#' A JSONLogic expression as an R call, or `NULL` when R has no form for it
#'
#' @param x The JSONLogic expression.
#'
#' @return Language, a constant, or `NULL`.
#'
#' @keywords internal
#' @noRd
logic_to_r <- function(x) {
  fail <- function() stop("no R form", call. = FALSE)
  to_r <- function(x) {
    # The missing constant.
    if (is.null(x)) {
      return(NA)
    }
    if (inherits(x, "r8_json_ir")) {
      fail()
    }
    if (is.atomic(x) && length(x) == 1L) {
      return(x)
    }
    if (!is.list(x)) {
      fail()
    }
    keys <- names(x)
    if (is.null(keys)) {
      # An array literal of constants.
      if (
        all(vapply(x, function(a) is.atomic(a) && length(a) == 1L, logical(1)))
      ) {
        return(as.call(c(as.name("c"), x)))
      }
      fail()
    }
    if (length(x) != 1L) {
      fail()
    }
    op <- keys[[1L]]
    operands <- x[[1L]]
    # A path, `list(val = list("kernel", "gamma"))`: its names in order, the
    # first `.x` where it is the element of an enclosing all() or any().
    if (op == "val") {
      if (
        !is.list(operands) ||
          length(operands) == 0L ||
          !all(vapply(
            operands,
            function(n) is.character(n) && length(n) == 1L && nzchar(n),
            logical(1)
          ))
      ) {
        fail()
      }
      out <- as.name(operands[[1L]])
      for (p in operands[-1L]) {
        out <- call("$", out, as.name(p))
      }
      return(out)
    }
    # The operands, an array.
    if (!is.list(operands) || !is.null(names(operands))) {
      fail()
    }
    # An aggregate of the cells that are not missing: `na.rm = TRUE`.
    if (
      length(operands) == 1L &&
        is.list(operands[[1L]]) &&
        identical(names(operands[[1L]]), "na_rm")
    ) {
      fn <- r_spelling()[op]
      inner <- operands[[1L]][[1L]]
      if (!is.list(inner) || !is.null(names(inner)) || is.na(fn)) {
        fail()
      }
      return(as.call(c(
        as.name(unname(fn)),
        lapply(inner, to_r),
        list(na.rm = TRUE)
      )))
    }
    if (op == "is_variant") {
      if (length(operands) != 2L || !is.character(operands[[2L]])) {
        fail()
      }
      return(call("is_variant", to_r(operands[[1L]]), operands[[2L]]))
    }
    if (op == "if") {
      if (!length(operands) %in% c(2L, 3L)) {
        fail()
      }
      return(as.call(c(as.name("if"), lapply(operands, to_r))))
    }
    # A typed function by its qualified name, then its arguments by name.
    if (op == "call") {
      n <- length(operands)
      if (n %% 2L != 1L || !is.character(operands[[1L]])) {
        fail()
      }
      parts <- strsplit(operands[[1L]], "::", fixed = TRUE)[[1L]]
      if (length(parts) != 2L) {
        fail()
      }
      at <- seq_len((n - 1L) / 2L) * 2L
      args <- lapply(operands[at + 1L], to_r)
      names(args) <- vapply(operands[at], as.character, "")
      head <- call("::", as.name(parts[[1L]]), as.name(parts[[2L]]))
      return(as.call(c(list(head), args)))
    }
    fn <- r_spelling()[op]
    if (is.na(fn)) {
      fail()
    }
    if (op %in% c("and", "or") && length(operands) != 2L) {
      fail()
    }
    as.call(c(as.name(unname(fn)), lapply(operands, to_r)))
  }
  tryCatch(to_r(x), error = function(e) NULL)
} # /R8::logic_to_r


# %% r_spelling ----
#' The R spelling of each JSONLogic operator that rules compile from
#'
#' @return Named character: R function names, by JSONLogic operator.
#'
#' @keywords internal
#' @noRd
r_spelling <- function() {
  ops <- r8_rule_operators()
  ops <- ops[!names(ops) %in% c("&", "|")]
  stats::setNames(names(ops), unname(ops))
} # /R8::r_spelling


# %% render_default ----
#' A default value as the R value that declares it
#'
#' Logical, integer, double, and character values, vectors of them, and the unit
#' variants of an enum of the namespace render as R values; the R value of a
#' scalar or a vector is kept when its JSON form as a default is the same
#' canonical JSON. Every other default renders as `R8::json_ir()` of the
#' document form of the default by its type, which writes an integer of a value
#' of `type_semi_structured()` as `{"$integer": n}`, or, for a type outside the
#' registry, of its JSON text.
#' spec: R8/cleanup#the-json-form-of-a-number-without-a-declared-type
#'
#' @param x The default, as `r8_exports_document()` returns it.
#' @param type List: The field's IR type.
#' @param ns Character: The namespace.
#'
#' @return Character.
#'
#' @keywords internal
#' @noRd
render_default <- function(x, type, ns) {
  target <- canonical_ir(x)
  base <- if (identical(type[["kind"]], "option")) type[["inner"]] else type
  kind <- base[["kind"]]
  scalar <- function(v, k) {
    if (inherits(v, "r8_json_ir") || !is.atomic(v) || length(v) != 1L) {
      return(NULL)
    }
    switch(
      k,
      logical = if (is.logical(v)) deparse(v),
      integer = if (is.numeric(v)) r_number(v, integer = TRUE),
      double = if (is.numeric(v)) r_number(v),
      character = if (is.character(v)) deparse_string(v),
      NULL
    )
  }
  text <- if (kind %in% c("logical", "integer", "double", "character")) {
    scalar(x, kind)
  } else if (identical(kind, "vec") && is.list(x) && length(x) > 0L) {
    items <- lapply(x, scalar, k = base[["element"]][["kind"]])
    if (all(!vapply(items, is.null, logical(1)))) {
      r_vector(unlist(items))
    }
  } else if (identical(kind, "named") && is.character(x) && length(x) == 1L) {
    # A unit variant of an enum, written as the variant's name; the
    # declaration of the file checks it.
    paste0(type_ref(base[["name"]], ns), "@", backtick(x))
  }
  if (!is.null(text) && !identical(kind, "named")) {
    value <- eval(parse(text = text, keep.source = FALSE)[[1L]], baseenv())
    if (!identical(r8_default_canonical(value, type), target)) {
      text <- NULL
    }
  }
  json <- if (is.null(text)) r8_default_canonical(x, type) else ""
  text %||% render_json_ir(if (nzchar(json)) json else r8_ir_json(x))
} # /R8::render_default


# %% canonical_ir ----
#' The canonical JSON text of an IR value
#'
#' @param x An IR value, as `r8_exports_document()` returns it or an R declaration
#'   builds it.
#'
#' @return Character.
#'
#' @keywords internal
#' @noRd
canonical_ir <- function(x) {
  r8_canonical_json(r8_ir_json(x))
} # /R8::canonical_ir


# %% render_json_ir ----
#' `R8::json_ir()` of JSON text
#'
#' @param text Character: JSON text.
#'
#' @return Character.
#'
#' @keywords internal
#' @noRd
render_json_ir <- function(text) {
  quoted <- if (!grepl("['\\\\]", text)) {
    paste0("'", text, "'")
  } else {
    deparse_string(text)
  }
  paste0("R8::json_ir(", quoted, ")")
} # /R8::render_json_ir


# %% r_number ----
#' A number as R source, in the fewest digits that read back exactly
#'
#' @param x Numeric: One number.
#' @param integer Logical: Write an integer literal.
#'
#' @return Character.
#'
#' @keywords internal
#' @noRd
r_number <- function(x, integer = FALSE) {
  x <- as.numeric(unclass(x))
  if (integer) {
    return(paste0(format(as.integer(x)), "L"))
  }
  for (d in 15:17) {
    s <- sprintf("%.*g", d, x)
    if (as.numeric(s) == x) {
      break
    }
  }
  s
} # /R8::r_number


# %% r_vector ----
#' Values as R source of a vector
#'
#' @param x Character: The values as R source.
#'
#' @return Character.
#'
#' @keywords internal
#' @noRd
r_vector <- function(x) {
  if (length(x) == 1L) x else paste0("c(", paste(x, collapse = ", "), ")")
} # /R8::r_vector


# %% deparse_string ----
#' A string as R source
#'
#' @param x Character: One string.
#'
#' @return Character.
#'
#' @keywords internal
#' @noRd
deparse_string <- function(x) {
  encodeString(x, quote = "\"")
} # /R8::deparse_string


# %% deparse_value ----
#' A value as R source, on one line
#'
#' @param x The value.
#'
#' @return Character.
#'
#' @keywords internal
#' @noRd
deparse_value <- function(x) {
  paste(deparse(x, width.cutoff = 500L), collapse = " ")
} # /R8::deparse_value


# %% backtick ----
#' A name as R source, backticked when it is not syntactic
#'
#' @param x Character: The name.
#'
#' @return Character.
#'
#' @keywords internal
#' @noRd
backtick <- function(x) {
  if (make.names(x) == x) x else paste0("`", x, "`")
} # /R8::backtick
