# generate.R
# ::R8::
# 2026- EDG rtemis.org

# The generator of R/r8-types.R: the R declarations of the types and traits a
# package declares in Rust, which the core writes from the declarations of the
# package's compiled exports (R8.h), each default checked by R's read-back
# (r8_document_source()). R finds the objects of other namespaces and the
# generics that R holds. The generated file is checked by declaring it and
# comparing the declaration hash of every type with the exports' hash.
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
#' refused (`rule_constant_unspellable`), and one that R's rule text reads back
#' to no rule (`rule_not_writable`); such a declaration reads from its record.
#' A default that holds a value of a struct (`default_not_writable`), a member that the
#' R declaration calls do not take, such as a parameter's `columns_of`
#' (`members_not_renderable`), and a table type (`table_type_not_writable`)
#' are refused as well, and the generator writes no file.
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
  .r8_render_refs[["ptr"]] <- ptr
  .r8_render_refs[["map"]] <- c(
    foreign_refs(doc, path),
    replacement_refs(doc[["traits"]], namespace)
  )
  on.exit(
    {
      .r8_render_refs[["ptr"]] <- NULL
      .r8_render_refs[["map"]] <- NULL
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


# While r8document_rust() renders: `ptr`, the package's exports table, and
# `map`, the R objects of the types and traits of other namespaces that the
# rendered file names and those of its replacement generics, by qualified
# name.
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
#' The core writes the file from the declarations of the exports table being
#' rendered, each after those it names, and checks each default by R's
#' read-back (`r8_document_source()`). A part without R source is refused
#' with its record.
#' spec: R8/cleanup#the-r-source-that-the-core-writes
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
  unwrap(r8_document_source(
    .r8_render_refs[["ptr"]],
    doc[["namespace"]],
    pkg,
    codecs,
    .r8_render_refs[["map"]],
    s3_generics(doc[["traits"]])
  ))
} # /R8::render_document


# %% s3_generics ----
#' The methods of traits that extend a generic that R holds
#'
#' A method of a trait whose name is a generic of the base packages, of the
#' imports, or of R8 is called by that generic, and the generated file binds
#' no generic of it (`existing_generic()`).
#'
#' @param traits List: The IR of the document's traits.
#'
#' @return Character: The methods' names.
#'
#' @keywords internal
#' @noRd
s3_generics <- function(traits) {
  methods <- unlist(lapply(traits, function(t) {
    if (!isTRUE(t[["generic"]])) {
      vapply(t[["methods"]], function(m) m[["name"]], character(1))
    }
  }))
  as.character(Filter(
    function(m) !is.null(existing_generic(m, globalenv())),
    unique(methods)
  ))
} # /R8::s3_generics


# %% declaration_lines ----
#' The lines of a struct's, an enum's, or a trait's declaration
#'
#' The core writes the lines from the declaration of `ns::name` that the
#' exports table being rendered holds over the registry, or that the registry
#' holds, and checks each default by R's read-back
#' (`r8_declaration_source()`). A part without R source is refused with its
#' record.
#' spec: R8/cleanup#the-r-source-that-the-core-writes
#'
#' @param name Character: The declaration's name.
#' @param ns Character: The namespace.
#' @param rust_stored Logical: The type has a codec.
#' @param generics Character: The methods that extend a generic that R holds.
#'
#' @return Character: The lines.
#'
#' @keywords internal
#' @noRd
declaration_lines <- function(
  name,
  ns,
  rust_stored = FALSE,
  generics = character()
) {
  unwrap(r8_declaration_source(
    .r8_render_refs[["ptr"]],
    ns,
    name,
    rust_stored,
    .r8_render_refs[["map"]],
    generics
  ))
} # /R8::declaration_lines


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
