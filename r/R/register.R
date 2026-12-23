# register.R
# ::R8::
# 2026- EDG rtemis.org

# The methods each package implements in compiled code, by package: a data
# frame of `trait_name`, `key` (the text of the impl's key), and `method`,
# which the roclet `r8rd()` documents.
.r8_compiled_methods <- new.env(parent = emptyenv())

# By package, the external pointers to compiled functions that the closures
# of its compiled methods hold (`compiled_method()`), cleared when the
# package has registered again (`end_load()`) or unloads
# (`clear_compiled_functions()`).
.r8_compiled_ptrs <- new.env(parent = emptyenv())

# While a package registers, `methods`: the S3 methods that the end of its
# registration registers with R (`register_class_s3()`), each a list of the
# arguments of `registerS3method()`. A registration within it holds its own.
.r8_loading <- new.env(parent = emptyenv())

# The S3 methods of the impls that `begin_code()` took out of R's tables, by
# package, as `withdraw_impls()` gives them, until the package registers.
.r8_code_methods <- new.env(parent = emptyenv())

# The packages whose `onUnload` hook clears their pointers.
.r8_unload_hooks <- new.env(parent = emptyenv())


# %% r8register ----
#' Register a package's R8 declarations
#'
#' A package's top-level `new_struct()`, `new_enum()`, `new_trait()`, and
#' `impl()` calls run when the package is installed, and record themselves in
#' the package's namespace. `r8register()`, called from the package's
#' `.onLoad()`, registers them in the session: it checks each declaration
#' again and makes its types, traits, and impls available. Registering a
#' package again replaces its declarations. A version of the package without an
#' impl that the session holds from an earlier one takes the impl out; the
#' types, traits, and typed functions that it lacks stay, for the values and
#' the packages that use them. R keeps the compiled code of the first load of a
#' version: a session that loads a compiled version, then another, then the
#' first again runs the compiled code of the second.
#'
#' `pkgload::load_all()` runs the package's code before `.onLoad()`. The first
#' declaration of that code takes out the impls of the earlier load, and holds
#' its traits and typed functions aside until `r8register()` ends the
#' replacement. A load that fails midway leaves the package's types and what its
#' code declared before the failure, and the next load begins again from there.
#'
#' `r8register()` is the last call of `.onLoad()`. A registration that signals
#' an error, or a warning that a handler turns into one, brings back what R8
#' held before it: no declaration for a package's first registration, and the
#' declarations, methods, and compiled code of the earlier one otherwise. An
#' error that `.onLoad()` raises after the call leaves the new registration.
#'
#' A package with compiled exports, the types and the methods of its Rust code,
#' registers them after its R declarations. Every type of the exports has an R declaration with the same
#' declaration hash, the type of every codec is declared with
#' `storage = "rust"`, and every type declared with `storage = "rust"` has a codec;
#' otherwise registration signals `r8_declaration_error` and lists each
#' difference. `r8document_rust()` generates the R declarations of types
#' declared in Rust. Each impl declaration of the exports is built from its
#' impl entries, grouped by trait and positions.
#'
#' @section Types that other packages use:
#' The compiled code of a package holds the declarations of the types of other
#' packages that it was compiled against. It reads the fields of a value of such
#' a type, by name, when every value that the registered declaration admits is
#' one that the compiled declaration admits: fields may be added or reordered,
#' bounds tightened, and rules added. A field removed or renamed, another type
#' or unit, a bound loosened, a rule removed, and another `version` are a
#' warning of class `r8_declaration_warning` when the package loads, and an error
#' when its code reads a value. A struct that extends a struct of another
#' package is refused at load when the parent's fields or rules differ.
#'
#' A package does not change a type that other packages use without
#' coordinating the change with them: see the section "Changing a type that
#' other packages use" of [new_struct()].
#'
#' @param ... Must be empty. Marks the end of the positional parameters:
#'   every parameter after it is passed by its full name; an entry here is
#'   refused, naming the parameter to use.
#' @param pkgname Optional Character: The package; by default, the package
#'   whose code calls `r8register()`.
#'
#' @return The number of declarations registered, invisibly.
#'
#' @examples
#' # In the file R/zzz.R of a package
#' .onLoad <- function(libname, pkgname) {
#'   R8::r8register()
#' }
#'
#' @export
r8register <- function(..., pkgname = NULL) {
  if (...length() > 0L) {
    .refuse_dots(...)
  }
  ns <- if (is.null(pkgname)) topenv(parent.frame()) else asNamespace(pkgname)
  if (!isNamespace(ns)) {
    r8_fail("register_outside_onload")
  }
  invisible(register_package(ns))
} # /R8::r8register


# %% register_package ----
#' Register the declarations of a loaded package
#'
#' Registers the entries of the package's table and its compiled exports. A
#' failure leaves what R8 held before (`fail_load()`).
#'
#' @param ns Environment: The package's namespace.
#' @param warn Logical: Warn of what the registration changes for other
#'   packages, and for the package's compiled code.
#'
#' @return Integer: The number of declarations registered.
#'
#' @keywords internal
#' @noRd
register_package <- function(ns, warn = TRUE) {
  pkg <- getNamespaceName(ns)
  table <- if (exists(".__r8__", envir = ns, inherits = FALSE)) {
    ns[[".__r8__"]]
  } else {
    NULL
  }
  entries <- if (is.null(table)) list() else table[["entries"]]
  # The records were checked when the package was installed; they register
  # without the per-type check, and check_namespaces() checks every namespace
  # the package owns whole.
  load <- NULL
  done <- FALSE
  on.exit(
    if (!done && !is.null(load)) {
      suspendInterrupts(fail_load(load))
    }
  )
  suspendInterrupts(load <- begin_load(pkg))
  for (ns_name in unique(vapply(entries, function(e) e[["namespace"]], ""))) {
    claim_namespace(ns_name, pkg)
  }
  # Consecutive type records register in one call, before the next entry of
  # another kind, so the declarations replay in their order.
  pending <- list()
  for (e in entries) {
    if (e[["kind"]] %in% c("type", "function")) {
      pending[[length(pending) + 1L]] <- e[["record"]]
      next
    }
    if (identical(e[["kind"]], "trait")) {
      # A file after the generic's may define a function that masks one.
      generics <- unclass(e[["trait"]])[["generics"]]
      for (m in names(generics)) {
        if (inherits(generics[[m]], "r8_generic")) {
          check_base_names(environment(generics[[m]]), m)
        }
      }
    }
    register_records(pending, pkg, check = FALSE)
    pending <- list()
    switch(
      e[["kind"]],
      trait = register_trait(e[["trait"]], e[["namespace"]]),
      impl = register_impl(e),
      s3method = register_s3_method(e)
    )
  }
  register_records(pending, pkg, check = FALSE)
  exports <- register_exports(pkg, entries)
  clear_variants()
  check_namespaces(pkg)
  # Live values and other packages read the types that this version lacks.
  r8_load_reinstate(pkg)
  # A handler may turn a warning into an error, which the load's failure
  # follows.
  if (warn) {
    stale_elsewhere(pkg)
    warn_changed_types(exports[["changed"]], pkg)
  }
  release_s3_methods(load[["withdrawn"]])
  # R takes no S3 method back, so the methods register once nothing is left
  # that refuses the package.
  suspendInterrupts({
    publish_s3_methods()
    done <- TRUE
    end_load(load)
  })
  length(entries) + exports[["n"]]
} # /R8::register_package


# %% load_tables ----
#' R's tables that a package's registration changes
#'
#' `.r8_unload_hooks` is absent, since R removes no hook that `setHook()` adds,
#' and so are the caches, which are emptied (`fail_load()`).
#'
#' @return List of environments.
#'
#' @keywords internal
#' @noRd
load_tables <- function() {
  list(
    .r8_impls,
    .r8_impl_methods,
    .r8_defaults,
    .r8_s3_impls,
    .r8_traits,
    .r8_codecs,
    .r8_compiled_methods,
    .r8_compiled_ptrs
  )
} # /R8::load_tables


# %% begin_load ----
#' Begin a package's registration
#'
#' Copies the bindings of R's tables (`load_tables()`), and begins the load of
#' the binding, which holds the registry and what the registration replaces of
#' the package's compiled code, and withdraws the package's declarations
#' (`r8_load_begin()`), so that the registration is checked against what a fresh
#' session holds. The pointers of the package's earlier compiled methods leave
#' their table uncleared, so that the table holds the pointers that the
#' registration makes. The S3 methods to register start empty. An error brings
#' back what R8 held (`fail_load()`).
#'
#' @param pkg Character: The package.
#'
#' @return List, for `end_load()` or `fail_load()`: `package`; `tables`, the
#'   copies; `ptrs`, the earlier pointers; `methods`, the S3 methods that a
#'   registration around this one holds; `token`, the binding's; and
#'   `withdrawn`, the S3 methods of the impls withdrawn (`withdraw_impls()`).
#'
#' @keywords internal
#' @noRd
begin_load <- function(pkg) {
  load <- list(
    package = pkg,
    tables = lapply(load_tables(), as.list, all.names = TRUE),
    ptrs = .r8_compiled_ptrs[[pkg]],
    methods = .r8_loading[["methods"]]
  )
  begun <- r8_load_begin(pkg)
  load[["token"]] <- begun[["token"]]
  done <- FALSE
  on.exit(
    if (!done) {
      fail_load(load)
    }
  )
  if (!is.null(load[["ptrs"]])) {
    rm(list = pkg, envir = .r8_compiled_ptrs)
  }
  assign("methods", list(), envir = .r8_loading)
  load[["withdrawn"]] <- withdraw_impls(
    pkg,
    begun[["impls"]]
  )
  load[["withdrawn"]] <- c(.r8_code_methods[[pkg]], load[["withdrawn"]])
  done <- TRUE
  load
} # /R8::begin_load


# %% begin_code ----
#' Begin the replacement of a package by the evaluation of its code
#'
#' `pkgload::load_all()` evaluates a package's declarations in a new namespace,
#' where each is checked at once, before `r8register()` runs. The first
#' declaration in such a namespace takes the package's impls out of the
#' registry and of R's tables, and holds its traits and typed functions aside
#' (`r8_load_aside()`), so that a declaration is checked against the package's
#' types and the declarations of the new code. `r8register()` ends the
#' replacement. Nothing changes where another copy of the package is loaded,
#' where R8 holds nothing of the package, and for R8 itself, whose traits the
#' core holds before R8's own `.onLoad()` declares their generics.
#'
#' @param ns Environment: The namespace, whose table is new.
#' @param pkg Character: The package.
#'
#' @return `NULL`, invisibly.
#'
#' @keywords internal
#' @noRd
begin_code <- function(ns, pkg) {
  if (
    !identical(ns, topenv()) &&
      length(r8_package_namespaces(pkg)) > 0L &&
      identical(.getNamespace(pkg), ns)
  ) {
    suspendInterrupts({
      methods <- withdraw_impls(pkg, r8_load_aside(pkg))
      held <- c(.r8_code_methods[[pkg]], methods)
      assign(pkg, held, envir = .r8_code_methods)
    })
  }
  invisible(NULL)
} # /R8::begin_code


# %% withdraw_impls ----
#' Take the impls of a package out of R's tables
#'
#' The impls that the registry withdrew, and the methods of S3 generics without
#' a trait for the types of the package's namespaces, which `implement()`
#' declares in the type's namespace alone.
#'
#' @param pkg Character: The package.
#' @param impls List: `trait_name` and `key` of each impl that the registry
#'   withdrew.
#'
#' @return List: For each S3 method that these impls gave R, a list of the
#'   `name` of its generic, the generic's `package`, the `position` it serves,
#'   and the impl's `provider`.
#'
#' @keywords internal
#' @noRd
withdraw_impls <- function(pkg, impls) {
  trait_names <- impls[["trait_name"]]
  keys <- impls[["key"]]
  methods <- list()
  for (i in seq_along(keys)) {
    generics <- unclass(.r8_traits[[trait_names[[i]]]])[["generics"]]
    for (m in names(generics)) {
      if (!inherits(generics[[m]], "r8_generic")) {
        methods[[length(methods) + 1L]] <- list(
          name = m,
          package = s3_generic_info(generics[[m]])[["package"]],
          position = r8_key_positions(keys[[i]])[[1L]],
          provider = c(trait_names[[i]], m, keys[[i]])
        )
      }
    }
  }
  s3 <- names(.r8_s3_impls)
  s3 <- s3[
    sub("::.*", "", sub(".*[|]", "", s3)) %in% r8_package_namespaces(pkg)
  ]
  for (n in s3) {
    provider <- attr(.r8_s3_impls[[n]], "r8_provider")
    methods[[length(methods) + 1L]] <- list(
      name = provider[[2L]],
      package = sub("::.*", "", provider[[1L]]),
      position = provider[[3L]],
      provider = provider
    )
  }
  rm(list = s3, envir = .r8_s3_impls)
  rm(list = intersect(keys, names(.r8_impls)), envir = .r8_impls)
  rm(list = intersect(keys, names(.r8_impl_methods)), envir = .r8_impl_methods)
  clear_dispatch()
  methods
} # /R8::withdraw_impls


# %% release_s3_methods ----
#' Give up the S3 methods that a package's new version lacks
#'
#' R takes no S3 method back. A method of an impl withdrawn that the
#' registration does not hold, and that R still has from that impl, is
#' replaced: by the method of another impl of the trait on the class's name, as
#' `omitted_method()` gives it, and otherwise by one that continues to the
#' next method, as a call does in a session without the impl. The methods of a
#' generic whose package is unloaded left with it.
#'
#' @param methods List: What `withdraw_impls()` returned.
#'
#' @return `NULL`, invisibly.
#'
#' @keywords internal
#' @noRd
release_s3_methods <- function(methods) {
  held <- lapply(.r8_loading[["methods"]], function(h) c(h[[1L]], h[[2L]]))
  for (m in methods) {
    class <- m[["position"]]
    if (is_host_key(class)) {
      class <- host_key_class(class)
    }
    package <- m[["package"]] %||% ""
    again <- list(c(m[["name"]], class)) %in% held
    if (again || !nzchar(package) || !isNamespaceLoaded(package)) {
      next
    }
    ns <- asNamespace(package)
    now <- utils::getS3method(m[["name"]], class, optional = TRUE, envir = ns)
    now <- attr(now, "r8_provider")
    # A default implementation of the trait has no key.
    own <- m[["provider"]]
    if (!identical(now, own) && !identical(now, c(own[1:2], ""))) {
      next
    }
    t <- unclass(.r8_traits[[own[[1L]]]])
    generic <- t[["generics"]][[m[["name"]]]]
    if (
      !is.null(generic) &&
        !inherits(generic, "r8_generic") &&
        m[["position"]] %in%
          c(
            r8_impl_types(own[[1L]], m[["name"]], TRUE),
            r8_impl_types(own[[1L]], m[["name"]], FALSE)
          )
    ) {
      fn <- omitted_method(t, m[["name"]], m[["position"]])
      register_class_method(t, m[["name"]], m[["position"]], fn)
    } else {
      fn <- next_method
      attr(fn, "r8_provider") <- c(own[1:2], "")
      register_class_s3(m[["name"]], class, fn, envir = ns)
    }
  }
  invisible(NULL)
} # /R8::release_s3_methods


# %% next_method ----
#' An S3 method that continues to the next one
#'
#' @param x The object.
#' @param ... The arguments of the generic.
#'
#' @return What the next method gives.
#'
#' @keywords internal
#' @noRd
next_method <- function(x, ...) {
  NextMethod()
} # /R8::next_method


# %% register_class_s3 ----
#' Register an S3 method with R, or hold it until the package has registered
#'
#' @param name Character: The generic's name.
#' @param class Character: The class.
#' @param fn Function: The method.
#' @param envir Environment: Where the generic's name is found.
#'
#' @return `NULL`, invisibly.
#'
#' @keywords internal
#' @noRd
register_class_s3 <- function(name, class, fn, envir) {
  held <- .r8_loading[["methods"]]
  if (is.null(held)) {
    registerS3method(name, class, fn, envir = envir)
  } else {
    # R's error of a generic that the environment lacks, before the end.
    get(name, envir = envir)
    held[[length(held) + 1L]] <- list(name, class, fn, envir)
    assign("methods", held, envir = .r8_loading)
  }
  invisible(NULL)
} # /R8::register_class_s3


# %% publish_s3_methods ----
#' Register with R the S3 methods that a package's registration holds
#'
#' @return `NULL`, invisibly.
#'
#' @keywords internal
#' @noRd
publish_s3_methods <- function() {
  for (m in .r8_loading[["methods"]]) {
    do.call(registerS3method, m, quote = TRUE)
  }
  invisible(NULL)
} # /R8::publish_s3_methods


# %% end_load ----
#' End a package's registration that succeeded
#'
#' Clears the pointers of the package's earlier compiled methods, unless
#' another registration of the package is open, which may bring them back.
#'
#' @param load List: What `begin_load()` returned.
#'
#' @return `NULL`, invisibly.
#'
#' @keywords internal
#' @noRd
end_load <- function(load) {
  assign("methods", load[["methods"]], envir = .r8_loading)
  if (unwrap(r8_load_end(load[["token"]]))) {
    r8_clear_external_ptrs(as.list(load[["ptrs"]]))
  }
  assign(load[["package"]], NULL, envir = .r8_code_methods)
  invisible(NULL)
} # /R8::end_load


# %% fail_load ----
#' End a package's registration that failed
#'
#' Brings back the registry, R's tables, and the compiled functions, codecs,
#' and bodies of the package's earlier registration, and clears the pointers
#' that the registration made, so that a closure kept from it raises an error.
#' The packages that registered while it ran, such as one that it loaded, are
#' registered again, since the registry returns to the state before them.
#'
#' @param load List: What `begin_load()` returned.
#'
#' @return `NULL`, invisibly.
#'
#' @keywords internal
#' @noRd
fail_load <- function(load) {
  assign("methods", load[["methods"]], envir = .r8_loading)
  ended <- unwrap(r8_load_fail(load[["token"]]))
  for (p in c(load[["package"]], ended)) {
    r8_clear_external_ptrs(as.list(.r8_compiled_ptrs[[p]]))
  }
  tables <- load_tables()
  for (i in seq_along(tables)) {
    rm(list = ls(tables[[i]], all.names = TRUE), envir = tables[[i]])
    held <- load[["tables"]][[i]]
    # list2env() refuses a list without names, as an empty table's copy is.
    if (length(held) > 0L) {
      list2env(held, envir = tables[[i]])
    }
  }
  clear_variants()
  clear_dispatch()
  register_again(ended)
} # /R8::fail_load


# %% register_again ----
#' Register packages again, in order
#'
#' @param packages Character: The packages; one whose own load failed after it
#'   registered is not loaded, and stays unregistered.
#'
#' @return `NULL`, invisibly.
#'
#' @keywords internal
#' @noRd
register_again <- function(packages) {
  if (length(packages) == 0L) {
    return(invisible(NULL))
  }
  # An error of the first package leaves the others registered.
  on.exit(register_again(packages[-1L]))
  if (isNamespaceLoaded(packages[[1L]])) {
    register_package(asNamespace(packages[[1L]]), warn = FALSE)
  }
  invisible(NULL)
} # /R8::register_again


# %% check_namespaces ----
#' Check the namespaces a package owns, whole
#'
#' Each declaration is checked alone when it is registered; the check of a
#' whole namespace, once per load, reports what those checks cannot see,
#' such as a rule that reads a field of a type declared again without that
#' field.
#'
#' @param pkg Character: The package.
#'
#' @return `NULL`, invisibly.
#'
#' @keywords internal
#' @noRd
check_namespaces <- function(pkg) {
  # The namespaces of the packages `pkg` imports, against whose impls an
  # ambiguity is the package's.
  imported <- if (isNamespaceLoaded(pkg)) names(getNamespaceImports(pkg))
  imports <- unique(unlist(lapply(
    setdiff(imported, c("base", pkg)),
    r8_package_namespaces
  )))
  unwrap(r8_check_namespaces(
    pkg,
    r8_package_namespaces(pkg),
    as.character(imports)
  ))
  invisible(NULL)
} # /R8::check_namespaces


# %% stale_elsewhere ----
#' Warn of the structs of other packages that a package's load leaves stale
#'
#' A struct of another package that extends a type of `pkg` and disagrees
#' with its new declaration stays stale until its own package is loaded
#' again.
#'
#' @param pkg Character: The package.
#'
#' @return `NULL`, invisibly.
#'
#' @keywords internal
#' @noRd
stale_elsewhere <- function(pkg) {
  own <- r8_package_namespaces(pkg)
  if (length(own) == 0L) {
    return(invisible(NULL))
  }
  stale <- r8_stale_types(own)
  if (length(stale) > 0L) {
    r8_warn(
      "warn_package_leaves_stale",
      pkg = pkg,
      stale = stale,
      owners = unname(vapply(sub("::.*$", "", stale), r8_namespace_owner, ""))
    )
  }
  invisible(NULL)
} # /R8::stale_elsewhere


# %% register_exports ----
#' Register a package's compiled exports
#'
#' Fetches the function the package registered with
#' `R_RegisterCCallable(pkg, "r8_exports", fn)`, when it registered one, and
#' registers the `R8Exports` table it returns (`R8.h`): the codecs of
#' Rust-stored types, checked against the package's R declarations, and the
#' impl functions, whose entries make the impl declarations and each of which
#' becomes the R method of its trait for its type.
#'
#' @param pkg Character: The package.
#' @param entries List: The package's recorded declarations.
#'
#' @return The number of impl functions registered.
#'
#' @keywords internal
#' @noRd
register_exports <- function(pkg, entries = list()) {
  rust_stored <- unlist(lapply(entries, function(e) {
    if (identical(e[["kind"]], "type") && isTRUE(e[["rust_stored"]])) {
      e[["name"]]
    }
  }))
  functions <- Filter(function(e) identical(e[["kind"]], "function"), entries)
  in_rust <- as.character(unlist(lapply(functions, function(e) {
    if (isTRUE(e[["rust"]])) e[["name"]]
  })))
  in_r <- as.character(unlist(lapply(functions, function(e) {
    if (!isTRUE(e[["rust"]])) e[["name"]]
  })))
  # The bodies of an earlier registration go before the checks, so that a
  # package without exports keeps none; the open load holds them until it ends,
  # and brings them back when it fails.
  r8_clear_functions(pkg)
  # R_GetCCallable() raises an error for a package that registered no
  # exports, and gives a package's exports after the package unloads, also to a
  # version of it without compiled code.
  info <- asNamespace(pkg)[[".__NAMESPACE__."]]
  ptr <- if (length(info[["DLLs"]]) > 0L) {
    tryCatch(
      .Call(.r8_native[["exports"]], pkg),
      error = function(e) NULL
    )
  }
  if (is.null(ptr)) {
    check_exports(pkg, NULL, "", rust_stored)
    check_functions(pkg, NULL, "", in_rust, in_r)
    return(list(n = 0L))
  }
  namespace <- declaring_namespace(asNamespace(pkg))
  claim_namespace(namespace, pkg)
  check_exports(pkg, ptr, namespace, rust_stored)
  for (name in r8_exports_traits(ptr)) {
    check_trait_registered(name, pkg)
  }
  check_signatures(ptr, pkg)
  check_functions(pkg, ptr, namespace, in_rust, in_r)
  fns <- unwrap(r8_register_exports(ptr, pkg, namespace))
  assign(
    pkg,
    data.frame(
      trait_name = as.character(fns[["trait_name"]]),
      key = as.character(fns[["key"]]),
      method = as.character(fns[["method"]])
    ),
    envir = .r8_compiled_methods
  )
  for (n in ls(.r8_codecs)) {
    if (identical(.r8_codecs[[n]], pkg)) {
      rm(list = n, envir = .r8_codecs)
    }
  }
  for (n in fns[["codecs"]]) {
    assign(n, pkg, envir = .r8_codecs)
  }
  clear_dispatch()
  r8_register_functions(ptr, pkg, namespace)
  if (is.null(.r8_unload_hooks[[pkg]])) {
    setHook(
      packageEvent(pkg, "onUnload"),
      function(...) clear_compiled_functions(pkg)
    )
    assign(pkg, TRUE, envir = .r8_unload_hooks)
  }
  # The exports give one row for each function, and an impl is installed whole.
  for (key in unique(fns[["key"]])) {
    rows <- which(fns[["key"]] == key)
    trait_name <- fns[["trait_name"]][[rows[[1L]]]]
    methods <- fns[["method"]][rows]
    impl <- lapply(methods, compiled_method, trait_name, key, pkg)
    names(impl) <- methods
    if (identical(trait_name, "R8::From")) {
      put_impl("R8::From", key, impl)
    } else {
      install_impl(
        unclass(.r8_traits[[trait_name]]),
        key,
        key_text(key),
        impl
      )
    }
  }
  list(n = length(fns[["method"]]), changed = fns[["changed"]])
} # /R8::register_exports


# %% warn_changed_types ----
#' Warn of types that a package's compiled code may not read
#'
#' The compiled code of a package reads the fields of a value of another
#' package's type when the registered declaration of the type refines the one
#' that the code was compiled against. A read that R8 refuses is an error; the
#' warning names what differs when the package loads.
#'
#' @param changed List: `type_name` and `message` of each difference.
#' @param pkg Character: The package.
#'
#' @return `NULL`, invisibly.
#'
#' @keywords internal
#' @noRd
warn_changed_types <- function(changed, pkg) {
  types <- unique(changed[["type_name"]])
  if (length(types) == 0L) {
    return(invisible(NULL))
  }
  of <- match(changed[["type_name"]], types)
  owners <- unname(vapply(
    sub("::.*$", "", types),
    r8_namespace_owner,
    character(1L)
  ))
  version <- function(p) as.character(getNamespaceVersion(p))
  r8_warn(
    "warn_compiled_against",
    pkg = pkg,
    version = version(pkg),
    types = types,
    owners = owners,
    owner_versions = vapply(
      owners,
      function(o) if (nzchar(o)) version(o) else "",
      character(1L),
      USE.NAMES = FALSE
    ),
    changes = changed[["message"]][order(of)],
    change_counts = tabulate(of, length(types))
  )
} # /R8::warn_changed_types


# %% check_signatures ----
#' Check the signatures of a package's compiled impls
#'
#' The core compares each impl's signature with its trait's declaration and
#' writes the parameters that each method's signature states as an R
#' declaration (`r8_impl_signatures_refused()`).
#'
#' @param ptr The external pointer of the package's exports.
#' @param pkg Character: The package.
#'
#' @return `NULL`, invisibly; signals `r8_declaration_error` listing each
#'   difference, with the R declaration that a method's signature states.
#'
#' @keywords internal
#' @noRd
check_signatures <- function(ptr, pkg) {
  unwrap(r8_impl_signatures_refused(ptr, pkg))
  invisible(NULL)
} # /R8::check_signatures


# %% check_trait_registered ----
#' Check that a trait that a package implements is registered
#'
#' A package that names another package's trait as `pkg::Trait` and imports
#' nothing from that package evaluates the name when it is installed, and
#' loads without the other package. R gives the packages that declare the
#' trait's namespace, and the core decides which one the message names.
#'
#' @param name Character: The trait's qualified name.
#' @param pkg Character: The package that implements it.
#'
#' @return `NULL`, invisibly; signals `r8_declaration_error` for a trait that
#'   is not registered, with the import that loads the package that declares
#'   it.
#'
#' @keywords internal
#' @noRd
check_trait_registered <- function(name, pkg) {
  if (!is.null(.r8_traits[[name]])) {
    return(invisible(NULL))
  }
  namespace <- sub("::.*$", "", name)
  owner <- r8_namespace_owner(namespace)
  providers <- as.character(r8_namespace_providers()[[namespace]])
  short <- sub("^.*::", "", name)
  r8_fail(
    "impl_trait_unregistered",
    pkg = pkg,
    name = name,
    owner = owner,
    version = if (nzchar(owner)) as.character(utils::packageVersion(owner)),
    providers = providers,
    exporting = Filter(function(p) file_exports_name(p, short), providers)
  )
} # /R8::check_trait_registered


# %% file_exports_name ----
#' Whether the NAMESPACE file of a package exports a name by name
#'
#' Reads the NAMESPACE file, so the package stays unloaded; `exports_name()`
#' loads the namespace.
#'
#' @param pkg Character: An installed package, which is not loaded.
#' @param name Character: The name.
#'
#' @return Logical: `TRUE` when the package's NAMESPACE file lists `name` in
#'   an `export()` directive.
#'
#' @keywords internal
#' @noRd
file_exports_name <- function(pkg, name) {
  exports <- tryCatch(
    parseNamespaceFile(pkg, dirname(system.file(package = pkg)))[["exports"]],
    error = function(e) character()
  )
  name %in% exports
} # /R8::file_exports_name


# %% clear_compiled_functions ----
#' Clear the pointers to a package's compiled functions
#'
#' A closure that still holds one after the package's library unloads raises
#' an error when called, and so does a function whose body is in Rust.
#'
#' @param pkg Character: The package.
#'
#' @return `NULL`, invisibly.
#'
#' @keywords internal
#' @noRd
clear_compiled_functions <- function(pkg) {
  clear_dispatch()
  r8_clear_functions(pkg)
  ptrs <- .r8_compiled_ptrs[[pkg]]
  if (!is.null(ptrs)) {
    r8_clear_external_ptrs(ptrs)
    rm(list = pkg, envir = .r8_compiled_ptrs)
  }
  invisible(NULL)
} # /R8::clear_compiled_functions


# %% check_functions ----
#' Check a package's functions with a body in Rust against its compiled exports
#'
#' A function whose body is `rust()` has a Rust function of its name in the
#' package's exports, a Rust function of the exports is the body of a function
#' whose body is `rust()`, and the Rust function's signature is the
#' declaration's; the core decides each difference
#' (`exports::function_differences()`).
#'
#' @param pkg Character: The package.
#' @param ptr The external pointer of the package's exports, or `NULL` for a
#'   package without exports.
#' @param ns Character: The package's namespace.
#' @param in_rust,in_r Character: The qualified names of the package's
#'   functions whose body is `rust()`, and of those whose body is R code.
#'
#' @return `NULL`, invisibly; signals `r8_declaration_error` listing each
#'   difference, with the Rust signature of each declaration.
#'
#' @keywords internal
#' @noRd
check_functions <- function(pkg, ptr, ns, in_rust, in_r) {
  unwrap(r8_functions_refused(ptr, ns, pkg, in_rust, in_r))
  invisible(NULL)
} # /R8::check_functions


# %% check_exports ----
#' Check a package's compiled exports against its R declarations
#'
#' The core compares the declarations and decides each difference
#' (`exports::compare_declarations()`, `exports::declarations_refused()`).
#'
#' @param pkg Character: The package.
#' @param ptr The external pointer of the package's exports, or `NULL` for a
#'   package without exports.
#' @param ns Character: The package's namespace.
#' @param rust_stored Character: The qualified names the package declares with
#'   `storage = "rust"`.
#'
#' @return `NULL`, invisibly; signals `r8_declaration_error` listing each
#'   difference.
#'
#' @keywords internal
#' @noRd
check_exports <- function(pkg, ptr, ns, rust_stored) {
  unwrap(r8_exports_refused(ptr, ns, pkg, as.character(rust_stored)))
  invisible(NULL)
} # /R8::check_exports


# %% compiled_method ----
#' The R method of an impl function
#'
#' A function with the formals of the trait's method that passes its
#' arguments, in the declared order, to the impl function.
#'
#' @param method Character: The method.
#' @param trait_name,key Character: The impl's trait and the text of its key.
#' @param pkg Character: The package whose exports hold the function.
#'
#' @return Function.
#'
#' @keywords internal
#' @noRd
compiled_method <- function(method, trait_name, key, pkg) {
  trait <- .r8_traits[[trait_name]]
  if (is.null(trait)) {
    r8_fail(
      "compiled_impl_trait_unregistered",
      trait_name = trait_name
    )
  }
  t <- unclass(trait)
  decl <- Filter(
    function(m) identical(m[["name"]], method),
    trait_ir(t)[["methods"]]
  )
  params <- method_formal_names(decl[[1L]])
  args <- lapply(params, function(p) {
    if (identical(p, "...")) quote(list(...)) else as.name(p)
  })
  formals <- stats::setNames(
    rep(list(quote(expr = )), length(params)),
    params
  )
  # The function is looked up once, here; its pointer, which the body holds,
  # is cleared when the package registers again or unloads.
  ptr <- r8_impl_fn(key, method, pkg)
  .r8_compiled_ptrs[[pkg]] <- c(.r8_compiled_ptrs[[pkg]], list(ptr))
  fn <- as.function(
    c(
      formals,
      call(
        ".Call",
        quote(.r8_c_invoke),
        ptr,
        as.call(c(as.name("list"), args))
      )
    ),
    envir = asNamespace("R8")
  )
  # A compiled impl of `format_line` returns `NULL` for Rust's `None`, which
  # takes the core's line (`line_method()`, `impl_line()`).
  attr(fn, "r8_compiled") <- TRUE
  fn
} # /R8::compiled_method
