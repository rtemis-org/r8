# test-301-package.R
# ::R8::
# 2026- EDG rtemis.org

# Packages that declare R8 types: they register when they load.
#
# A package declares its types when it is installed, and registers them in
# each session that loads it. These tests check a package that loads, one
# that implements the trait of a package that it has to load first, one that
# is refused, and one that a developer loads again and again.

scenario(
  "B1",
  "a package loads the package whose trait it implements",
  situation = "Package pb implements a trait of package pa, and imports from it. A user loads pb in a session that has not loaded pa.",
  risk = "R registers the methods of pb before the trait exists, or pb fails with an error about a package that the user did not mention.",
  result = "pa loads first, by the import. A package that names pa with :: and imports nothing from it is refused, with the line to add to its NAMESPACE.",
  how = "installed",
  code = {
    lib <- install_test_packages()
    out <- run_r(
      lib,
      c(
        "suppressPackageStartupMessages(library(r8pkgB))",
        "cat('loaded', 'r8pkgA' %in% loadedNamespaces(), round(r8pkgA::area(Circle(r = 1)), 4), '\\n')",
        "cat('type', identical(R8::r8schema(Circle(r = 1)), Circle), '\\n')"
      )
    )
    # The type object of an installed package is a binding of its namespace.
    expect_true("type TRUE " %in% out, info = paste(out, collapse = "\n"))
    expect_true(
      "loaded TRUE 3.1416 " %in% out,
      info = paste(out, collapse = "\n")
    )
    # Without the import, the error names it, for an impl in R and a compiled
    # one; the generic's name is the name its package exports.
    refused <- function(pkg, libs, code = character()) {
      out <- run_r(
        c(without_imports(lib, pkg), libs),
        c(
          code,
          sprintf(
            "m <- tryCatch(loadNamespace('%s'), error = function(e) conditionMessage(e))",
            pkg
          ),
          "cat('message', gsub('\\n', ' ', m), '\\n')"
        )
      )
      sub("^message ", "", grep("^message", out, value = TRUE))
    }
    expect_match(
      refused("r8pkgB", lib),
      paste0(
        "Package 'r8pkgB' implements `pkga::Area`, which is not registered: ",
        "package 'r8pkgA' declares the namespace `pkga` and is not loaded. ",
        "Import from it in NAMESPACE, so that it loads first: ",
        "importFrom(r8pkgA, Area)."
      ),
      fixed = TRUE
    )
    expect_match(
      refused("r8pkgS", lib),
      paste0(
        "Package 'r8pkgS' implements `pkgr::shifted`, which is not registered: ",
        "package 'r8pkgR' declares the namespace `pkgr` and is not loaded. ",
        "Import from it in NAMESPACE, so that it loads first: ",
        "importFrom(r8pkgR, shifted)."
      ),
      fixed = TRUE
    )
    # A refused package leaves the registry as it was, and loads once the other
    # package is.
    out <- run_r(
      c(without_imports(lib, "r8pkgS"), lib),
      c(
        "try(loadNamespace('r8pkgS'), silent = TRUE)",
        "cat('left', R8:::r8_is_registered('pkgs::Tile'), '\\n')",
        "loadNamespace('r8pkgR'); loadNamespace('r8pkgS')",
        "cat('then', class(r8pkgR::shifted(r8pkgS::Tile(lo = 1, number = 1L), 1))[1], '\\n')"
      )
    )
    info <- paste(out, collapse = "\n")
    expect_true("left FALSE " %in% out, info = info)
    expect_true("then pkgs::Tile " %in% out, info = info)
  }
)

scenario(
  "B2",
  "a package registers its types when it loads",
  situation = "A package declares structs, enums, traits, and methods. A user loads it, builds values, saves them, and reads them in a session that has not loaded the package.",
  risk = "The types of the session disagree with those of the package, or a saved value loses what it is.",
  result = "Loading the package registers its types and methods once. A saved value read without the package keeps its data, and is a full value again when the package loads.",
  how = "installed",
  code = {
    lib <- install_test_packages()
    rds <- tempfile(fileext = ".rds")
    out <- run_r(
      lib,
      c(
        "suppressPackageStartupMessages({library(r8pkgA); library(r8pkgB)})",
        "x <- Rect(w = 3, h = 2)",
        "cat('area', area(x), '\\n')",
        "cat('circle', round(area(Circle(r = 1)), 4), '\\n')",
        "cat('class', class(x)[1], '\\n')",
        "r <- tryCatch(Rect(w = 1, h = 2), error = function(e) conditionMessage(e))",
        "cat('rule', grepl('WIDE', r), '\\n')",
        "y <- R8::r8from_json(Rect, R8::r8to_json(x))",
        "cat('roundtrip', identical(x, y), '\\n')",
        sprintf("saveRDS(x, %s)", deparse(rds)),
        "cat('hash', R8::r8hash(x), '\\n')"
      )
    )
    expect_true("area 6 " %in% out, info = paste(out, collapse = "\n"))
    expect_true("circle 3.1416 " %in% out, info = paste(out, collapse = "\n"))
    expect_true(
      "class pkga::Rect " %in% out,
      info = paste(out, collapse = "\n")
    )
    expect_true("rule TRUE " %in% out, info = paste(out, collapse = "\n"))
    expect_true("roundtrip TRUE " %in% out, info = paste(out, collapse = "\n"))
    hash <- sub("^hash ", "", grep("^hash ", out, value = TRUE))
    # A value read in a session without the packages is a classed list.
    out2 <- run_r(
      lib,
      c(
        sprintf("x <- readRDS(%s)", deparse(rds)),
        "cat('fields', paste(names(unclass(x)), collapse = ','), '\\n')"
      )
    )
    expect_true(
      "fields w,h,orientation " %in% out2,
      info = paste(out2, collapse = "\n")
    )
    # Read again with the packages loaded, it is the same value.
    out3 <- run_r(
      lib,
      c(
        "suppressPackageStartupMessages(library(r8pkgA))",
        sprintf("x <- readRDS(%s)", deparse(rds)),
        "cat('hash', R8::r8hash(x), '\\n')",
        "cat('area', area(x), '\\n')"
      )
    )
    expect_true(
      paste0("hash ", hash) %in% out3,
      info = paste(out3, collapse = "\n")
    )
    expect_true("area 6 " %in% out3, info = paste(out3, collapse = "\n"))
  }
)

scenario(
  "B3",
  "a developer loads a package again and again",
  situation = "A developer changes a package and runs load_all() after each change.",
  risk = "Each load adds a second copy of every type and method, or is refused as a duplicate.",
  result = "Each load replaces the declarations of the one before.",
  how = "installed",
  code = {
    skip_if_not_installed("pkgload")
    lib <- tempfile("r8lib")
    dir.create(lib)
    path <- normalizePath(test_path("packages", "r8pkgA"))
    out <- run_r(
      lib,
      c(
        sprintf("pkgload::load_all(%s, quiet = TRUE)", deparse(path)),
        sprintf("pkgload::load_all(%s, quiet = TRUE)", deparse(path)),
        "x <- Rect(w = 3, h = 2)",
        "cat('area', area(x), '\\n')",
        "cat('json', nchar(R8::r8to_json(x)) > 0, '\\n')"
      )
    )
    info <- paste(out, collapse = "\n")
    expect_true("area 6 " %in% out, info = info)
    expect_true("json TRUE " %in% out, info = info)
  }
)

scenario(
  "B13",
  "a developer changes what a package declares between two loads",
  situation = "A developer moves a tag value to another type, requires a field, renames a trait and a type, or leaves out a child of a changed struct, and runs load_all() again. The session also holds pb, which implements a trait of pa, and a trait of its own for a type of pa. One of the loads fails midway. The new code begins with a struct, a typed function, or a trait.",
  risk = "R8 refuses the new code for what the earlier code declared, until R restarts, or keeps the methods that the new code lacks.",
  result = "Each load gives what a fresh session gives, for pa and for pb. After a load that failed midway, the values and the methods of pb still answer, and the next load works.",
  how = "installed",
  code = {
    skip_unless_packages()
    skip_if_not_installed("pkgload")
    struct <- function(name, fields = "x = R8::type_double()", more = "") {
      form <- "%s <- R8::new_struct('%s', fields = list(%s)%s)"
      sprintf(form, name, name, fields, more)
    }
    trait <- function(name, method, more = "") {
      form <- "%s <- R8::new_trait('%s', methods = list(%s = R8::trait_method(R8::params(x)))%s)"
      sprintf(form, name, name, method, more)
    }
    impl <- function(name, type, method, text, more = "") {
      form <- "R8::impl(%s, target = %s, methods = list(%s = function(x) '%s')%s)"
      sprintf(form, name, type, method, text, more)
    }
    tagged <- ", tag_value = 'a'"
    base <- c(
      struct("Point"),
      struct("Wide", "x = R8::type_double(), w = R8::type_double()"),
      trait("Shown", "shown"),
      impl("Shown", "Wide", "shown", "pa"),
      "size <- R8::generic('size', R8::params(x))",
      "R8::implement(size, Wide) <- function(x) 'pa'"
    )
    source <- function(code) {
      exports <- sub(" <- .*", "", grep("^[A-Za-z]+ <- ", code, value = TRUE))
      write_package(tempfile("src"), "pa", code, exports)
    }
    algo <- trait("Algo", "run", ", tag = 'algorithm'")
    first <- source(c(
      base,
      struct("Child", "y = R8::type_double()", ", extends = Point"),
      struct("Early"),
      algo,
      impl("Algo", "Point", "run", "one", tagged),
      trait("Sized", "area"),
      impl("Sized", "Point", "area", "one"),
      trait("Old", "describe"),
      impl("Old", "Point", "describe", "one"),
      trait("Turned", "rev"),
      impl("Turned", "Point", "rev", "one"),
      # Its trait is `with_wide`, the name of a generic of the new code.
      "`wide<-` <- R8::generic('wide<-', R8::params(x, value))"
    ))
    changed <- c(
      struct("Point", "x = R8::type_double(), z = R8::type_double()"),
      base[-1L],
      struct("Late"),
      algo,
      impl("Algo", "Wide", "run", "two", tagged),
      trait("Sized", "area", ", required_fields = list(w = R8::type_double())"),
      impl("Sized", "Wide", "area", "two"),
      trait("New", "describe"),
      impl("New", "Wide", "describe", "two"),
      trait("Turned", "rev"),
      "with_wide <- R8::generic('with_wide', R8::params(x))",
      "R8::implement(with_wide, Wide) <- function(x) 'two'"
    )
    # What the new code declares before its first struct, and after it a line
    # that fails where that struct set the earlier declaration aside.
    leads <- list(
      struct = character(),
      `function` = c(
        "Led <- R8::new_function('Led', function(x = R8::arg(R8::type_double())) 'led')",
        "invisible(R8:::r8_function_record('pa::Led'))"
      ),
      trait = c(
        trait("Led", "led"),
        "invisible(R8:::r8_trait_record('pa::Led'))"
      )
    )
    lib <- install_version(first)
    pb <- install_version(
      write_package(
        tempfile("src"),
        "pb",
        c(
          struct("Own"),
          impl("pa::Shown", "Own", "shown", "pb"),
          trait("Ours", "ours"),
          impl("Ours", "pa::Wide", "ours", "pb")
        ),
        c("Own", "Ours"),
        imports = "pa"
      ),
      lib
    )
    load <- function(label, path) {
      sprintf(
        "say('%s', tryCatch({pkgload::load_all(%s, quiet = TRUE); 'loaded'}, error = function(e) paste('failed', conditionMessage(e))))",
        label,
        deparse(path)
      )
    }
    calls <- c(
      "p <- pa::Point(x = 2, z = 3)",
      "w <- pa::Wide(x = 2, w = 3)",
      "say('two', c(pa::Algo@run(w), pa::Sized@area(w), pa::New@describe(w)))",
      "say('run', pa::Algo@run(p))",
      "say('rev', rev(p))",
      "say('late', pa::Late(x = 1))",
      "say('shown', c(pa::Shown@shown(w), pa::Shown@shown(pb::Own(x = 1))))",
      "say('ours', pb::Ours@ours(w))",
      "say('size', pa::size(w))",
      "say('with', pa:::with_wide(w))"
    )
    libs <- c(pb, lib)
    for (lead in leads) {
      code <- c(
        lead[1L][length(lead) > 0L],
        changed[1L],
        lead[-1L],
        changed[-1L]
      )
      second <- source(code)
      broken <- source(c(code, "stop('midway')"))
      fresh <- said(
        libs,
        c(load("load", second), "invisible(loadNamespace('pb'))", calls)
      )
      expect_said(
        fresh,
        load = "^loaded$",
        two = "^two two two *$",
        with = "^two$",
        shown = "^pa pb *$",
        ours = "^pb$"
      )
      out <- said(
        libs,
        c(
          load("first", first),
          "invisible(loadNamespace('pb'))",
          "q <- pa::Point(x = 1)",
          "v <- pa::Wide(x = 1, w = 1)",
          "say('one', rev(q))",
          load("broken", broken),
          "Mine <- R8::new_struct('Mine', fields = list(x = R8::type_double()))",
          "say('midway', q)",
          "say('midway ours', pb::Ours@ours(v))",
          load("load", second),
          calls,
          "say('mine', Mine(x = 1))",
          "say('old', q)"
        )
      )
      expect_identical(out[names(fresh)], fresh[names(fresh)])
      expect_said(
        out,
        one = "^one$",
        broken = "^failed .*midway",
        midway = "Point",
        `midway ours` = "^pb$",
        mine = "Mine",
        old = "Point"
      )
    }
  }
)

scenario(
  "B4",
  "a package that masks a function of R is refused",
  situation = "A package defines a function named as one of R that its generics call, such as `.Call`.",
  risk = "The generics of the package call its function, and fail far from the cause.",
  result = "The package is refused when it loads, with the name of the function.",
  how = "installed",
  code = {
    dir <- tempfile("r8mask")
    dir.create(dir)
    file.copy(test_path("packages", "r8pkgA"), dir, recursive = TRUE)
    # A file after the generics'.
    writeLines(
      ".Call <- function(...) stop(\"masked\")",
      file.path(dir, "r8pkgA", "R", "zzzz.R")
    )
    lib <- file.path(dir, "library")
    dir.create(lib)
    out <- suppressWarnings(system2(
      file.path(R.home("bin"), "R"),
      c("CMD", "INSTALL", paste0("--library=", lib), file.path(dir, "r8pkgA")),
      stdout = TRUE,
      stderr = TRUE
    ))
    expect_true(
      any(grepl("base_masked", out, fixed = TRUE)),
      info = paste(out, collapse = "\n")
    )
  }
)

scenario(
  "B5",
  "a package that fails to load leaves the session as it was",
  situation = "A package declares a type, and then a method for a generic that does not exist. A user tries to load it, installs a corrected version, and loads that.",
  risk = "The types of the failed load stay registered, and the corrected package is refused, or meets the types of the first.",
  result = "The first load is an error and registers nothing. The corrected package loads.",
  how = "installed",
  code = {
    type <- "Point <- R8::new_struct('Point', fields = list(%s = R8::type_double()))"
    good <- install_version(write_package(
      tempfile("src"),
      "pa",
      sprintf(type, "y"),
      "Point"
    ))
    bad <- tempfile("lib")
    path <- write_package(
      tempfile("src"),
      "pa",
      c(
        sprintf(type, "x"),
        ".onLoad <- function(libname, pkgname) { R8::r8register(); stop('the load fails') }",
        "invisible(NULL)"
      ),
      "Point"
    )
    # The last definition of .onLoad() is the one that the package has.
    code <- readLines(file.path(path, "R", "types.R"))
    writeLines(
      code[-length(code)],
      file.path(path, "R", "types.R")
    )
    dir.create(bad)
    suppressWarnings(system2(
      file.path(R.home("bin"), "R"),
      c(
        "CMD",
        "INSTALL",
        "--no-docs",
        "--no-test-load",
        paste0("--library=", bad),
        path
      ),
      stdout = FALSE,
      stderr = FALSE
    ))
    out <- said(
      character(),
      c(
        sprintf("say('first', library(pa, lib.loc = %s))", deparse(bad)),
        "say('loaded', 'pa' %in% loadedNamespaces())",
        sprintf(
          "say('second', { library(pa, lib.loc = %s); names(Point(y = 1)) })",
          deparse(good)
        )
      )
    )
    expect_said(
      out,
      first = "^error: .*the load fails",
      loaded = "^FALSE$",
      second = "^y$"
    )
  }
)

scenario(
  "B16",
  "a package that does not register its types is told how to",
  situation = "The author of a package declares a type, builds a value of it in the package, and forgets to call r8register(). A user loads the package.",
  risk = "The error tells the user to load the package, which is loaded.",
  result = "The error names the package and the call that its .onLoad() lacks, for the value that the package holds and for a new one.",
  how = "installed",
  code = {
    path <- write_package(
      tempfile("src"),
      "pa",
      c(
        "Point <- R8::new_struct('Point', fields = list(x = R8::type_double()))",
        "origin <- Point(x = 0)",
        "Shape <- R8::new_enum('Shape', variants = list(",
        "  Disc = R8::variant(fields = list(r = R8::type_double()))",
        "))"
      ),
      c("Point", "origin", "Shape")
    )
    # The last definition of .onLoad() is the one that the package has.
    cat(
      ".onLoad <- function(libname, pkgname) NULL\n",
      file = file.path(path, "R", "types.R"),
      append = TRUE
    )
    out <- said(
      install_version(path),
      c(
        "library(pa)",
        "say('held', R8::r8schema(origin))",
        "say('made', Point(x = 1))",
        "say('updated', R8::r8update(origin))",
        "say('variant', Shape@Disc(r = 1))"
      )
    )
    told <- paste0(
      "^error: .*`pa::Point` is not registered: package 'pa' is loaded and did ",
      "not register its types with R8\\..*if package 'pa' is yours, call ",
      "R8::r8register\\(\\) in its \\.onLoad\\(\\); otherwise, ask its author to add that call"
    )
    expect_said(
      out,
      held = told,
      made = told,
      updated = told,
      variant = sub("Point", "Shape", told)
    )
  }
)

scenario(
  "B6",
  "a package that is unloaded and loaded again works",
  situation = "A user unloads a package and loads it again, as after an update in the same session.",
  risk = "The second load is refused as a duplicate, or the methods of the first answer.",
  result = "The package loads again, and its methods are those of the second load.",
  how = "installed",
  code = {
    first <- pa_first()
    out <- said(
      first$pa,
      c(
        "library(pa)",
        "p <- Point(x = 3, y = 2)",
        "unloadNamespace('pa')",
        "say('kept', unlist(as.list(p)))",
        "library(pa)",
        "say('again', c(mag(p), mag(Point(x = 4, y = 2))))"
      )
    )
    expect_said(out, kept = "^3 2$", again = "^3 4$")
  }
)

scenario(
  "B7",
  "the types and methods of an unloaded package are not used",
  situation = "A user unloads a package, and calls a generic of another package for a value of its type.",
  risk = "Code of a package that is not loaded answers.",
  result = "The call is an error that names the package to load.",
  how = "installed",
  open = "R8 keeps the declarations and the methods in R of an unloaded package."
)

scenario(
  "B8",
  "a developer moves the body of a typed function to Rust",
  situation = "A package declares a typed function in R. Its loop is slow on long vectors, so its developer writes the body in the package's Rust code and replaces the R body with rust().",
  risk = "Callers, the help page, the schema of the arguments, or calls from documents change with the body; or the Rust function takes other parameters than the declaration, and computes from the wrong arguments.",
  result = "The declaration stays the function's: the same parameters, schema, and record, with the arguments checked before the Rust function runs and its result after. The results equal those of the R body. A Rust function whose parameters differ from the declaration is refused when the package loads, with the signature to write.",
  how = "installed",
  code = {
    lib <- install_test_packages()
    out <- run_r(
      lib,
      c(
        "suppressPackageStartupMessages({ library(R8); library(r8pkgR) })",
        "say <- function(...) cat(..., '\\n')",
        "level_r <- function(x, lo = 0, hi) { y <- numeric(length(x)); s <- 0; for (i in seq_along(x)) { s <- min(max(s + x[[i]], lo), hi); y[[i]] <- s }; y }",
        "x <- c(2, 3, -9, 4, 1)",
        "say('same', identical(level(x, hi = 4), level_r(x, hi = 4)))",
        "say('formals', paste(names(formals(level)), collapse = ','))",
        "s <- jsonlite::fromJSON(r8to_json_schema(level), simplifyVector = FALSE)",
        "say('schema', s$title, paste(names(s$properties), collapse = ','), s$properties$x$description)",
        "e <- tryCatch(level(x, lo = 5, hi = 4), error = identity)",
        "say('refused', class(e)[1], e$problems$code)",
        "say('document', identical(r8call_from_json(list(level), '{\"$function\": \"pkgr::level\", \"arguments\": {\"x\": [2, 3, -9, 4, 1], \"hi\": 4}}'), level_r(x, hi = 4)))"
      )
    )
    info <- paste(out, collapse = "\n")
    for (line in c(
      "same TRUE ",
      "formals x,lo,hi ",
      "schema pkgr::level x,lo,hi Inflows, in order. ",
      "refused r8_error_value_problems_argument rule_violation ",
      "document TRUE "
    )) {
      expect_true(line %in% out, info = paste(line, info, sep = "\n"))
    }
  }
)

scenario(
  "B9",
  "a summary calls a body in Rust once for each group",
  situation = "A package's typed function has its body in Rust. A user calls it in r8summarize() for each group of a table, and the values of one group make the body return an error.",
  risk = "The body runs through R for every group, or runs again to produce the error, so that a body that draws random numbers or takes long runs twice; or an error that R raises inside the body loses its condition.",
  result = "The body is called from R8's Rust code, once for each group, and each value equals a direct call's. The group whose body returns an error stops the summary with the error that a direct call raises, inside an error that names the column and the group; an error that R raises inside the body continues as itself, inside the same.",
  how = "installed",
  code = {
    lib <- install_test_packages()
    out <- run_r(
      lib,
      c(
        "suppressPackageStartupMessages({ library(R8); library(r8pkgR) })",
        "say <- function(...) cat(..., '\\n')",
        "x <- Raven(ward = c('ICU', 'ICU', 'Oncology', 'Oncology', 'Ward'), v = c(1, 2, 3, -1, 4))",
        "s <- r8summarize(x[c(1, 2, 3, 5), ], list(n = calc(counted(v))), by = 'ward')",
        "say('values', identical(s$n, c(3, 3, 4)))",
        "before <- count_of()",
        "e <- tryCatch(r8summarize(x, list(n = calc(counted(v))), by = 'ward'), error = identity)",
        "say('once', count_of() - before, class(e)[1], class(e$parent)[1], grepl('in the group `ward` = \"Oncology\"', conditionMessage(e), fixed = TRUE))",
        "heap <- gc()[2L, 4L]",
        "invisible(mem.maxVSize(ceiling(heap) + 20))",
        "big <- as.integer(ceiling((heap + 100) * 2^20 / 8))",
        "e <- tryCatch(r8summarize(x, list(m = calc(filled(v, n = val(big)))), by = 'ward'), error = identity)",
        "invisible(mem.maxVSize(Inf))",
        "say('r', class(e)[1], class(e$parent)[1])"
      )
    )
    info <- paste(out, collapse = "\n")
    for (line in c(
      "values TRUE ",
      "once 2 r8_error_calc_call_failed r8_error_negative TRUE ",
      "r r8_error_calc_call_failed simpleError "
    )) {
      expect_true(line %in% out, info = paste(line, info, sep = "\n"))
    }
  }
)

scenario(
  "B10",
  "a package whose Rust code fails to register again keeps the code it had",
  situation = "A package and another that uses its types are loaded, both with Rust code. The developer changes the first and registers it again, and R8 refuses the change, at one check or another, or a warning that the session turns into an error stops it.",
  risk = "The declarations return to those of before, and the functions, the methods, and the constructors, whose compiled code was already replaced, call nothing, or the code of the refused package.",
  result = "Every function, method, and constructor of the earlier registration works, of the package and of the one that uses it, also after pkgload::unload(). A package that was unloaded before the failure has no compiled code left to call.",
  how = "installed",
  code = {
    skip_if_not_installed("pkgload")
    lib <- install_test_packages()
    out <- run_r(
      lib,
      c(
        "suppressPackageStartupMessages({ library(R8); library(r8pkgR); library(r8pkgS) })",
        "say <- function(...) cat(..., '\\n')",
        "ns <- asNamespace('r8pkgR')",
        "table <- ns[['.__r8__']]",
        "kept <- table[['entries']]",
        "s <- Signal(name = 'a', values = c(3, 4))",
        "strip <- Strip(lo = 1, hi = 4, label = 's', weights = c(1, 2), number = 7L)",
        "method <- function() R8:::.r8_impls[['10:pkgr::Normn12:pkgr::Signal']][['magnitude']]",
        "f <- method()",
        "# A compiled method, its closure, a function's body, a codec, and a method",
        "# in R that continues to a compiled one.",
        "works <- function() c(magnitude(s), f(s), clip(5, lo = 0, hi = 4), sum(Signal(name = 'b', values = c(6, 8))$values), total(strip))",
        "code <- function(e) if (is.null(e$code)) conditionMessage(e) else e$code",
        "again <- function(entries = kept, pkg = 'r8pkgR') {",
        "  table[['entries']] <- entries",
        "  on.exit(table[['entries']] <- kept)",
        "  tryCatch({ r8register(pkgname = pkg); 'registered' }, error = code, warning = function(w) 'warned')",
        "}",
        "say('before', works())",
        "# The check of the exports: a Rust body that no function declares.",
        "say('exports', again(Filter(function(e) !identical(e$name, 'pkgr::clip'), kept)))",
        "say('exports works', works())",
        "# The check of the namespace: a parent that changes after its child.",
        "tk <- R8:::r8_registry_save()",
        "Base <- eval(quote(R8::new_struct('Base', fields = list(x = R8::type_double()))), ns)",
        "Extra <- eval(bquote(R8::new_struct('Extra', fields = list(y = R8::type_double()), extends = .(Base))), ns)",
        "invisible(R8:::r8_registry_restore(tk))",
        "tk <- R8:::r8_registry_save()",
        "Base <- eval(quote(R8::new_struct('Base', fields = list(x = R8::type_double(), y = R8::type_double()))), ns)",
        "invisible(R8:::r8_registry_restore(tk))",
        "entry <- function(type, name) list(kind = 'type', record = attr(type, 'r8_record'), namespace = 'pkgr', name = name)",
        "say('namespace', again(c(kept, list(entry(Extra, 'pkgr::Extra'), entry(Base, 'pkgr::Base')))))",
        "say('namespace works', works())",
        "# An error while the load withdraws the impls of the earlier registration.",
        "suppressMessages(trace('withdraw_impls', quote(stop('held')), where = asNamespace('R8'), print = FALSE))",
        "say('begin', again())",
        "suppressMessages(untrace('withdraw_impls', where = asNamespace('R8')))",
        "say('begin works', works())",
        "# A value that the codec of the failed registration checks is checked",
        "# again by the codec put back.",
        "four <- Count(n = 4L)",
        "ran <- function(x) { n <- runs(); force(x); runs() - n }",
        "runs <- function() .Call('r8pkgr_codec_runs', PACKAGE = 'r8pkgR')",
        "check <- quote({ R8::r8validate(get('four', envir = globalenv())); stop('held') })",
        "suppressMessages(trace('check_namespaces', check, where = asNamespace('R8'), print = FALSE))",
        "say('codec', ran(failed <- again()), failed)",
        "suppressMessages(untrace('check_namespaces', where = asNamespace('R8')))",
        "say('codec works', ran(r8validate(four)), ran(r8validate(four)))",
        "# A warning that a handler turns into an error.",
        "g <- Grid(cell = Interval(lo = 0, hi = 1), extent = Interval(lo = 0, hi = 1), method = Resampler@Loocv, figure = Square(side = 3))",
        "signal <- function(name) invisible(eval(bquote(R8::new_struct('Signal', fields = list(name = .(name), values = R8::type_vec(R8::type_double())), storage = 'rust')), ns))",
        "signal(type_character(allow_missing = TRUE))",
        "say('warning', again(pkg = 'r8pkgS'))",
        "say('warning works', side(g))",
        "signal(type_character())",
        "say('last', again())",
        "say('last works', magnitude(s), clip(5, lo = 0, hi = 4))",
        "say('replaced', tryCatch(f(s), error = code))",
        "# The package replaced under pkgload, while the other one imports it.",
        "f <- method()",
        "# unload() detaches the package, whose functions the session keeps.",
        "for (n in c('magnitude', 'clip', 'Signal', 'total')) assign(n, getExportedValue('r8pkgR', n))",
        "side <- r8pkgS::side",
        "hold <- function() suppressMessages(trace('check_namespaces', quote(stop('held')), where = asNamespace('R8'), print = FALSE))",
        "release <- function() suppressMessages(untrace('check_namespaces', where = asNamespace('R8')))",
        "load <- function() tryCatch({ loadNamespace('r8pkgR'); 'loaded' }, error = function(e) grepl('held', conditionMessage(e), fixed = TRUE))",
        "pkgload::unload('r8pkgR', quiet = TRUE)",
        "invisible(hold())",
        "say('pkgload', load(), 'r8pkgR' %in% loadedNamespaces())",
        "say('pkgload works', works(), side(g))",
        "invisible(release())",
        "say('reloaded', load(), r8pkgR::magnitude(r8pkgR::Signal(name = 'a', values = c(3, 4))))",
        "# The package unloaded, whose hook leaves no compiled code.",
        "clip <- r8pkgR::clip",
        "unloadNamespace('r8pkgS')",
        "unloadNamespace('r8pkgR')",
        "invisible(hold())",
        "say('unloaded', load(), tryCatch(clip(5, lo = 0, hi = 4), error = code))",
        "invisible(release())",
        "say('loaded', load(), clip(5, lo = 0, hi = 4))"
      )
    )
    info <- paste(out, collapse = "\n")
    for (line in c(
      "before 5 5 4 14 11 ",
      "exports function_signatures_differ ",
      "exports works 5 5 4 14 11 ",
      "namespace package_declarations_disagree ",
      "namespace works 5 5 4 14 11 ",
      "begin held ",
      "begin works 5 5 4 14 11 ",
      "codec 1 held ",
      "codec works 1 0 ",
      "warning warned ",
      "warning works 3 ",
      "last registered ",
      "last works 5 4 ",
      "replaced rust_body_unregistered ",
      "pkgload TRUE FALSE ",
      "pkgload works 5 5 4 14 11 3 ",
      "reloaded loaded 5 ",
      "unloaded TRUE rust_body_unregistered ",
      "loaded loaded 4 "
    )) {
      expect_true(line %in% out, info = paste(line, info, sep = "\n"))
    }
  }
)

scenario(
  "B11",
  "a package that loads another keeps the other whole when its own load fails",
  situation = "Loading package pa loads package pb, for whose generic pa has a method. R8 refuses pa after pb has loaded, or refuses pb, whose error the code that loaded it catches. Later pa is corrected.",
  risk = "R lists pb as loaded and R8 has none of its types, or the types and methods of the refused package stay, and the corrected one is refused.",
  result = "The package that R lists as loaded has its types and its methods, the refused one leaves none, and the corrected one loads. A method of base R's summary() that a refused registration changed stays the earlier one.",
  how = "installed",
  code = {
    pb <- install_version(write_package(
      tempfile("src"),
      "pb",
      c(
        "Unit <- R8::new_struct('Unit', fields = list(u = R8::type_double()))",
        "describe <- function(x, ...) UseMethod('describe')",
        "R8::implement(describe, Unit) <- function(x, ...) paste('unit', x$u)"
      ),
      c("Unit", "describe")
    ))
    pa <- install_version(
      write_package(
        tempfile("src"),
        "pa",
        c(
          "Point <- R8::new_struct('Point', fields = list(x = R8::type_double()))",
          "describe <- pb::describe",
          "R8::implement(describe, Point) <- function(x, ...) paste('point', x$x)"
        ),
        "Point"
      ),
      libs = pb
    )
    pc <- install_version(write_package(
      tempfile("src"),
      "pc",
      c(
        "Item <- R8::new_struct('Item', fields = list(x = R8::type_double()))",
        "R8::implement(summary, Item) <- function(object, ...) 'first'"
      ),
      "Item"
    ))
    code <- c(
      "owner <- function(ns) R8:::r8_namespace_owner(ns)",
      "during <- function(tracer) invisible(suppressMessages(trace('check_namespaces', tracer, where = asNamespace('R8'), print = FALSE)))",
      "after <- function() invisible(suppressMessages(untrace('check_namespaces', where = asNamespace('R8'))))",
      "loads <- function(p) tryCatch({ loadNamespace(p); 'loaded' }, error = conditionMessage)"
    )
    outer <- said(
      c(pa, pb),
      c(
        code,
        "during(quote(if (identical(as.character(pkg), 'pa')) stop('held')))",
        "say('refused', loads('pa'))",
        "say('listed', c('pa', 'pb') %in% loadedNamespaces())",
        "say('owners', paste0('<', owner('pa'), '|', owner('pb'), '>'))",
        "say('inner', pb::describe(pb::Unit(u = 2)))",
        "say('no method', is.null(utils::getS3method('describe', 'pa::Point', optional = TRUE, envir = asNamespace('pb'))))",
        "after()",
        "say('corrected', loads('pa'))",
        "say('method', pb::describe(pa::Point(x = 3)))"
      )
    )
    expect_said(
      outer,
      refused = "held",
      listed = "^FALSE +TRUE$",
      owners = "^<[|]pb>$",
      inner = "^unit 2$",
      `no method` = "^TRUE$",
      corrected = "^loaded$",
      method = "^point 3$"
    )
    inner <- said(
      c(pb, pc),
      c(
        code,
        "during(quote(if (identical(as.character(pkg), 'pb')) stop('held') else { tracingState(TRUE); try(loadNamespace('pb'), silent = TRUE) }))",
        "say('caught', loads('pc'))",
        "say('listed', c('pb', 'pc') %in% loadedNamespaces())",
        "say('owners', paste0('<', owner('pb'), '|', owner('pc'), '>'))",
        "say('outer', summary(pc::Item(x = 1)))",
        "after()",
        "table <- asNamespace('pc')[['.__r8__']]",
        "again <- function() tryCatch({ R8::r8register(pkgname = 'pc'); 'registered' }, error = conditionMessage, warning = function(w) 'warned')",
        "table[['entries']][[2L]][['fn']] <- function(object, ...) 'second'",
        "during(quote(stop('held')))",
        "say('changed', again())",
        "after()",
        "say('kept', summary(pc::Item(x = 1)))",
        "options(r8.namespace = 'demo')",
        "Child <- R8::new_struct('Child', fields = list(y = R8::type_double()), extends = pc::Item)",
        "tk <- R8:::r8_registry_save()",
        "Item <- eval(quote(R8::new_struct('Item', fields = list(x = R8::type_character()))), asNamespace('pc'))",
        "invisible(R8:::r8_registry_restore(tk))",
        "table[['entries']][[1L]][['record']] <- attr(Item, 'r8_record')",
        "say('warning', again())",
        "say('kept again', paste(summary(pc::Item(x = 1)), Child(x = 1, y = 2)$y))"
      )
    )
    expect_said(
      inner,
      caught = "^loaded$",
      listed = "^FALSE +TRUE$",
      owners = "^<[|]pc>$",
      outer = "^first$",
      changed = "held",
      kept = "^first$",
      warning = "^warned$",
      `kept again` = "^first 2$"
    )
  }
)

scenario(
  "B12",
  "a registration that the user interrupts is whole or absent",
  situation = "A developer changes two methods of a loaded package, registers it again, and presses Ctrl-C while R8 checks it, or while R8 gives its S3 methods to R.",
  risk = "One method is the changed one and the other the earlier one, or the package can register no more.",
  result = "An interrupt before the S3 methods leaves the earlier registration, and so does an error. An interrupt while R receives them waits until the registration is complete.",
  how = "installed",
  code = {
    skip_on_os("windows")
    pc <- install_version(write_package(
      tempfile("src"),
      "pc",
      c(
        "Item <- R8::new_struct('Item', fields = list(x = R8::type_double()))",
        "label_of <- R8::generic('label_of', R8::params(x))",
        "R8::implement(label_of, Item) <- function(x) 'first'",
        "R8::implement(summary, Item) <- function(object, ...) 'first'"
      ),
      c("Item", "label_of")
    ))
    out <- said(
      pc,
      c(
        "library(pc)",
        "x <- Item(x = 1)",
        "both <- function(...) paste(..., label_of(x), summary(x))",
        "table <- asNamespace('pc')[['.__r8__']]",
        "for (i in seq_along(table[['entries']])) {",
        "  kind <- table[['entries']][[i]][['kind']]",
        "  if (kind == 'impl') table[['entries']][[i]][['fns']][['label_of']] <- function(x) 'second'",
        "  if (kind == 's3method') table[['entries']][[i]][['fn']] <- function(object, ...) 'second'",
        "}",
        "again <- function(at, tracer) {",
        "  suppressMessages(trace(at, tracer, where = asNamespace('R8'), print = FALSE))",
        "  on.exit(suppressMessages(untrace(at, where = asNamespace('R8'))))",
        "  tryCatch({ R8::r8register(pkgname = 'pc'); Sys.sleep(0.5); 'registered' }, error = conditionMessage, interrupt = function(e) 'interrupted')",
        "}",
        "stopped <- quote(stop('held'))",
        "# A loop, since Sys.sleep() ends at an interrupt that R suspends.",
        "ctrl_c <- quote({ tools::pskill(Sys.getpid(), tools::SIGINT); end <- Sys.time() + 0.5; while (Sys.time() < end) NULL })",
        "# The loop runs once first: R warns at the second use of a function whose",
        "# first use, which loads it, an interrupt ends, and say() leaves the call",
        "# at a warning.",
        "end <- Sys.time() + 0.01; while (Sys.time() < end) NULL",
        "say('before', both())",
        "say('check', both(again('check_namespaces', ctrl_c)))",
        "say('error', both(again('publish_s3_methods', stopped)))",
        "say('publish', both(again('publish_s3_methods', ctrl_c)))",
        "say('again', both(R8::r8register(pkgname = 'pc') > 0L))"
      )
    )
    expect_said(
      out,
      before = "^first first$",
      check = "^interrupted first first$",
      error = "^held first first$",
      publish = "^interrupted second second$",
      again = "^TRUE second second$"
    )
  }
)

scenario(
  "B14",
  "a package declares its types, traits, functions, and impls through lapply() and Map()",
  situation = "A developer declares several types of one form by lapply(names, new_struct, fields = ), and calls a function of the package that declares through do.call().",
  risk = "The declarations belong to base R: the installed package records none of them, and a value read from a file is of an unknown type.",
  result = "Each declaration has the package's namespace and its record, and the package that is loaded again registers all of them, as if each were a call of its own.",
  how = "installed",
  code = {
    pc <- install_version(write_package(
      tempfile("src"),
      "pc",
      c(
        "form <- list(x = R8::type_double())",
        "types <- lapply(c('Item', 'Part'), R8::new_struct, fields = form)",
        "Item <- types[[1L]]",
        "Part <- types[[2L]]",
        "Whole <- Map(R8::new_struct, 'Whole', fields = list(form))[[1L]]",
        "declare <- function(...) do.call(R8::new_struct, list(...))",
        "Given <- declare('Given', fields = form)",
        "size_of <- lapply('size_of', R8::generic, params = R8::params(x))[[1L]]",
        "for (type in types) R8::implement(size_of, type) <- function(x) x$x",
        "Label <- lapply('Label', R8::new_trait, methods = list(label = R8::trait_method(R8::params(x))))[[1L]]",
        "invisible(lapply(list(Label), R8::impl, target = Whole, methods = list(label = function(x) 'whole')))",
        "twice <- lapply('twice', R8::new_function, fn = function(x = R8::arg(R8::type_double())) 2 * x)[[1L]]"
      ),
      c("Item", "Part", "Whole", "Given", "size_of", "Label", "twice")
    ))
    file <- tempfile(fileext = ".rds")
    out <- said(
      pc,
      c(
        "library(pc)",
        "entries <- asNamespace('pc')[['.__r8__']][['entries']]",
        "say('kinds', sort(vapply(entries, `[[`, '', 'kind')))",
        "say('spaces', unique(vapply(entries, `[[`, '', 'namespace')))",
        "x <- list(Item(x = 1), Part(x = 2), Whole(x = 3), Given(x = 4))",
        sprintf("saveRDS(x, %s)", deparse(file)),
        "say('names', vapply(x, function(v) class(v)[1L], ''))",
        "say('calls', c(size_of(x[[1L]]), size_of(x[[2L]]), Label@label(x[[3L]]), twice(2)))"
      )
    )
    expect_said(
      out,
      kinds = "^function +(impl +){3}(trait +){2}(type *){4}$",
      spaces = "^pc$",
      names = "^pc::Item +pc::Part +pc::Whole +pc::Given *$",
      calls = "^1 +2 +whole +4 *$"
    )
    # A new session reads the values as those of registered types, before it
    # reads any of the package's type objects.
    out <- said(
      pc,
      c(
        "loadNamespace('pc')",
        sprintf("x <- readRDS(%s)", deparse(file)),
        "say('valid', vapply(x, function(v) identical(R8::r8validate(v), v), NA))"
      )
    )
    expect_said(out, valid = "^(TRUE *){4}$")
  }
)

scenario(
  "B15",
  "a package declares a workflow beside the functions of its steps",
  situation = "A developer writes functions and a workflow over them in one package, installs it, and loads its source again with load_all() after an edit of a function that the workflow calls.",
  risk = "The workflow is known only where the package's code ran, at its installation, or load_all() keeps the workflow of the earlier code.",
  result = "The installed package registers the workflow when it loads. After load_all() the workflow fits the functions of the new code, and its first use says nothing.",
  how = "installed",
  code = {
    skip_if_not_installed("pkgload")
    source <- function(formals) {
      write_package(
        tempfile("src"),
        "pw",
        c(
          sprintf(
            "half <- R8::new_function('half', function(%s) 1, return_type = R8::type_double())",
            formals
          ),
          "w <- R8::new_workflow('w', function(x = R8::arg(R8::type_double())) {",
          "  a <- half(x)",
          "})"
        ),
        c("half", "w")
      )
    }
    lib <- install_version(source("x = R8::arg(R8::type_double())"))
    edited <- source("y = R8::arg(R8::type_double())")
    out <- said(
      lib,
      c(
        "known <- function() !is.null(R8:::r8_workflow_ir('pw::w'))",
        "say('before', known())",
        "say('load', { loadNamespace('pw'); known() })",
        "use <- function() withCallingHandlers(tryCatch(pw::w(1), error = function(e) class(e)[[1L]]), message = function(m) say('message', conditionMessage(m)))",
        "say('use', use())",
        "copy <- unserialize(serialize(pw::w, NULL))",
        "say('copy', tryCatch(copy(1), error = function(e) class(e)[[1L]]))",
        sprintf(
          "say('again', { pkgload::load_all(%s, quiet = TRUE); known() })",
          deparse(edited)
        ),
        "say('edited', use())",
        "say('kept', tryCatch(copy(1), error = function(e) conditionMessage(e)))"
      )
    )
    expect_said(
      out,
      before = "^FALSE$",
      load = "^TRUE$",
      use = "^r8_error_workflow_not_run$",
      copy = "^r8_error_workflow_not_run$",
      again = "^TRUE$",
      edited = "^r8_error_workflow_not_run$",
      kept = "restart R with the version of the package `pw`"
    )
    expect_false("message" %in% names(out))
  }
)
