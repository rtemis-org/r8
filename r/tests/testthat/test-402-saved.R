# test-402-saved.R
# ::R8::
# 2026- EDG rtemis.org

# Scenarios of saved values: a value is written with saveRDS(), or as a JSON
# document, and read in another session.
#
# An analysis is saved today and read in a year, on another computer, or by a
# colleague. The session that reads it may not have the package, or may have
# another version of it.

scenario(
  "C3",
  "a saved value is read in a session without its package",
  situation = "A user saves a value of a package, and reads it where the package is not loaded.",
  risk = "The data are lost, or cannot be told.",
  result = "The value keeps its data and the name of its type, and is a full value once the package is loaded.",
  how = "installed",
  code = {
    first <- pa_first()
    out <- said(
      first$pa,
      c(
        sprintf("p <- readRDS(%s)", deparse(first$p_rds)),
        "say('class', class(p))",
        "say('data', unlist(unclass(p)[c('x', 'y')]))",
        "library(pa)",
        "say('then', c(mag(p), p$y))",
        "say('equal', R8::r8equal(p, Point(x = 3, y = 2)))"
      )
    )
    expect_said(
      out,
      class = "pa::Point r8_value",
      data = "^3 2$",
      then = "^3 2$",
      equal = "^TRUE$"
    )
  }
)

scenario(
  "C4",
  "a value and its document hold the same data across sessions",
  situation = "A user saves a value with saveRDS() and as a JSON document, and reads both later.",
  risk = "One of the two changes a number, a name, or the order of the fields.",
  result = "Both are equal to the value that was saved, and have its hash.",
  how = "installed",
  code = {
    first <- pa_first()
    out <- said(
      c(first$pb, first$pa),
      c(
        "library(pb)",
        sprintf("h <- readRDS(%s)", deparse(first$h_rds)),
        sprintf(
          "j <- R8::r8from_json(Holder, readLines(%s))",
          deparse(first$h_json)
        ),
        "n <- Holder(p = pa::Point(x = 3, y = 2), label = 'a')",
        "say('equal', c(R8::r8equal(h, n), R8::r8equal(j, n)))",
        "say('hash', length(unique(c(R8::r8hash(h), R8::r8hash(j), R8::r8hash(n)))))"
      )
    )
    expect_said(out, equal = "^TRUE TRUE$", hash = "^1$")
  }
)

scenario(
  "C5",
  "a worker has another version of a package than the session",
  situation = "A cluster has pa 2.0.0, with the fields in another order, and the session that sends it a value has pa 1.0.0.",
  risk = "The worker reads another field, or changes one.",
  result = "The worker reads each field by its name, and refuses to use the value or to change it until r8update() gives its value of the worker's declaration.",
  how = "installed",
  code = {
    out <- with_pa(
      "reordered",
      c(
        "# The value arrives as the bytes that mirai and future send.",
        "q <- unserialize(serialize(p, NULL))",
        "say('read', c(q$x, q$y))",
        "say('use', pa::mag(q))",
        "say('write', { q$y <- 9; q })",
        "say('updated', { u <- R8::r8update(q); u$y <- 9; c(pa::mag(u), unlist(as.list(u))) })"
      )
    )
    expect_said(
      out,
      read = "^3 2$",
      use = "^error: .*in the order x, y, and are in the order y, x.*declaration_changed",
      write = "^error: .*declaration_changed",
      updated = "^3 9 3$"
    )
  }
)

scenario(
  "C6",
  "a raven's factor levels and time zones are part of its saved value",
  situation = "A user caches a model under the hash of the raven it was trained on, changes the reference level of a factor column with relevel(), and asks the cache again.",
  risk = "The labels of every row are the same, so a hash of the cells alone returns the model of the other reference level; a date-time column moved to another zone passes as the same data.",
  result = "A factor column's levels, in their order, and its ordered flag, and a date-time column's zone, are part of the column's type: r8equal() is FALSE, the hashes differ, and a document or a saved file of the raven reads back with the same types and hash.",
  code = {
    trained <- r8to_raven(data.frame(
      arm = factor(c("drug", "placebo"), levels = c("placebo", "drug")),
      seen = .POSIXct(c(0, 3600), tz = "Europe/Paris")
    ))
    releveled <- r8to_raven(data.frame(
      arm = relevel(trained$arm, ref = "drug"),
      seen = trained$seen
    ))
    expect_identical(as.character(releveled$arm), as.character(trained$arm))
    expect_false(r8equal(trained, releveled))
    expect_false(identical(r8hash(trained), r8hash(releveled)))
    moved <- r8to_raven(data.frame(
      arm = trained$arm,
      seen = .POSIXct(c(0, 3600), tz = "UTC")
    ))
    expect_false(r8equal(trained, moved))
    expect_false(identical(r8hash(trained), r8hash(moved)))
    path <- tempfile(fileext = ".rds")
    on.exit(unlink(path))
    saveRDS(trained, path)
    expect_identical(r8hash(readRDS(path)), r8hash(trained))
    back <- r8from_json(R8::Raven, r8to_json(trained))
    expect_identical(r8hash(back), r8hash(trained))
  }
)

scenario(
  "C7",
  "a raven keeps the column types it was given",
  situation = "An analyst declares that a column of ratios admits no infinite value, r8to_raven(d, types = list(ratio = type_double(exclusive_min = -Inf, exclusive_max = Inf, allow_missing = TRUE))), saves the raven, and a colleague reads it, filters it, and binds new rows to it.",
  risk = "The type lives only in the call: the saved raven reads back with R's own double, and an infinite ratio enters it unchecked.",
  result = "The raven stores the type: r8columns() states it after a filter, a document and a saved file read it back with its hash, r8validate() checks the cells against it, and a bind with a raven of R's own double is refused.",
  code = {
    d <- data.frame(site = c("a", "b", "c"), ratio = c(0.5, NA, 0.25))
    finite <- type_double(
      exclusive_min = -Inf,
      exclusive_max = Inf,
      allow_missing = TRUE
    )
    checked <- r8to_raven(d, types = list(ratio = finite))
    expect_identical(
      r8columns(checked[2:3, ])$type[[2L]],
      "double (-Inf, Inf) or NA"
    )
    path <- tempfile(fileext = ".rds")
    on.exit(unlink(path))
    saveRDS(checked, path)
    read <- readRDS(path)
    expect_identical(r8columns(read)$type, r8columns(checked)$type)
    expect_identical(r8hash(read), r8hash(checked))
    expect_identical(r8validate(read), read)
    back <- r8from_json(R8::Raven, r8to_json(checked))
    expect_identical(r8hash(back), r8hash(checked))
    expect_error(
      r8to_raven(
        data.frame(site = "d", ratio = Inf),
        types = list(ratio = finite)
      ),
      class = "r8_error_value_problems"
    )
    expect_error(
      rbind(read, r8to_raven(data.frame(site = "d", ratio = Inf))),
      class = "r8_error_bind_column"
    )
  }
)

scenario(
  "C14",
  "a workflow of a script is saved and used by a colleague",
  situation = "An analyst declares a struct, a function, and a workflow in a script, and saves the workflow with saveRDS(). A colleague reads it in a new session, where nothing of the script is declared, and in one that declares the function in another way.",
  risk = "The workflow is a name without its declaration, or it replaces the function of the colleague's session.",
  result = "In the new session the workflow brings the declarations that its steps reach. In the other, the colleague's function stays, and the first use names it.",
  how = "installed",
  code = {
    path <- tempfile(fileext = ".rds")
    on.exit(unlink(path))
    file <- deparse(path)
    first <- c(
      "suppressPackageStartupMessages(library(R8))",
      "options(r8.namespace = 'c13')"
    )
    run_r(
      .libPaths(),
      c(
        first,
        "Dose <- new_struct('Dose', fields = list(mg = type_double()))",
        "dose_of <- new_function('dose_of', function(x = arg(Dose)) x$mg, return_type = type_double())",
        "w <- new_workflow('w', function(mg = arg(type_double())) {",
        "  dose <- Dose(mg = mg)",
        "  out <- dose_of(x = dose)",
        "})",
        sprintf("saveRDS(w, %s)", file)
      )
    )
    use <- c(
      sprintf("w <- readRDS(%s)", file),
      "use <- function() tryCatch(w(1), error = function(e) cat(class(e)[[1L]], '\\n'))",
      "withCallingHandlers(use(), message = function(m) cat('says', class(m)[[1L]], '\\n'))",
      "params <- vapply(R8:::r8_function_ir('c13::dose_of')$params, function(p) p$name, '')",
      "cat('params', params, '\\n')"
    )
    fresh <- run_r(.libPaths(), c(first, use))
    info <- paste(fresh, collapse = "\n")
    expect_true("r8_error_workflow_not_run " %in% fresh, info = info)
    expect_true("params x " %in% fresh, info = info)
    expect_false(any(startsWith(fresh, "says")), info = info)
    own <- run_r(
      .libPaths(),
      c(
        first,
        "Dose <- new_struct('Dose', fields = list(mg = type_double()))",
        "dose_of <- new_function('dose_of', function(x = arg(Dose), n = arg(type_double(), 1)) x$mg * n, return_type = type_double())",
        use
      )
    )
    info <- paste(own, collapse = "\n")
    expect_true("says r8_info_workflow_rechecked " %in% own, info = info)
    expect_true("r8_error_workflow_not_run " %in% own, info = info)
    expect_true("params x n " %in% own, info = info)
  }
)
