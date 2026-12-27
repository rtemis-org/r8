# test-181-join.R
# ::R8::
# 2026- EDG rtemis.org

# r8join(): the rows of two tables whose keys are equal, paired. The core
# decides the rows, the columns, the result's type, and the rules
# (`rtemis_r8::table::join`); the conformance corpus (`conformance/join/`) has
# the semantics of each kind and each refusal, which R runs below. These tests
# hold what R adds: the cells of R's vectors, the result's type, identity, and
# facts, the messages of the keys taken by default, of the rules, and of the
# column types, the dry run, the plan of a call and of a run, and base R's
# merge().

refuses <- function(expr, code) {
  expect_error(expr, class = paste0("r8_error_", code))
}

# A table type of the namespace of this file.
declared <- function(name, columns, ...) {
  op <- options(r8.namespace = "joins")
  on.exit(options(op))
  new_table_type(name, columns = columns, ...)
}

visits <- function() {
  Raven(
    patient_id = c(1L, 1L, 2L, 3L, NA),
    sbp = c(120, 135, 118, 141, 125)
  )
}

patients <- function() {
  Raven(patient_id = c(3L, 1L, 4L, 2L), sex = factor(c("m", "f", "f", "m")))
}

# The columns of a table as a list of plain vectors.
cells <- function(x) {
  lapply(stats::setNames(names(x), names(x)), function(k) {
    v <- x[[k]]
    if (is.factor(v)) as.character(v) else as.vector(v)
  })
}

test_that("R joins the tables of the corpus as the crate joins them", {
  dir <- corpus_dir("join")
  skip_if(is.null(dir), "the conformance corpus is not in a source package")
  suites <- corpus_suites(dir)
  # The duration of a case's `max_distance` as R's `difftime`, or its number.
  distance_of <- function(v) {
    if (!is.list(v)) {
      return(v)
    }
    if (identical(v[["unit"]], "microseconds")) {
      return(as.difftime(v[["value"]] / 1e6, units = "secs"))
    }
    units <- c(
      seconds = "secs",
      minutes = "mins",
      hours = "hours",
      days = "days",
      weeks = "weeks"
    )
    as.difftime(v[["value"]], units = units[[v[["unit"]]]])
  }
  # The call of a case of the options `o`: r8join_asof() where they give
  # `asof`, r8join_overlap() where they give a point, endpoints, or bounds,
  # and r8join() otherwise, with each argument that they give, on the tables
  # `x` and `y` of the frame that evaluates it.
  join_call <- function(o, verbosity = 0L) {
    overlap <- c("point", "point_y", "endpoints", "endpoints_y", "bounds")
    f <- if (!is.null(o[["asof"]])) {
      "r8join_asof"
    } else if (any(overlap %in% names(o))) {
      "r8join_overlap"
    } else {
      "r8join"
    }
    args <- list(quote(x), quote(y))
    for (k in setdiff(names(o), c("type_y", "memory_limit"))) {
      v <- o[[k]]
      args[[k]] <- if (k %in% c("by", "by_y", "endpoints", "endpoints_y")) {
        as.character(unlist(v))
      } else if (k == "max_distance") {
        distance_of(v)
      } else {
        v
      }
    }
    args[["n_threads"]] <- 2L
    args[["verbosity"]] <- verbosity
    as.call(c(as.name(f), args))
  }
  report <- corpus_report("join", "join")
  op <- options(r8.memory_limit = NULL)
  on.exit(options(op), add = TRUE)
  report$run(
    for (file in names(suites)) {
      suite <- suites[[file]]
      ns <- suite[["ir"]][["namespace"]]
      versions <- list()
      for (t in suite[["ir"]][["types"]]) {
        expect_null(r8_declare_type(t, ns, paste0(ns, "::", t[["name"]])))
        versions[[paste0(ns, "::", t[["name"]])]] <- t[["version"]]
      }
      # The case's table as a document of its type.
      value_of <- function(doc, type) {
        doc <- c(
          list(
            `$type` = type,
            `$types` = stats::setNames(list(versions[[type]]), type)
          ),
          doc
        )
        res <- r8_value_from_document(corpus_json(doc), type, FALSE)
        expect_null(res[["errors"]])
        res[["value"]]
      }
      ran <- 0L
      for (case in suite[["cases"]]) {
        report$start(paste0("join/", file), case)
        id <- case[["id"]]
        o <- case[["options"]]
        # The case's setting `memory_limit`, unset where the case states none.
        options(r8.memory_limit = o[["memory_limit"]])
        x <- value_of(case[["input"]][["x"]], case[["type"]])
        y <- value_of(case[["input"]][["y"]], o[["type_y"]])
        cl <- join_call(o)
        joined <- function() eval(cl)
        dry_run <- function() eval(as.call(list(as.name("r8dry_run"), cl)))
        explain <- function() eval(as.call(list(as.name("r8explain"), cl)))
        expect <- case[["expect"]]
        if (!is.null(expect[["refused"]])) {
          for (run in list(joined, dry_run, explain)) {
            e <- tryCatch(run(), error = identity)
            expect_true(
              inherits(e, paste0("r8_error_", expect[["refused"]])),
              info = paste(id, conditionMessage(e))
            )
          }
        } else {
          # The dry run gives the rows of the result and, where the case
          # states it, the description of the result.
          d <- dry_run()
          expect_identical(
            d$rows_after,
            length(expect[["columns"]][[1L]]),
            info = id
          )
          dw <- expect[["dry_run"]]
          if (!is.null(dw)) {
            ch <- as.data.frame(d$columns)
            for (k in c("table", "column", "to", "change", "type", "type_to")) {
              expect_identical(
                ch[[k]],
                r_types(vapply(
                  dw[["columns"]],
                  function(c) cell_text(c[[k]]),
                  ""
                )),
                info = paste(id, "dry run", k)
              )
            }
            j <- d$join
            expect_identical(j$by_default, dw[["by_default"]], info = id)
            for (k in c(
              "x_unmatched",
              "x_several",
              "y_unmatched",
              "y_several"
            )) {
              expect_identical(j[[k]], as.integer(dw[[k]]), info = paste(id, k))
            }
            expect_identical(
              j$relationship_found,
              dw[["relationship_found"]],
              info = id
            )
            expect_identical(j$result_type, dw[["result_type"]], info = id)
            # The ordered match of an as-of and an overlap join, `NULL` for
            # a join by equal keys alone.
            ow <- dw[["ordered"]]
            if (is.null(ow)) {
              expect_null(j$ordered, info = id)
            } else {
              jo <- j$ordered
              for (k in c("x", "y")) {
                expect_identical(
                  jo[[k]],
                  as.character(unlist(ow[[k]])),
                  info = paste(id, k)
                )
              }
              expect_identical(jo$condition, ow[["condition"]], info = id)
              # A missing distance is the typed `NA` of an optional text.
              md <- ow[["max_distance"]]
              expect_identical(
                jo$max_distance,
                if (is.null(md)) NA_character_ else md,
                info = id
              )
              for (k in c("x_missing", "y_missing")) {
                expect_identical(
                  jo[[k]],
                  as.integer(ow[[k]]),
                  info = paste(id, k)
                )
              }
            }
          }
          # The plan, where the case states it: its stages, its headline, its
          # flowchart, and its hash, which covers the declarations of both
          # types.
          pw <- expect[["plan"]]
          if (!is.null(pw)) {
            plan <- explain()
            expect_identical(plan$headline, pw[["headline"]], info = id)
            expect_identical(
              format(plan, "mermaid"),
              pw[["mermaid"]],
              info = id
            )
            kinds <- function(nodes) vapply(nodes, `[[`, "", "kind")
            labels <- function(nodes) vapply(nodes, `[[`, "", "label")
            nodes <- pw[["plan"]][["nodes"]]
            expect_identical(kinds(plan$nodes), kinds(nodes), info = id)
            expect_identical(labels(plan$nodes), labels(nodes), info = id)
            expect_identical(
              plan$nodes[[1L]]$meta$plan_hash,
              nodes[[1L]][["meta"]][["plan_hash"]],
              info = id
            )
          }
          # The codes of the messages, in order, from a call at verbosity 1.
          codes <- character()
          value <- withCallingHandlers(
            eval(join_call(o, verbosity = 1L)),
            message = function(m) {
              codes <<- c(codes, m[["code"]])
              invokeRestart("muffleMessage")
            }
          )
          expect_identical(
            codes,
            as.character(unlist(expect[["messages"]])),
            info = paste(id, "messages")
          )
          expect_identical(
            inherits(value, case[["type"]]),
            expect[["keeps_type"]],
            info = paste(id, "keeps_type")
          )
          cols <- r8columns(value)
          expect_identical(
            stats::setNames(cols[["type"]], cols[["name"]]),
            r_types(unlist(expect[["types"]])),
            info = paste(id, "types")
          )
          if (!is.null(expect[["unique"]])) {
            expect_identical(
              cols[["name"]][cols[["unique"]]],
              as.character(unlist(expect[["unique"]])),
              info = paste(id, "unique")
            )
          }
          out <- corpus_document(joined())
          want <- expect[["columns"]]
          expect_identical(
            names(out)[!startsWith(names(out), "$")],
            names(want),
            info = id
          )
          for (k in names(want)) {
            expect_identical(
              vapply(out[[k]], cell_text, ""),
              vapply(want[[k]], cell_text, ""),
              info = paste(id, k)
            )
          }
        }
        ran <- ran + 1L
      }
      expect_identical(ran, length(suite[["cases"]]), info = file)
    }
  )
  report$close()
})

test_that("r8join() gives the six kinds of join, in the order of x", {
  v <- visits()
  p <- patients()
  left <- r8join(v, p, by = "patient_id")
  expect_identical(
    cells(left),
    list(
      patient_id = c(1L, 1L, 2L, 3L, NA),
      sbp = c(120, 135, 118, 141, 125),
      sex = c("f", "f", "m", "m", NA)
    )
  )
  expect_identical(
    cells(r8join(v, p, by = "patient_id", how = "inner"))[["sbp"]],
    c(120, 135, 118, 141)
  )
  right <- r8join(v, p, by = "patient_id", how = "right")
  expect_identical(right$patient_id, c(1L, 1L, 2L, 3L, 4L))
  expect_identical(right$sbp, c(120, 135, 118, 141, NA))
  full <- r8join(v, p, by = "patient_id", how = "full")
  expect_identical(full$patient_id, c(1L, 1L, 2L, 3L, NA, 4L))
  expect_identical(as.character(full$sex), c("f", "f", "m", "m", NA, "f"))
  expect_identical(
    cells(r8join(p, v, by = "patient_id", how = "semi")),
    list(patient_id = c(3L, 1L, 2L), sex = c("m", "f", "m"))
  )
  expect_identical(
    cells(r8join(p, v, by = "patient_id", how = "anti")),
    list(patient_id = 4L, sex = "f")
  )
})

test_that("keys of several columns, of other names, and names that both tables hold", {
  labs <- Raven(
    pid = c(1L, 2L, 1L),
    day = as.Date("2026-01-05") + c(0, 0, 1),
    value = c(5.1, 6.2, 5.4)
  )
  stays <- Raven(
    patient_id = c(1L, 1L, 2L),
    day = as.Date("2026-01-05") + c(1, 0, 0),
    value = c(1, 2, 3)
  )
  out <- r8join(
    labs,
    stays,
    by = c("pid", "day"),
    by_y = c("patient_id", "day"),
    suffix_y = "_stay"
  )
  expect_identical(names(out), c("pid", "day", "value", "value_stay"))
  expect_identical(out$value_stay, c(2, 3, 1))
  refuses(
    r8join(labs, stays, by = c("pid", "day"), by_y = c("patient_id", "day")),
    "join_names"
  )
  refuses(r8join(labs, stays, by = "pid"), "join_key_unknown")
  refuses(r8join(labs, stays, by = character()), "join_by_empty")
})

test_that("a call without by takes the names that both tables share, and names them", {
  v <- visits()
  p <- patients()
  command_end()
  m <- expect_message(out <- r8join(v, p), class = "r8_default")
  expect_s3_class(m, "r8_info_join_by_default")
  expect_identical(m[["function_name"]], "R8::join")
  expect_identical(
    conditionMessage(m),
    paste0(
      "The join is by `patient_id`, the column that `x` and `y` share. ",
      "[join_by_default]\n",
      "  matched: 4 of 5 rows of `x`\n",
      "  Suggestion: r8join(v, y = p, by = \"patient_id\") states the key\n"
    )
  )
  expect_identical(cells(out), cells(r8join(v, p, by = "patient_id")))
  # Every shared name is a key, in the order of `x`.
  readings <- Raven(patient_id = c(1L, 2L), sbp = c(120, 119))
  m <- expect_message(
    out <- r8join(v, readings, how = "inner"),
    class = "r8_default"
  )
  expect_match(
    conditionMessage(m),
    "The join is by `patient_id` and `sbp`, the columns that `x` and `y` share.",
    fixed = TRUE
  )
  expect_match(conditionMessage(m), "matched: 1 of 5 rows of `x`", fixed = TRUE)
  expect_match(
    conditionMessage(m),
    "by = c(\"patient_id\", \"sbp\"), how = \"inner\") states the keys",
    fixed = TRUE
  )
  expect_identical(cells(out), list(patient_id = 1L, sbp = 120))
  # The message of the keys comes before the call's other messages.
  Ages <- declared(
    "DefaultAges",
    list(patient_id = type_integer(), age = type_double(min = 0))
  )
  kinds <- character()
  withCallingHandlers(
    r8join(v, Ages(patient_id = 1:2, age = c(40, 50))),
    message = function(m) {
      kinds <<- c(kinds, m[["kind"]])
      invokeRestart("muffleMessage")
    }
  )
  expect_identical(kinds, c("default", "types"))
  # Tables that share no name, `by_y` and `suffix_y` without `by`, and a
  # shared name that no key admits are errors.
  refuses(r8join(Raven(ward = "ICU", floor = 2L), p), "join_by_none")
  e <- refuses(
    r8join(v, Raven(Patient_ID = 1:2, age = c(40, 50))),
    "join_by_none"
  )
  expect_match(
    conditionMessage(e),
    "r8join(v, y = Raven(Patient_ID = 1:2, age = c(40, 50)), by = \"patient_id\", by_y = \"Patient_ID\")",
    fixed = TRUE
  )
  refuses(r8join(v, p, by_y = "patient_id"), "join_by_y_alone")
  refuses(r8join(v, readings, suffix_y = "_r"), "join_suffix_y_alone")
  e <- refuses(
    r8join(v, Raven(patient_id = c("a", "b"), n = 1:2)),
    "join_key_kinds"
  )
  expect_match(
    conditionMessage(e),
    "the join took as the name that `x` and `y` share, `patient_id`",
    fixed = TRUE
  )
  # A command prints its first message and counts the further calls;
  # verbosity 0 writes none.
  expect_null(command_end())
  out <- printed(
    for (i in 1:3) {
      r8join(v, p)
    }
  )
  expect_length(out, 3L)
  expect_identical(
    command_end(),
    paste0(
      "Keys taken by default in 2 further calls of `r8join()`. ",
      "[by_default_repeated]\n"
    )
  )
  expect_silent(r8join(v, p, verbosity = 0L))
  expect_null(command_end())
})

test_that("a left join keeps the type of x where each row of x appears once", {
  Visits <- declared(
    "Visits",
    list(
      patient_id = type_integer(min = 1L),
      sbp = column(type_double(min = 0, max = 400), unit = "mmHg")
    ),
    open = TRUE
  )
  Closed <- declared("Closed", list(patient_id = type_integer(min = 1L)))
  Patients <- declared(
    "Patients",
    list(
      patient_id = type_integer(min = 1L),
      age = column(type_double(min = 0), unit = "a", description = "Age.")
    )
  )
  v <- Visits(patient_id = c(1L, 1L, 2L, 5L), sbp = c(120, 135, 118, 141))
  p <- Patients(patient_id = c(1L, 2L, 4L), age = c(40, 50, 60))
  left <- types_changed(r8join(v, p, by = "patient_id"))
  expect_identical(class(left), class(v))
  facts <- r8columns(left)
  expect_identical(
    facts$type,
    c("integer [1, Inf)", "double [0, 400]", "double [0, Inf) or NA")
  )
  expect_identical(facts$unit, c(NA, "mmHg", "a"))
  expect_identical(facts$description[[3L]], "Age.")
  expect_identical(left$age, c(40, 40, 50, NA))
  # A relationship that lets a row of x match several rows of y, and a closed
  # type that admits no column of y, give a raven.
  many <- types_changed(
    r8join(v, p, by = "patient_id", relationship = "many_to_many")
  )
  expect_s3_class(many, "R8::Raven")
  expect_identical(r8columns(many)$type[[1L]], "integer [1, Inf)")
  closed <- types_changed(r8join(
    Closed(patient_id = 1:2),
    p,
    by = "patient_id"
  ))
  expect_s3_class(closed, "R8::Raven")
  # A semi and an anti join keep the identity of x.
  semi <- r8join(v, p, by = "patient_id", how = "semi")
  expect_identical(semi$sbp, c(120, 135, 118))
  expect_true(r8equal(r8join(v, p, by = "patient_id", how = "anti"), v[4L, ]))
  expect_identical(attr(semi, "r8_id"), attr(v, "r8_id"))
})

test_that("the key of a full join admits the keys of both tables", {
  A <- declared("KeysA", list(id = type_integer(min = 1L), a = type_double()))
  B <- declared(
    "KeysB",
    list(id = type_integer(min = 0L, max = 10L), b = type_double())
  )
  a <- A(id = c(1L, 2L), a = c(0.5, 1.5))
  b <- B(id = c(2L, 0L), b = c(3, 4))
  full <- types_changed(r8join(a, b, by = "id", how = "full"))
  expect_identical(full$id, c(1L, 2L, 0L))
  expect_identical(
    r8columns(full)$type,
    c("integer [0, Inf)", "double or NA", "double or NA")
  )
  # Every row of y matches: the key is that of x, and x's columns are whole.
  b2 <- B(id = 2L, b = 3)
  kept <- types_changed(r8join(
    a,
    b2,
    by = "id",
    how = "full",
    must_match = "y"
  ))
  expect_identical(
    r8columns(kept)$type,
    c("integer [1, Inf)", "double", "double or NA")
  )
})

test_that("the key of a right and a full join states the zone of x where y stores no zone", {
  at <- as.POSIXct("2026-01-01 08:00", "America/New_York") + c(0, 60, 120)
  unset <- at[2:3]
  attr(unset, "tzone") <- NULL
  x <- Raven(at = at[1:2], a = 1:2)
  y <- Raven(at = unset, b = 1:2)
  for (how in c("right", "full")) {
    z <- r8join(x, y, by = "at", how = how, verbosity = 0L)
    expect_identical(attr(z$at, "tzone"), "America/New_York", info = how)
    expect_identical(
      r8columns(z)$type[[1L]],
      "date-time in America/New_York or NA",
      info = how
    )
    expect_no_error(r8validate(z))
  }
})

test_that("the key of a right and a full join takes the key of y at the rows that only y has", {
  # The key of `x` is `1:4`, a compact sequence, which R holds in no array.
  x <- Raven(id = 1:4, v = c(0.5, 1.5, 2.5, 3.5))
  y <- Raven(id = c(9L, 2L, 7L), w = c(10, 20, 30))
  full <- r8join(x, y, by = "id", how = "full", verbosity = 0L)
  expect_identical(full$id, c(1:4, 9L, 7L))
  expect_identical(full$v, c(0.5, 1.5, 2.5, 3.5, NA, NA))
  expect_identical(full$w, c(NA, 20, NA, NA, 10, 30))
  right <- r8join(x, y, by = "id", how = "right", verbosity = 0L)
  expect_identical(right$id, c(2L, 9L, 7L))
  expect_identical(right$v, c(1.5, NA, NA))
  # A key of texts, in both forms of the writes of strings, on enough rows
  # that the threads gather blocks of texts ahead of R's thread.
  n <- 3000L
  a <- Raven(site = sprintf("s%04d", seq_len(n)), k = seq_len(n))
  b <- Raven(
    site = sprintf("s%04d", seq(2L, 2L * n, by = 2L)),
    w = as.double(seq_len(n))
  )
  for (form in c("api", "direct")) {
    with_opts(list(r8.string_writes = form), {
      full <- r8join(
        a,
        b,
        by = "site",
        how = "full",
        n_threads = 2L,
        verbosity = 0L
      )
      right <- r8join(a, b, by = "site", how = "right", verbosity = 0L)
    })
    expect_identical(
      full$site,
      sprintf("s%04d", c(seq_len(n), seq(n + 2L, 2L * n, by = 2L))),
      info = form
    )
    expect_identical(full$k, c(seq_len(n), rep(NA, n %/% 2L)), info = form)
    expect_identical(
      right$site,
      sprintf("s%04d", seq(2L, 2L * n, by = 2L)),
      info = form
    )
  }
})

test_that("a join notes the rules it keeps and leaves, under verbosity", {
  Visits <- declared(
    "RuledVisits",
    list(patient_id = type_integer(), sbp = type_double()),
    rules = list(rule(sbp > 50, id = "SBP_FLOOR"))
  )
  Patients <- declared(
    "RuledPatients",
    list(patient_id = type_integer(), age = type_double()),
    rules = list(rule(age >= 18, id = "ADULT"))
  )
  v <- Visits(patient_id = c(1L, 2L), sbp = c(120, 118))
  p <- Patients(patient_id = c(1L, 3L), age = c(40, 60))
  m <- expect_message(
    left <- types_changed(r8join(v, p, by = "patient_id")),
    class = "r8_rules"
  )
  expect_match(
    conditionMessage(m),
    "The join keeps 1 rule and leaves 1. [join_rules]",
    fixed = TRUE
  )
  expect_match(
    conditionMessage(m),
    "kept: rule `SBP_FLOOR` of `x`",
    fixed = TRUE
  )
  expect_match(conditionMessage(m), "left: rule `ADULT` of `y`", fixed = TRUE)
  expect_identical(names(r8rules(left)), "SBP_FLOOR")
  inner <- expect_message(
    r8join(v, p, by = "patient_id", how = "inner"),
    class = "r8_rules"
  )
  expect_message(
    right <- types_changed(r8join(v, p, by = "patient_id", how = "right")),
    class = "r8_rules"
  )
  expect_identical(names(r8rules(right)), "ADULT")
  full <- expect_message(
    types_changed(r8join(v, p, by = "patient_id", how = "full")),
    "keeps no rule and leaves 2 rules",
    class = "r8_rules"
  )
  expect_silent(r8join(v, p, by = "patient_id", verbosity = 0L))
  expect_silent(r8join(visits(), patients(), by = "patient_id"))
})

test_that("a semi and an anti join raise no message of rules, and their dry run lists the rules of y as not in the result", {
  # The lines of the print of a dry run, which the core composes.
  shown <- function(d) {
    op <- options(width = 80L, r8.table_style = "grid")
    on.exit(options(op))
    unclass(format(d))
  }
  x <- r8to_raven(
    Raven(id = 1:3, v = c(1, 2, 3)),
    rules = list(POS = rule(v > 0))
  )
  y <- r8to_raven(
    Raven(id = 2:4, w = c("a", "b", "c")),
    rules = list(Q = rule(w != "z"))
  )
  for (how in c("semi", "anti")) {
    expect_silent(z <- r8join(x, y, by = "id", how = how))
    expect_identical(names(r8rules(z)), "POS")
    d <- r8dry_run(r8join(x, y, by = "id", how = how))
    rules <- as.data.frame(d[["join"]][["rules"]])
    expect_identical(rules[["table"]], c("x", "y"), info = how)
    expect_identical(rules[["kept"]], c(TRUE, FALSE), info = how)
    expect_identical(
      utils::tail(shown(d), 2L),
      c("rules kept: POS of x", "rules not in the result: Q of y"),
      info = how
    )
  }
  # Every other join raises the message, and its print writes the rule of
  # `y` that the result leaves as left.
  expect_message(r8join(x, y, by = "id", how = "inner"), class = "r8_rules")
  command_end()
  expect_identical(
    utils::tail(shown(r8dry_run(r8join(x, y, by = "id", how = "full"))), 1L),
    "rules left: POS of x, Q of y"
  )
  # A column of `y` is `dropped` in a semi and an anti join alone, which drop
  # every column of `y`, a `y` of its keys alone included; the print reads
  # such a join from it.
  keys <- Raven(id = 2:4)
  for (how in c("left", "inner", "right", "full", "semi", "anti")) {
    columns <- as.data.frame(
      r8dry_run(r8join(x, keys, by = "id", how = how))[["columns"]]
    )
    of_y <- columns[["change"]][columns[["table"]] == "y"]
    if (how %in% c("semi", "anti")) {
      expect_identical(of_y, "dropped", info = how)
    } else {
      expect_false("dropped" %in% of_y, info = how)
    }
  }
})

test_that("a rule of y whose ID is taken takes a number, and an equal rule is held once", {
  of_visit <- function(...) {
    r8to_raven(
      data.frame(id = 1:3, sbp = c(120, 135, 128), dbp = c(80, 85, 90)),
      rules = list(ID = rule(id > 0L), BP = rule(dbp < sbp), ...)
    )
  }
  x <- of_visit(rule(sbp < 300, description = "sbp is below 300."))
  y <- of_visit()
  Visits <- declared(
    "NumberedVisits",
    list(id = type_integer(), sbp = type_double(), dbp = type_double()),
    open = TRUE,
    rules = list(BP = rule(dbp < sbp))
  )
  joined <- function(x, y, ...) {
    z <- r8join(x, y, by = "id", how = "inner", ..., verbosity = 0L)
    expect_no_error(r8validate(z))
    type <- if (inherits(z, "R8::Raven")) Raven else Visits
    expect_true(r8equal(r8from_json(type, r8to_json(z)), z))
    f <- tempfile(fileext = ".r8d")
    r8write(z, f, verbosity = 0L)
    expect_true(r8equal(r8read(f, verbosity = 0L), z))
    z
  }
  command_end()
  m <- expect_message(
    r8join(x, y, by = "id", how = "inner", suffix_y = "_2"),
    class = "r8_rules"
  )
  expect_match(
    conditionMessage(m),
    paste0(
      "The join keeps 4 rules. [join_rules]\n",
      "  kept: rule `ID` of `x`, rule `BP` of `x`, rule 3 of `x`, and rule `BP` of `y` as `BP_2`\n",
      "  held once: rule `ID` of `y`, equal to rule `ID` of `x`\n"
    ),
    fixed = TRUE
  )
  command_end()
  z <- joined(x, y, suffix_y = "_2")
  expect_identical(names(r8rules(z)), c("ID", "BP", "", "BP_2"))
  # The rule of `y` is checked under its ID in the result.
  e <- expect_error(z$dbp_2 <- c(80, 85, 200), class = "r8_value_error")
  expect_identical(e$problems$rule, "BP_2")
  # A second join takes the next number.
  expect_identical(
    names(r8rules(joined(z, y, suffix_y = "_3"))),
    c("ID", "BP", "", "BP_2", "BP_3")
  )
  # Without a suffix, and where the result keeps the type of `x`.
  sizes <- r8to_raven(
    data.frame(id = 1:3, height = c(1.6, 1.7, 1.8)),
    rules = list(BP = rule(height > 0))
  )
  expect_identical(
    names(r8rules(joined(x, sizes))),
    c("ID", "BP", "", "BP_2")
  )
  v <- Visits(id = 1:3, sbp = c(120, 135, 128), dbp = c(80, 85, 90))
  k <- joined(v, sizes)
  expect_identical(value_type(k), value_type(v))
  expect_identical(names(r8rules(k)), c("BP", "BP_2"))
  # The dry run gives each rule's ID in the result, and the rule of `x` that a
  # rule of `y` equals.
  d <- r8dry_run(r8join(x, y, by = "id", how = "inner", suffix_y = "_2"))
  expect_identical(
    as.data.frame(d$join$rules),
    data.frame(
      table = c("x", "x", "x", "y", "y"),
      position = c(1L, 2L, 3L, 1L, 2L),
      id = c("ID", "BP", NA, "ID", "BP"),
      kept = TRUE,
      id_to = c("ID", "BP", NA, "ID", "BP_2"),
      equal_to = c(NA, NA, NA, 1L, NA)
    )
  )
})

test_that("a join that changes column types lists them, with the rows that match none", {
  Patients <- declared(
    "TypedPatients",
    list(patient_id = type_integer(min = 1L), age = type_double(min = 0))
  )
  p <- Patients(patient_id = c(1L, 2L, 4L), age = c(40, 50, 60))
  v <- Raven(patient_id = c(1L, 2L, 3L), sbp = c(120, 118, 141))
  command_end()
  m <- expect_message(r8join(v, p, by = "patient_id"), class = "r8_types")
  expect_s3_class(m, "r8_info_join_types")
  expect_identical(m[["function_name"]], "R8::join")
  expect_identical(
    conditionMessage(m),
    paste0(
      "The join changes the type of 1 column. [join_types]\n",
      "  `age` of `y`: double [0, Inf) to double [0, Inf) or NA\n",
      "  1 row of `x` matches no row of `y`.\n",
      "  Suggestion: r8join(v, y = p, by = \"patient_id\", must_match = \"x\") ",
      "requires every row of `x` to match a row of `y`, and keeps the types;\n",
      "              r8join(v, y = p, by = \"patient_id\", how = \"inner\") keeps the rows ",
      "that match, and the types\n"
    )
  )
  # The types follow from the call: a join whose rows all match changes them
  # too, and says that every row matches.
  m <- expect_message(
    r8join(v[1:2, ], p, by = "patient_id"),
    "Every row of `x` matches a row of `y`.",
    fixed = TRUE,
    class = "r8_types"
  )
  # The key of a full join, and the columns of both tables.
  m <- expect_message(
    r8join(p, v, by = "patient_id", how = "full"),
    class = "r8_types"
  )
  expect_match(
    conditionMessage(m),
    "`patient_id`, a key: integer [1, Inf) to integer or NA",
    fixed = TRUE
  )
  expect_match(
    conditionMessage(m),
    "`age` of `x`: double [0, Inf) to double [0, Inf) or NA",
    fixed = TRUE
  )
  expect_match(
    conditionMessage(m),
    "1 row of `y` matches no row of `x`.",
    fixed = TRUE
  )
  expect_match(conditionMessage(m), "must_match = \"y\"", fixed = TRUE)
  expect_null(command_end())
  # A command prints its first message and counts the further calls.
  out <- printed(
    for (i in 1:3) {
      r8join(v, p, by = "patient_id")
    }
  )
  expect_length(out, 5L)
  expect_identical(
    command_end(),
    "Column types changed in 2 further calls of `r8join()`. [types_repeated]\n"
  )
  # A join that changes no type, and verbosity 0, write none.
  expect_silent(r8join(v[1:2, ], p, by = "patient_id", must_match = "x"))
  expect_silent(r8join(v, p, by = "patient_id", how = "inner"))
  expect_silent(r8join(v, p, by = "patient_id", verbosity = 0L))
  expect_silent(r8join(visits(), patients(), by = "patient_id", how = "full"))
  expect_null(command_end())
})

test_that("the dry run of a join gives its rows, columns, and matches, and builds no result", {
  v <- visits()
  p <- patients()
  command_end()
  # Without `by`, the dry run takes the shared names and writes no message:
  # the binding gives every count and position as R's integers, which the
  # value of `R8::Changes` holds without a conversion.
  d <- expect_silent(r8dry_run(r8join(v, p)))
  expect_s3_class(d, "R8::Changes")
  expect_identical(d$call, "r8join(v, p)")
  expect_identical(c(d$rows, d$rows_after), c(5L, 5L))
  ch <- as.data.frame(d$columns)
  expect_identical(ch$table, c("x", "x", "y", "y"))
  expect_identical(ch$column, c("patient_id", "sbp", "patient_id", "sex"))
  expect_identical(ch$change, c("kept", "kept", "merged", "kept"))
  j <- d$join
  expect_s3_class(j, "R8::JoinChanges")
  expect_true(j$by_default)
  expect_identical(
    as.data.frame(j$keys),
    data.frame(
      x = "patient_id",
      y = "patient_id",
      type_x = "integer or NA",
      type_y = "integer or NA"
    )
  )
  # The visit without a patient matches none; patient 1 has two visits, and
  # patient 4 none.
  expect_identical(
    c(j$rows_y, j$x_unmatched, j$x_several, j$y_unmatched, j$y_several),
    c(4L, 1L, 0L, 1L, 1L)
  )
  expect_identical(j$relationship_found, "many_to_one")
  expect_identical(j$result_type, "R8::Raven")
  expect_identical(nrow(j$rules), 0L)
  # No message of the dry run waits for the next call.
  expect_silent(r8select(v, "sbp"))
  expect_null(command_end())
  # The rows after are those of the join, of every kind.
  for (how in c("left", "inner", "right", "full", "semi", "anti")) {
    expect_identical(
      r8dry_run(r8join(v, p, by = "patient_id", how = how))$rows_after,
      nrow(r8join(v, p, by = "patient_id", how = how, verbosity = 0L)),
      info = how
    )
  }
  # A semi and an anti join drop the columns of `y`.
  semi <- as.data.frame(
    r8dry_run(r8join(v, p, by = "patient_id", how = "semi"))$columns
  )
  expect_identical(semi$change, c("kept", "kept", "dropped", "dropped"))
  expect_identical(semi$to[3:4], c(NA_character_, NA_character_))
  # `suffix_y` renames a column of `y`; a key of `y` under another name
  # merges into the key of `x`.
  readings <- Raven(id = c(1L, 2L), sbp = c(119, 121))
  r <- as.data.frame(
    r8dry_run(r8join(
      v,
      readings,
      by = "patient_id",
      by_y = "id",
      suffix_y = "_r"
    ))$columns
  )
  expect_identical(r$change, c("kept", "kept", "merged", "renamed"))
  expect_identical(r$to, c("patient_id", "sbp", "patient_id", "sbp_r"))
  # A table nested in the call's arguments runs; the outer call is dry run.
  n <- r8dry_run(r8join(r8select(v, "patient_id"), p, by = "patient_id"))
  expect_identical(
    as.data.frame(n$columns)$column,
    c("patient_id", "patient_id", "sex")
  )
  s <- r8dry_run(r8select(
    r8join(v, p, by = "patient_id", verbosity = 0L),
    "sex"
  ))
  expect_identical(
    as.data.frame(s$columns)$change,
    c("dropped", "dropped", "kept")
  )
  expect_null(s$join)
})

test_that("the suggestions of a refusal write the keys of the call as values", {
  v <- visits()
  twice <- Raven(pid = c(1L, 2L, 2L), sex = factor(c("f", "m", "m")))
  e <- refuses(
    r8join(v, twice, by = "patient_id", by_y = "pid"),
    "join_relationship"
  )
  expect_match(
    conditionMessage(e),
    'r8join(v, y = twice, by = "patient_id", by_y = "pid", relationship = "many_to_many")',
    fixed = TRUE
  )
  e <- refuses(
    r8join(v, patients(), by = "patient_id", must_match = "x"),
    "join_must_match"
  )
  expect_match(
    conditionMessage(e),
    'r8join(v, y = patients(), by = "patient_id", how = "anti")',
    fixed = TRUE
  )
  # Tables whose names are of one character each suggest no pair of them.
  e <- refuses(r8join(Raven(k = 1:2, a = 1:2), Raven(z = 1:2)), "join_by_none")
  expect_length(e$suggestions, 1L)
})

test_that("a dry run refuses as the join refuses, and gives the types, the result's type, and the rules", {
  v <- visits()
  p <- patients()
  refuses(
    r8dry_run(r8join(v, p, by = "patient_id", relationship = "one_to_one")),
    "join_relationship"
  )
  refuses(
    r8dry_run(r8join(v, p, by = "patient_id", must_match = "x")),
    "join_must_match"
  )
  refuses(r8dry_run(r8join(v, p, by = "age")), "join_key_unknown")
  Visits <- declared(
    "DryVisits",
    list(patient_id = type_integer(min = 1L), sbp = type_double()),
    rules = list(rule(sbp > 50, id = "SBP_FLOOR")),
    open = TRUE
  )
  Patients <- declared(
    "DryPatients",
    list(patient_id = type_integer(min = 1L), age = type_double(min = 0)),
    rules = list(rule(age >= 18, id = "ADULT"))
  )
  tv <- Visits(patient_id = c(1L, 2L, 2L), sbp = c(120, 118, 131))
  tp <- Patients(patient_id = c(1L, 3L), age = c(40, 60))
  # A left join of a many-to-one relationship keeps the open type of `x` and
  # its rules, fills the columns of `y`, and leaves the rules of `y`.
  d <- r8dry_run(r8join(tv, tp, by = "patient_id"))
  ch <- as.data.frame(d$columns)
  expect_identical(ch$change, c("kept", "kept", "merged", "retyped"))
  expect_identical(
    ch$type_to[[4L]],
    "double [0, Inf) or NA"
  )
  expect_identical(d$join$result_type, value_type(tv))
  expect_match(d$join$result_type, "::DryVisits", fixed = TRUE)
  expect_identical(
    as.data.frame(d$join$rules),
    data.frame(
      table = c("x", "y"),
      position = c(1L, 1L),
      id = c("SBP_FLOOR", "ADULT"),
      kept = c(TRUE, FALSE),
      id_to = c("SBP_FLOOR", NA),
      equal_to = c(NA_integer_, NA_integer_)
    )
  )
  # A full join is a raven, fills the columns of both tables outside the key,
  # whose cells come from either table, and keeps no rule.
  f <- r8dry_run(r8join(tv, tp, by = "patient_id", how = "full"))
  fc <- as.data.frame(f$columns)
  expect_identical(fc$change, c("kept", "retyped", "merged", "retyped"))
  expect_identical(fc$type_to[1:2], c("integer [1, Inf)", "double or NA"))
  expect_identical(f$rows_after, 4L)
  expect_identical(f$join$result_type, "R8::Raven")
  expect_identical(f$join$rules$kept, c(FALSE, FALSE))
  expect_identical(f$join$relationship_found, "one_to_one")
  # Each row of `x` that matches two rows of `y` makes the relationship found
  # one-to-many.
  tp2 <- Patients(patient_id = c(1L, 1L), age = c(40, 41))
  expect_identical(
    r8dry_run(r8join(
      tv,
      tp2,
      by = "patient_id",
      relationship = "many_to_many"
    ))$join$relationship_found,
    "one_to_many"
  )
})

test_that("the plan of a join states its stages and the facts of its data", {
  v <- visits()
  p <- patients()
  command_end()
  # Without `by`, the plan takes the shared names and writes no message.
  plan <- expect_silent(r8explain(r8join(v, p)))
  expect_null(command_end())
  expect_s3_class(plan, "r8_plan")
  expect_identical(plan$engine, "rust")
  st <- as.data.frame(plan)
  expect_identical(
    st$stage,
    c("check", "encode", "match", "verify", "pair", "gather", "assemble")
  )
  expect_identical(st$engine, c("r", rep("rust", 5L), "r"))
  expect_identical(st$inputs, c("", paste0("s", 2:7)))
  expect_true(all(st$status == "pending"))
  expect_identical(st$label[2:4], c("by patient_id", "left", "many_to_one"))
  meta <- plan$nodes[[1L]]$meta
  expect_identical(meta$call, "r8join(v, p)")
  # 5 visits and 4 patients; the visit without a patient matches none.
  expect_identical(
    c(meta$rows, meta$rows_y, meta$rows_after, meta$unmatched, meta$columns),
    c(5L, 4L, 5L, 1L, 3L)
  )
  expect_identical(meta$rows_after, nrow(r8join(v, p, verbosity = 0L)))
  expect_identical(meta$index, "direct")
  expect_identical(
    plan$headline,
    "r8join(): left join by patient_id, 5 rows of x and 4 of y, 5 rows after, in Rust"
  )
  expect_match(
    format(plan, "mermaid"),
    "match left, direct index",
    fixed = TRUE
  )
  # The hash covers the keys that the call takes, from `by` or by default, and
  # each argument.
  hash <- function(plan) plan$nodes[[1L]]$meta$plan_hash
  expect_identical(
    hash(r8explain(r8join(v, p, by = "patient_id"))),
    hash(plan)
  )
  expect_false(identical(
    hash(r8explain(r8join(v, p, how = "inner"))),
    hash(plan)
  ))
  # `verify` is a stage where the call checks a match.
  stages <- function(plan) as.data.frame(plan)$stage
  expect_false(
    "verify" %in% stages(r8explain(r8join(v, p, relationship = "many_to_many")))
  )
  expect_false("verify" %in% stages(r8explain(r8join(v, p, how = "semi"))))
  seen <- Raven(patient_id = c(3L, 1L, 2L), sex = factor(c("m", "f", "m")))
  checked <- r8explain(r8join(
    v,
    seen,
    relationship = "many_to_many",
    must_match = "y"
  ))
  expect_identical(as.data.frame(checked)$label[[4L]], "must_match y")
})

test_that("a plan refuses as the join refuses, after the checks of r8join()", {
  v <- visits()
  p <- patients()
  twice <- Raven(patient_id = c(1L, 2L, 2L), sex = factor(c("f", "m", "m")))
  refuses(
    r8explain(r8join(v, twice, by = "patient_id")),
    "join_relationship"
  )
  refuses(r8explain(r8join(v, p, by = "id")), "join_key_unknown")
  # The checks of the arguments of r8join() run before the plan.
  expect_error(
    r8explain(r8join(v, p, how = "outer")),
    class = "r8_argument_error"
  )
  expect_error(r8explain(r8join(v, p, "patient_id")), class = "r8_error")
  # The body of r8join() holds no test of a dry run or of a plan: the two
  # call its companions.
  expect_false(any(grepl("dry_running|explaining", deparse(body(r8join)))))
})

test_that("a benchmark of joins records the plan of each run with its times", {
  v <- visits()
  p <- patients()
  b <- r8bench({
    a <- r8join(v, p, verbosity = 0L)
    r8join(
      a,
      p,
      how = "inner",
      suffix_y = "_2",
      by = "patient_id",
      verbosity = 0L
    )
  })
  expect_length(b$plans, 2L)
  calls <- vapply(b$plans, function(plan) plan$nodes[[1L]]$meta$call, "")
  expect_identical(
    calls,
    c(
      "r8join(v, p, verbosity = 0L)",
      "r8join(a, p, how = \"inner\", suffix_y = \"_2\", by = \"patient_id\", verbosity = 0L)"
    )
  )
  st <- as.data.frame(b$plans[[1L]])
  expect_true(all(st$status == "completed"))
  # Each stage starts where the one before ends.
  expect_identical(st$t_start[[1L]], 0)
  expect_identical(st$t_start[-1L], st$t_end[-nrow(st)])
  expect_true(all(st$busy >= 0))
  root <- b$plans[[1L]]$nodes[[1L]]
  expect_identical(root$status, "completed")
  expect_identical(root$t_end, st$t_end[[nrow(st)]])
  # The plan of a run is the plan of the call, with its times.
  bare <- function(plan) {
    lapply(plan$nodes, function(n) {
      n[c("status", "t_start", "t_end")] <- NULL
      n$meta[c("busy", "call", "r8_version", "platform")] <- NULL
      n
    })
  }
  expect_identical(
    bare(b$plans[[1L]]),
    bare(r8explain(r8join(v, p, verbosity = 0L)))
  )
  expect_identical(b$where$engine, "rust")
  expect_identical(b$size$rows, 5)
  # A join in the arguments of a join has a plan of its own, which ends
  # first; a dry run and a plan record none.
  nested <- r8bench(r8join(
    r8join(v, p, verbosity = 0L),
    p,
    by = "patient_id",
    suffix_y = "_2",
    verbosity = 0L
  ))
  expect_identical(
    vapply(nested$plans, function(plan) plan$nodes[[1L]]$meta$rows_y, 0L),
    c(4L, 4L)
  )
  expect_length(r8bench(r8explain(r8join(v, p)))$plans, 0L)
  expect_length(r8bench(r8dry_run(r8join(v, p)))$plans, 0L)
})

test_that("a benchmark records a refused join to its refusal, and a join that ended before its result", {
  v <- visits()
  p <- patients()
  b <- r8bench(try(
    r8join(v, p, relationship = "one_to_one", verbosity = 0L),
    silent = TRUE
  ))
  st <- as.data.frame(b$plans[[1L]])
  expect_identical(
    st$status,
    c(rep("completed", 3L), "failed", rep("pending", 3L))
  )
  expect_identical(b$plans[[1L]]$nodes[[5L]]$meta$code, "join_relationship")
  expect_no_match(b$plans[[1L]]$nodes[[5L]]$meta$message, "[", fixed = TRUE)
  expect_identical(b$plans[[1L]]$nodes[[1L]]$status, "failed")
  # A handler stops the call at its message, after the result is built: the
  # plan holds the run, and the call failed.
  stopped <- function() {
    try(
      withCallingHandlers(r8join(v, p), message = function(m) stop("stopped")),
      silent = TRUE
    )
  }
  b <- r8bench({
    stopped()
    r8join(v, p, verbosity = 0L)
  })
  expect_identical(
    vapply(b$plans, function(plan) plan$nodes[[1L]]$status, ""),
    c("failed", "completed")
  )
  expect_identical(
    as.data.frame(b$plans[[1L]])$status,
    c(rep("completed", 6L), "pending")
  )
  expect_identical(
    vapply(
      r8bench(stopped())$plans,
      function(plan) plan$nodes[[1L]]$status,
      ""
    ),
    "failed"
  )
})

test_that("a join that a map's typed function calls has no plan of its own", {
  op <- options(r8.namespace = "joins")
  on.exit(options(op))
  v <- visits()
  p <- patients()
  joined_sum <- new_function(
    "joined_sum",
    function(x = arg(type_vec(type_double()))) {
      r8join(v, p, verbosity = 0L)
      sum(x)
    },
    return_type = type_double()
  )
  m <- Raven(g = c(1L, 1L, 2L), value = c(1, 2, 3))
  b <- r8bench(r8map(m, joined_sum, by = "g", verbosity = 0L))
  expect_length(b$plans, 1L)
  expect_identical(b$plans[[1L]]$nodes[[1L]]$kind, "R8::map")
})

test_that("texts of other encodings and compact sequences meet as keys", {
  e_utf8 <- "\u00e9t\u00e9"
  e_latin1 <- iconv(e_utf8, "UTF-8", "latin1")
  x <- Raven(id = c("a", e_utf8, "b"), n = 1:3)
  y <- Raven(id = c(e_latin1, "a"), w = c(10, 20))
  expect_identical(r8join(x, y, by = "id")$w, c(20, 10, NA))
  # A text of `x` in Latin-1 that matches no string of `y` by R's object
  # matches the same text in UTF-8.
  x <- Raven(id = c("a", e_latin1, "b"), n = 1:3)
  y <- Raven(id = c(e_utf8, "a"), w = c(10, 20))
  expect_identical(r8join(x, y, by = "id")$w, c(20, 10, NA))
  expect_identical(r8join(x, y, by = "id", how = "anti")$n, 3L)
  big <- Raven(id = seq_len(1000L), v = as.double(seq_len(1000L)))
  small <- Raven(id = c(1000L, 3L), w = c(1, 2))
  out <- r8join(big, small, by = "id", how = "inner")
  expect_identical(out$id, c(3L, 1000L))
  expect_identical(out$w, c(2, 1))
})

test_that("texts in the native encoding and in Latin-1 match the same texts in UTF-8, also where R collects while the keys are read", {
  skip_if_not(l10n_info()[["UTF-8"]])
  texts <- paste0("\u00e9t\u00e9", 1:40)
  native <- function(s) {
    Encoding(s) <- "unknown"
    s
  }
  latin1 <- iconv(texts, "UTF-8", "latin1")
  utf8 <- enc2utf8(texts)
  y <- Raven(
    id = c(native(texts[1:20]), latin1[21:40], "a"),
    w = as.double(1:41)
  )
  x <- Raven(id = c(rev(utf8), "a", "b", native(texts[3])), n = 1:43)
  expected <- c(40:1, 41, NA, 3)
  expect_identical(
    r8join(x, y, by = "id", verbosity = 0L)$w,
    as.double(expected)
  )
  expect_identical(r8join(y, x, by = "id", how = "semi")$w, as.double(1:41))
  expect_identical(r8join(x, y, by = "id", how = "anti")$n, 42L)
  # Each collection while the keys of `y` are read frees what nothing holds:
  # the strings that the join makes in UTF-8 stay held until it returns, so
  # that no address of a freed string becomes the key of another text.
  gctorture(TRUE)
  out <- r8join(x, y, by = "id", verbosity = 0L)
  gctorture(FALSE)
  expect_identical(out$w, as.double(expected))
})

test_that("the result is the same for any number of threads", {
  n <- 50000L
  x <- Raven(
    id = rep(seq_len(n %/% 2L), 2L),
    g = rep(c("a", "b", "c", "d"), length.out = n),
    v = as.double(seq_len(n))
  )
  y <- Raven(
    id = c(seq(1L, n, by = 3L), n + 1L),
    w = as.double(seq_along(c(seq(1L, n, by = 3L), n + 1L)))
  )
  for (how in c("left", "full", "semi", "anti")) {
    one <- r8join(x, y, by = "id", how = how, n_threads = 1L)
    two <- r8join(x, y, by = "id", how = how, n_threads = 2L)
    expect_true(r8equal(one, two), info = how)
  }
})

test_that("a join that needs more memory than the setting memory_limit is refused by the call, its dry run, and its plan", {
  v <- Raven(id = rep(1:3, each = 2L), sbp = as.double(1:6))
  p <- Raven(id = 1:3, age = c(50, 60, 70))
  call <- function() r8join(v, p, by = "id", verbosity = 0L)
  with_opts(list(r8.memory_limit = 50), {
    e <- refuses(call(), "join_memory")
    msg <- conditionMessage(e)
    expect_match(
      msg,
      "The join needs about [0-9]+ B of memory, more than the 50 B that the setting \"memory_limit\" admits\\."
    )
    expect_match(
      msg,
      "for the match of the rows of `x` and `y`; 6 rows of `x`",
      fixed = TRUE
    )
    refuses(r8dry_run(r8join(v, p, by = "id")), "join_memory")
    refuses(r8explain(r8join(v, p, by = "id")), "join_memory")
  })
  # A result of more rows than its match needs memory for its columns.
  vm <- Raven(id = rep(1:3, each = 20L), sbp = as.double(1:60))
  pm <- Raven(id = rep(1:3, each = 20L), age = as.double(1:60))
  with_opts(list(r8.memory_limit = 8000), {
    e <- refuses(
      r8join(vm, pm, by = "id", relationship = "many_to_many", verbosity = 0L),
      "join_memory"
    )
    msg <- conditionMessage(e)
    expect_match(msg, "for the result's columns", fixed = TRUE)
    expect_match(
      msg,
      "1,200 rows of the result from the 60 rows of `x`",
      fixed = TRUE
    )
  })
  with_opts(list(r8.memory_limit = Inf), {
    expect_identical(call()$age, c(50, 50, 60, 60, 70, 70))
  })
})

test_that("a join that needs more than half the limit runs with the message memory_share, which verbosity 0 silences", {
  v <- Raven(id = rep(1:3, each = 2L), sbp = as.double(1:6))
  p <- Raven(id = 1:3, age = c(50, 60, 70))
  call <- function(verbosity = 1L) {
    r8join(v, p, by = "id", n_threads = 2L, verbosity = verbosity)
  }
  with_opts(list(r8.memory_limit = ceiling(1.5 * need_of(call))), {
    m <- expect_message(call(), class = "r8_cost")
    expect_s3_class(m, "r8_info_memory_share")
    expect_identical(m[["function_name"]], "R8::join")
    expect_match(
      conditionMessage(m),
      "`r8join()` allocates about",
      fixed = TRUE
    )
    expect_silent(call(0L))
    expect_null(command_end())
  })
})

test_that("rtemis's dt_merge() of four kinds is r8join() of four kinds", {
  # dt_merge(left, right, on, how) of rtemis calls merge() with all.x and
  # all.y; r8join() keeps the order of x, where merge() sorts by the key.
  left <- Raven(
    id = c(3L, 1L, 2L, 5L),
    a = c("c", "a", "b", "e")
  )
  right <- Raven(id = c(2L, 3L, 4L), b = c(20, 30, 40))
  ordered <- function(d) {
    d <- d[order(d[["id"]], d[["a"]], d[["b"]]), c("id", "a", "b")]
    rownames(d) <- NULL
    d
  }
  kinds <- list(
    left = c(TRUE, FALSE),
    right = c(FALSE, TRUE),
    inner = c(FALSE, FALSE),
    full = c(TRUE, TRUE)
  )
  for (how in names(kinds)) {
    all <- kinds[[how]]
    base <- merge(
      r8to_data_frame(left),
      r8to_data_frame(right),
      by = "id",
      all.x = all[[1L]],
      all.y = all[[2L]]
    )
    joined <- r8to_data_frame(r8join(left, right, by = "id", how = how))
    expect_identical(ordered(joined), ordered(base), info = how)
  }
})

scenario(
  "F39",
  "a lookup whose table repeats a key is refused, naming the key and its rows",
  situation = "A user adds each patient's sex to a table of visits by joining a table of patients on the patient's ID; a data entry error has put one patient in the table of patients twice.",
  risk = "The join pairs each of that patient's visits with both rows, so the visits are counted twice in every later summary, and nothing in the result says so.",
  result = "r8join() takes each row of x to match one row of y at most, by default (relationship = \"many_to_one\"), and refuses the join, naming the key and the rows of y that hold it; relationship = \"many_to_many\" states that repeats are expected.",
  code = {
    v <- visits()
    p <- Raven(patient_id = c(1L, 2L, 2L), sex = factor(c("f", "m", "m")))
    e <- refuses(r8join(v, p, by = "patient_id"), "join_relationship")
    expect_match(conditionMessage(e), "patient_id", fixed = TRUE)
    out <- r8join(v, p, by = "patient_id", relationship = "many_to_many")
    expect_identical(nrow(out), 6L)
  }
)

scenario(
  "F40",
  "merge() of a table is refused, naming r8join()",
  situation = "A user who knows base R joins two R8 tables with merge(), as for data frames.",
  risk = "merge() gives a data frame: the column types, units, and rules are gone, the rows are sorted by the key, and the rows that match nothing are dropped unless the user remembers all.x, with no message.",
  result = "merge() of an R8 table is an error that names r8join(), which keeps the order of x, the types, and the facts, and states which rules the result keeps.",
  code = {
    e <- refuses(merge(visits(), patients()), "merge_of_table")
    expect_match(conditionMessage(e), "r8join()", fixed = TRUE)
  }
)

scenario(
  "F41",
  "a join without by names the keys it takes and counts the rows that match",
  situation = "A user joins a table of visits to a table of readings with r8join(visits, readings), without by; besides the patient's ID, both tables hold a column of systolic pressure, sbp.",
  risk = "The join takes every shared name as a key, the pressure included, so a visit matches only a reading of the same pressure: most visits match none and take missing cells, with no message.",
  result = "One message names patient_id and sbp as the keys that the call took, counts the rows of x that match, and gives the call that states the keys; by = \"patient_id\" with suffix_y joins by the patient alone.",
  code = {
    v <- visits()
    readings <- Raven(patient_id = c(1L, 2L, 3L), sbp = c(122, 118, 140))
    m <- expect_message(r8join(v, readings), class = "r8_default")
    expect_match(conditionMessage(m), "by `patient_id` and `sbp`", fixed = TRUE)
    expect_match(
      conditionMessage(m),
      "matched: 1 of 5 rows of `x`",
      fixed = TRUE
    )
    out <- r8join(v, readings, by = "patient_id", suffix_y = "_r")
    expect_identical(out$sbp_r, c(122, 122, 118, 140, NA))
  }
)

scenario(
  "F42",
  "a dry run of a join gives its rows and its matches before it runs",
  situation = "Before joining a table of visits to a table of patients, a user wants to know how many rows the result will have, how many visits match no patient, and whether the call passes its checks.",
  risk = "The user learns these by running the join and inspecting its result: a key that matches few rows leaves most visits with missing cells, and a key that a table repeats multiplies the rows, each found only after the join and only if the user counts.",
  result = "r8dry_run(r8join(...)) matches the keys and runs every check of the call without building the result: it gives the rows after, the visits that match no patient, the patients that several visits match, the strictest relationship that the matches satisfy, and each column's type after; a call that the join refuses is refused by the dry run with the same error.",
  code = {
    v <- visits()
    p <- patients()
    d <- r8dry_run(r8join(v, p, by = "patient_id"))
    expect_identical(d$rows_after, 5L)
    expect_identical(c(d$join$x_unmatched, d$join$y_several), c(1L, 1L))
    expect_identical(d$join$relationship_found, "many_to_one")
    twice <- Raven(patient_id = c(1L, 2L, 2L), sex = factor(c("f", "m", "m")))
    refuses(r8dry_run(r8join(v, twice, by = "patient_id")), "join_relationship")
  }
)

scenario(
  "A20",
  "a left join keeps the rules of x and says that it leaves those of y",
  situation = "A user joins visits, whose type requires a systolic pressure above 50, to patients, whose type requires an adult, and keeps every visit, including those of patients the table of patients lacks.",
  risk = "The result claims the rule of adults for rows whose age is missing, so a later check fails on rows the user never wrote; or the rules are dropped without a word, and a later write of a pressure of 0 passes.",
  result = "The result keeps the rule of the visits, whose rows it holds whole, and leaves the rule of the patients; one message names both, with r8rules() and r8to_raven(x, rules = ) to review and set them.",
  code = {
    Visits <- declared(
      "ScenarioVisits",
      list(patient_id = type_integer(), sbp = type_double()),
      rules = list(rule(sbp > 50, id = "SBP_FLOOR"))
    )
    Patients <- declared(
      "ScenarioPatients",
      list(patient_id = type_integer(), age = type_double()),
      rules = list(rule(age >= 18, id = "ADULT"))
    )
    v <- Visits(patient_id = c(1L, 2L), sbp = c(120, 118))
    p <- Patients(patient_id = 1L, age = 40)
    m <- expect_message(
      out <- types_changed(r8join(v, p, by = "patient_id")),
      class = "r8_rules"
    )
    expect_match(conditionMessage(m), "left: rule `ADULT` of `y`", fixed = TRUE)
    expect_identical(out$age, c(40, NA))
    expect_identical(names(r8rules(out)), "SBP_FLOOR")
  }
)

scenario(
  "A21",
  "the columns a join fills with missing cells take the optional form of their types",
  situation = "A user joins visits to a table of patients whose age the type declares as a number from 0, and some visits are of patients the table lacks.",
  risk = "The result's age column holds missing cells while its type says that every cell is a number, so a later check or a writer that trusts the type fails on cells the user did not write.",
  result = "The column of age takes the type double or NA from 0: it keeps its bound for the cells present and admits the missing ones. One message lists the column with its two types, counts the visits that match no patient, and names must_match and how = \"inner\", which keep the type; a join whose must_match requires every visit to match keeps the type as declared, without a message.",
  code = {
    Patients <- declared(
      "ScenarioAges",
      list(patient_id = type_integer(), age = type_double(min = 0))
    )
    p <- Patients(patient_id = c(1L, 2L), age = c(40, 50))
    m <- expect_message(
      out <- r8join(visits(), p, by = "patient_id"),
      class = "r8_types"
    )
    expect_match(
      conditionMessage(m),
      "`age` of `y`: double [0, Inf) to double [0, Inf) or NA",
      fixed = TRUE
    )
    expect_match(
      conditionMessage(m),
      "2 rows of `x` match no row of `y`.",
      fixed = TRUE
    )
    expect_identical(r8columns(out)$type[[3L]], "double [0, Inf) or NA")
    v <- Raven(patient_id = c(1L, 2L), sbp = c(120, 118))
    kept <- expect_silent(r8join(v, p, by = "patient_id", must_match = "x"))
    expect_identical(r8columns(kept)$type[[3L]], "double [0, Inf)")
  }
)

scenario(
  "F54",
  "two visits joined side by side keep the check of each",
  situation = "A user has one table for each of two visits. Each table checks that the diastolic pressure is below the systolic, under the name `BP`. The user joins them by patient, to compare the visits, and saves the result.",
  risk = "A result with two checks of one name cannot be saved, or the second check is lost and a wrong pressure of the second visit passes.",
  result = "The result holds both checks, the second as `BP_2` over the columns of the second visit, and a message says so. A wrong pressure of the second visit is refused under that name, and the file is read again as the same table.",
  code = {
    visit <- function(sbp, dbp) {
      r8to_raven(
        data.frame(id = 1:2, sbp = sbp, dbp = dbp),
        rules = list(BP = rule(dbp < sbp))
      )
    }
    command_end()
    expect_message(
      both <- r8join(
        visit(c(120, 135), c(80, 85)),
        visit(c(118, 131), c(78, 84)),
        by = "id",
        how = "inner",
        suffix_y = "_v2"
      ),
      "rule `BP` of `y` as `BP_2`",
      fixed = TRUE
    )
    expect_error(both$dbp_v2 <- c(78, 184), "BP_2", fixed = TRUE)
    f <- tempfile(fileext = ".r8d")
    r8write(both, f, verbosity = 0L)
    expect_true(r8equal(r8read(f, verbosity = 0L), both))
  }
)
