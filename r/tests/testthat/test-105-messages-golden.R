# test-105-messages-golden.R
# ::R8::
# 2026- EDG rtemis.org

# The golden file of R8's messages: each sample of `fixtures/messages.rds`, a
# key, its facts, and its severity as R8's own calls of `r8_message()` gave
# them in a run of these tests, renders as `fixtures/messages.txt` holds it.
# The file holds no R8 value, whose record a change of R8's format makes
# unreadable: a fact that held one names it (class `r8_golden_build`), and
# `golden_builds()` builds it by R8's calls when the test runs.
# `R8_UPDATE_MESSAGES=true` writes the file from the current renderings. Each
# call that a suggestion of the file holds is a call that R8 accepts.
# spec: R8/cleanup#the-golden-file-of-messages

# The lines of one sample: its key and severity, then the record's classes,
# kind, and message, and the fields of each suggestion beside its text, or
# the binding's refusal of the call.
message_golden <- function(sample) {
  head <- paste0("## ", sample[["key"]], " (", sample[["severity"]], ")")
  v <- tryCatch(
    r8_message(sample[["key"]], sample[["facts"]], sample[["severity"]]),
    error = function(e) e
  )
  if (inherits(v, "error")) {
    return(c(head, paste0("refused: ", conditionMessage(v)), ""))
  }
  calls <- unlist(lapply(v[["suggestions"]], function(s) {
    rest <- s[setdiff(names(s), c("text", "gloss"))]
    if (length(rest)) {
      paste0(
        "suggestion: ",
        paste(deparse(rest, width.cutoff = 500L), collapse = " ")
      )
    }
  }))
  c(
    head,
    paste0("class: ", paste(v[["class"]], collapse = " ")),
    paste0("kind: ", v[["kind"]] %||% ""),
    strsplit(v[["message"]], "\n", fixed = TRUE)[[1L]],
    calls,
    ""
  )
}

# The R8 values of the samples, by the name that a sample's fact gives in
# place of the value, each built by R8's calls: a table as a raven of its
# columns and units, and a value of a declared type under the declaration of
# the test that recorded it. The messages of these samples read a value's type
# name, columns, and cells, which these values hold as the recorded ones do.
# The declarations enter the session's registry; the caller saves and restores
# it around this call.
golden_builds <- function() {
  folds <- declare_in("maps", {
    Fold <- new_struct("Fold", fields = list(rows = type_vec(type_integer())))
    list(one = Fold(rows = 1:2), two = Fold(rows = 3:4))
  })
  ty19 <- declare_in("ty19", new_struct("B"))
  cv1 <- declare_in("cv1", {
    new_struct("Range", fields = list(lo = type_double(), hi = type_double()))
  })
  dose <- declare_in("demo", {
    new_struct(
      "DoseR",
      fields = list(
        mg = field(
          type_option(type_double(min = 0)),
          context = TRUE,
          unit = "mg"
        ),
        g = field(
          type_option(type_double()),
          compute = calc(mg / 1000),
          unit = "g"
        ),
        kg = field(
          type_option(type_double()),
          compute = calc(g / 1000),
          unit = "kg"
        ),
        model = field(type_option(host_class("lm")), context = TRUE)
      )
    )
  })
  rp2 <- declare_in("rp2", {
    new_struct(
      "Range",
      fields = list(
        lo = type_double(),
        hi = type_double(),
        tag = type_character()
      )
    )
  })
  rp3 <- declare_in("rp3", new_enum("Other", variants = list(Z = variant())))
  visits <- data.frame(
    id = c(1L, 2L, 2L, 4L, 5L),
    age = c(40, 152, NA, 17, 61),
    sbp = c(120, 118, 155, NA, 110),
    dbp = c(80, 130, 95, 70, 0),
    ward = c("ED", "ICU", NA, "ED", "hall"),
    stay = as.Date("2026-01-01") + c(1, 2, NA, 4, 5)
  )
  Visits <- declare_in("chk5", {
    new_table_type(
      "Visits",
      columns = list(
        id = column(type_integer(min = 1), unique = TRUE),
        age = type_option(type_double(min = 0, max = 130)),
        sbp = type_option(type_double(min = 0)),
        dbp = type_double(min = 0),
        ward = type_factor(c("ED", "ICU"))
      ),
      open = TRUE,
      rules = list(rule(dbp < sbp, id = "PRESSURES"), rule(ward == "ED"))
    )
  })
  Doses <- declare_in("unit8", {
    new_table_type(
      "Doses",
      columns = list(
        id = column(type_integer()),
        dose = column(type_double(min = 0), unit = "mg", required = FALSE),
        weight = column(type_double(), unit = "kg", required = FALSE),
        site = column(type_character(), required = FALSE)
      ),
      open = TRUE
    )
  })
  doses_kg <- r8set(Raven(id = 1:2, dose = c(60, 70)), unit = c(dose = "kg"))
  list(
    folds = folds,
    ty19_b = ty19(),
    cv1_range = cv1(lo = 0, hi = 1),
    dose_pending = dose(),
    rp2_range = rp2(lo = 1, hi = 2, tag = "c"),
    rp3_other_z = rp3@Z,
    report_type_and_rule = r8check(
      visits,
      type = Visits,
      rules = list(young = rule(age < 100))
    ),
    report_adult = r8check(
      visits,
      rules = list(
        adult = rule(age >= 18, description = "Patients are adults."),
        mean_age = rule(mean(dbp) > 10)
      )
    ),
    report_typo = r8check(visits, rules = list(typo = rule(agee > 1))),
    report_unit = r8check(doses_kg, type = Doses, rules = list(rule(dose > 0))),
    doses_kg = doses_kg,
    vitals = r8set(
      r8to_raven(data.frame(
        ward = factor(
          c(
            "ICU",
            "Cardiology",
            "ICU",
            "Oncology",
            "Cardiology",
            NA,
            "ICU",
            "Oncology"
          ),
          levels = c("ICU", "Cardiology", "Oncology")
        ),
        sex = c("F", "M", "M", "F", "F", "M", "F", "M"),
        age = c(71L, 58L, 64L, 49L, 77L, 35L, 82L, 60L),
        weight = c(62, 88, 79, 55, 70, 92, 58, 81),
        height = c(1.5, 2, 1.75, 1.5, 1.25, 2, 1.5, 1.75),
        sbp = c(142, 128, NA, 118, 151, 122, 160, NA),
        day = as.Date(c(
          "2020-01-03",
          "2020-01-01",
          "2020-01-02",
          NA,
          "2020-01-05",
          "2020-01-04",
          "2020-01-07",
          "2020-01-06"
        ))
      )),
      unit = c(age = "year", weight = "kg", height = "m", sbp = "mmHg")
    ),
    keys_sum_first = r8to_raven(data.frame(k = c(0.1 + 0.2, 0.3), v = c(1, 2))),
    keys_sum_last = r8to_raven(data.frame(k = c(0.3, 0.1 + 0.2), v = c(1, 2))),
    one_row = r8to_raven(data.frame(
      t = as.POSIXct("2026-12-01 10:00:00", tz = "UTC"),
      d = as.Date("2026-12-01"),
      s = "a\"b",
      n = NA_integer_,
      v = 2
    )),
    groups_ka = r8to_raven(data.frame(
      g = rep(1:3, each = 2L),
      k = rep(c("a", "b"), 3L),
      a = c(1, 2, 3, 4, 5, 6)
    )),
    combos = r8to_raven(data.frame(
      combo = rep(1:20, each = 10L),
      v = rep(c(0, 1), c(190L, 10L))
    )),
    arms = r8to_raven(data.frame(
      site = c("u", "u", "v", "v"),
      arm = factor(c("a", NA, "b", "b"), levels = c("a", "b"))
    )),
    seen = r8to_raven(data.frame(
      seen = structure(
        c(1710032400000000, 1710037800000000, NA, 1719835200500000),
        class = "r8_civil_datetime"
      ),
      g = c("a", "a", "b", "b")
    )),
    ids_kv = r8to_raven(data.frame(
      id = c(1L, 1L, 1L, 2L),
      k = c("a", "a", "b", "a"),
      v = c(1, 4, 2, 5)
    )),
    groups_ab = r8to_raven(data.frame(
      g = rep(1:6, each = 2L),
      a = as.double(1:12),
      b = as.double(12:1)
    )),
    kinds = r8to_raven(data.frame(
      ward = c("a", "a", "b"),
      dbl = c(1.5, NA, 3),
      int = c(1L, 2L, NA),
      chr = c("p", NA, "q"),
      lgl = c(TRUE, NA, FALSE),
      fct = factor(c("u", "v", "u"), levels = c("u", "v")),
      day = as.Date(c("2026-01-01", NA, "2026-01-03")),
      at = as.POSIXct(
        c("2026-01-01 00:00:00", "2026-01-01 00:01:00", NA),
        tz = "UTC"
      )
    )),
    bmi = r8to_raven(data.frame(
      weight = c(70, 80),
      height = c(1.7, 0),
      sex = c("f", "m")
    )),
    weights = r8to_raven(data.frame(
      g = c("a", "a", "b"),
      n = c(4L, 6L, 9L),
      w = c(1.5, 2, 3)
    )),
    days = r8to_raven(data.frame(
      days = c(-8L, -1L, 0L, 6L, 13L),
      hours = c(-2.5, -0.5, 0, 7.5, 30)
    )),
    labs = r8set(
      r8to_raven(data.frame(
        id = c(1L, 1L, 2L),
        test = c("a", "b", "a"),
        value = c(1.5, 2, 3),
        score = c(1.5, 2, 3),
        visit = factor(c("v1", "v2", "v1"), levels = c("v1", "v2", "v3")),
        day = as.Date(c("2020-01-01", "2020-01-01", "2020-01-02"))
      )),
      unit = c(value = "mmol/L")
    ),
    ids_k = r8to_raven(data.frame(
      id = c(1L, 1L, 2L),
      k = c("a", "b", "a"),
      v = c(1.5, 2, 3)
    )),
    pressures = r8to_raven(data.frame(
      sex = c("f", "m", "f"),
      sbp = c(101, 102, 103),
      age = c(31, 32, 33),
      grp = factor(c("a", NA, "b"), levels = c("a", "b"))
    ))
  )
}

# Whether the fact `x` names a value of `golden_builds()`.
is_build <- function(x) inherits(x, "r8_golden_build")

test_that("each sample of R8's messages renders as the golden file holds it", {
  inputs <- test_path("fixtures", "messages.rds")
  golden <- test_path("fixtures", "messages.txt")
  skip_if_not(file.exists(inputs), "the golden file is in the repository")
  samples <- readRDS(inputs)
  built <- vapply(
    samples,
    function(s) any(vapply(s[["facts"]], is_build, logical(1))),
    logical(1)
  )
  text <- vector("list", length(samples))
  # The samples without a built value render first, in a registry that holds
  # none of the declarations of `golden_builds()`.
  text[!built] <- lapply(samples[!built], message_golden)
  token <- r8_registry_save()
  values <- golden_builds()
  text[built] <- lapply(samples[built], function(s) {
    s[["facts"]] <- lapply(s[["facts"]], function(f) {
      if (is_build(f)) values[[unclass(f)]] else f
    })
    message_golden(s)
  })
  r8_registry_restore(token)
  text <- unlist(text)
  if (identical(Sys.getenv("R8_UPDATE_MESSAGES"), "true")) {
    writeLines(text, golden)
  }
  if (!identical(text, readLines(golden))) {
    out <- tempfile("messages-", fileext = ".txt")
    writeLines(text, out)
    fail(paste0(
      "The rendered messages differ from tests/testthat/fixtures/",
      "messages.txt; the rendering is ",
      out,
      "."
    ))
  }
  succeed()
})

# Each call inside `e`, the calls in the defaults of a function's formals and
# in its body included.
calls_in <- function(e) {
  if (!is.call(e)) {
    return(list())
  }
  parts <- as.list(e)
  if (identical(e[[1L]], quote(`function`))) {
    parts <- c(as.list(e[[2L]]), list(e[[3L]]))
    return(unlist(lapply(parts, calls_in), recursive = FALSE))
  }
  c(list(e), unlist(lapply(parts, calls_in), recursive = FALSE))
}

# The faults of the suggested call `text`: a call of a function of R8 that
# `match.call()` refuses or that names an argument by other than a parameter's
# whole name, which `...` would take or partial matching complete, and a call
# of a function that does not exist. `calcs()` takes names in its `...`.
call_faults <- function(text) {
  exports <- getNamespaceExports("R8")
  faults <- character()
  for (e in calls_in(str2lang(text))) {
    f <- e[[1L]]
    if (is.call(f) && identical(f[[1L]], quote(`::`))) {
      if (!identical(f[[2L]], quote(R8))) {
        next
      }
      f <- f[[3L]]
    }
    f <- as.character(f)
    if (!f %in% exports) {
      if (!exists(f, mode = "function")) {
        faults <- c(faults, paste0("`", f, "()` names no function"))
      }
      next
    }
    fn <- getExportedValue("R8", f)
    e[[1L]] <- as.name(f)
    refused <- tryCatch(
      {
        match.call(fn, e)
        NULL
      },
      error = function(err) conditionMessage(err)
    )
    unknown <- setdiff(names(e)[-1L], c("", names(formals(fn))))
    if (identical(names(formals(fn)), "...")) {
      unknown <- character()
    }
    faults <- c(
      faults,
      refused,
      if (length(unknown)) {
        paste0("`", f, "()` has no parameter `", unknown, "`")
      }
    )
  }
  faults
}

test_that("each call that a message suggests is a call R8 accepts", {
  lines <- readLines(test_path("fixtures", "messages.txt"), encoding = "UTF-8")
  lines <- grep("^suggestion: ", lines, value = TRUE)
  texts <- vapply(
    lines,
    function(l) eval(str2lang(sub("^suggestion: ", "", l)))[["call"]],
    "",
    USE.NAMES = FALSE
  )
  faults <- unlist(lapply(texts, function(t) {
    f <- call_faults(t)
    if (length(f)) paste0(t, ": ", f)
  }))
  expect_gt(length(texts), 0L)
  expect_identical(faults, NULL)
})
