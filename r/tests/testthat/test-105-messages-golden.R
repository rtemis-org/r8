# test-105-messages-golden.R
# ::R8::
# 2026- EDG rtemis.org

# The golden file of R8's messages: each sample of `fixtures/messages.rds`, a
# key, its facts, and its severity as R8's own calls of `r8_message()` gave
# them in a run of these tests, renders as `fixtures/messages.txt` holds it. A
# sample of a value's problems names its recipe instead, the call that R8
# refuses (`golden_recipes()`), whose call of `r8_message()` gives its key,
# facts, and severity when the test runs; a sample of a record that the core
# words from a tree of the dialect names its recipe, whose record R8 raises.
# The file holds no R8 value, whose record a change of R8's format makes
# unreadable: a fact that held one names it (class `r8_golden_build`), and
# `golden_builds()` builds it by R8's calls when the test runs.
# `R8_UPDATE_MESSAGES=true` writes the file from the current renderings. Each
# call that a suggestion of the file holds is a call that R8 accepts.

# The lines of one sample: its key and severity, then the record's classes,
# kind, and message, and the fields of each suggestion beside its text, or
# the binding's refusal of the call. A fact that holds the text of another
# condition, such as `condition` of `param_evaluation_failed`, is an input
# recorded as text, its spaces included, and renders as recorded.
message_golden <- function(sample) {
  head <- paste0("## ", sample[["key"]], " (", sample[["severity"]], ")")
  v <- sample[["record"]] %||%
    tryCatch(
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
          type_double(min = 0, allow_missing = TRUE),
          context = TRUE,
          unit = "mg"
        ),
        g = field(
          type_double(allow_missing = TRUE),
          compute = calc(mg / 1000),
          unit = "g"
        ),
        kg = field(
          type_double(allow_missing = TRUE),
          compute = calc(g / 1000),
          unit = "kg"
        ),
        model = field(optional(host_class("lm")), context = TRUE)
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
        age = type_double(min = 0, max = 130, allow_missing = TRUE),
        sbp = type_double(min = 0, allow_missing = TRUE),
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

# The calls whose refusals are the samples of a value's problems, by the name
# that a sample of `fixtures/messages.rds` gives as its `recipe`: each declares
# its types under the namespace of the test that recorded the sample and makes
# the call that R8 refuses. A recipe's attribute `needs` names the packages it
# needs beyond R8's own. The declarations enter the session's registry; the
# caller saves and restores it around the recipes, except around a recipe of
# attribute `traits`, which declares a generic or a trait, whose state R holds
# beside the registry: its declarations stay in the session, as the test that
# recorded its sample makes them. A recipe of attribute `record` gives the
# first record that R8 raises in place of a value's problems.
golden_recipes <- function() {
  kept <- function(recipe) structure(recipe, traits = TRUE)
  raised <- function(recipe) structure(recipe, record = TRUE)
  # The call `f` of a table whose argument reads columns in place of their
  # names.
  unquoted <- function(f) {
    raised(function() {
      f(Raven(id = 1:3, arm = c("a", "b", "a"), crp = c(1.5, 2, 3)))
    })
  }
  range <- function() {
    declare_in("bounds", {
      new_struct(
        "Range",
        fields = list(
          p = type_double(exclusive_min = 0, max = 1),
          n = type_integer(min = 1L, max = 9L)
        )
      )
    })
  }
  runs <- function() {
    declare_in("col1", {
      new_struct(
        "Runs",
        fields = list(
          t = type_table(
            columns = list(
              id = column(type_character(), unique = TRUE),
              note = column(
                type_character(allow_missing = TRUE),
                required = FALSE
              )
            )
          )
        )
      )
    })
  }
  Login <- declare_in("sensgold", {
    new_struct(
      "Login",
      fields = list(
        user = type_character(),
        token = field(type_character(), sensitive = TRUE)
      )
    )
  })
  login <- function() Login(user = "ana", token = "s3cret")
  fns_type <- function() {
    declare_in("rulesfns", {
      new_struct(
        "S",
        fields = list(
          x = type_double(),
          p = type_vec(type_double()),
          k = type_vec(type_integer()),
          name = type_character()
        ),
        rules = list(
          rule(abs(x) <= 1, description = "x lies in [-1, 1].", id = "ABS"),
          rule(
            abs(sum(p) - 1) <= 1e-9,
            description = "p sums to 1.",
            id = "SUM"
          ),
          rule(
            min(k) >= 0 && max(k) <= 9,
            description = "k lies in [0, 9].",
            id = "RANGE"
          ),
          rule(
            nchar(name) <= 3,
            description = "name has at most 3 characters.",
            id = "NCHAR"
          )
        )
      )
    })
  }
  fns <- function(...) {
    ok <- list(x = -0.5, p = c(0.1, 0.2, 0.7), k = c(0L, 9L), name = "ab")
    do.call(fns_type(), utils::modifyList(ok, list(...)))
  }
  spread_type <- function() {
    declare_in("rulesspread", {
      new_struct(
        "S",
        fields = list(
          p = type_vec(type_double()),
          c = type_vec(type_double(allow_missing = TRUE)),
          s = type_vec(type_character())
        ),
        rules = list(
          rule(sd(p) <= 2, id = "SD"),
          rule(quantile(p, 0.9) <= 10, id = "Q90"),
          rule(n_distinct(s) == length(s), id = "DISTINCT"),
          rule(na_count(c) == 0, id = "COMPLETE"),
          rule(first(c) <= last(c), id = "ORDER")
        )
      )
    })
  }
  spread <- function(...) {
    ok <- list(p = c(1, 2, 3), c = c(1, 2), s = c("a", "b"))
    do.call(spread_type(), utils::modifyList(ok, list(...)))
  }
  shown <- function() {
    declare_in("rulesshow", {
      new_struct(
        "S",
        fields = list(
          lo = type_double(),
          hi = type_double(),
          values = type_vec(type_double()),
          secret = field(type_double(), sensitive = TRUE)
        ),
        rules = list(
          rule(lo < hi, description = "lo is below hi.", id = "LO_HI"),
          rule(
            all(values, .x > 0),
            description = "values are positive.",
            id = "POS"
          ),
          rule(secret < 10, description = "secret is below 10.", id = "SECRET")
        )
      )
    })
  }
  bare <- function() {
    declare_in("rulesbare", {
      new_struct(
        "U",
        fields = list(lo = type_double(), hi = type_double()),
        rules = list(
          rule(lo < hi),
          rule(lo > 0, description = "lo is positive."),
          rule(hi < 10, id = "HI_MAX")
        )
      )
    })
  }
  # A file of `.r8d` of the raven `x`, whose cells `cells` the bytes `new`
  # replace, read by its name in a temporary directory.
  damaged <- function(name, x, cells, new) {
    dir <- tempfile("golden-")
    dir.create(dir)
    old <- setwd(dir)
    on.exit({
      setwd(old)
      unlink(dir, recursive = TRUE)
    })
    r8write(x, name, verbosity = 0L)
    b <- readBin(name, "raw", file.size(name))
    writeBin(with_cells(b, cells, new(b)), name)
    r8read(name)
  }
  setting <- function(opts, key, env = NULL) {
    with_opts(opts, {
      if (is.null(env)) {
        r8setting(key = key)
      } else {
        with_env(env, r8setting(key = key))
      }
    })
  }
  ty11 <- function() {
    declare_in("ty11", {
      A <- new_struct("A")
      f <- generic("f", params(x, value), return_type = type_integer(min = 0L))
      implement(f, A) <- function(x, value) value
      list(f = f, a = A())
    })
  }
  ty12 <- function() {
    declare_in("ty12", {
      Model <- new_struct("Model", fields = list(rss = type_double()))
      Linear <- new_struct("Linear", extends = Model)
      Tree <- new_struct("Tree", extends = Model)
      A <- new_struct("A")
      B <- new_struct("B")
      C <- new_struct("C")
      Fit <- new_trait(
        "Fit",
        methods = list(
          fit = trait_method(
            params(x, out),
            default_impl = function(x, out) out,
            return_type = type_subtype(Model)
          )
        )
      )
      impl(
        Fit,
        target = A,
        methods = list(
          fit = impl_method(function(x, out) out, return_type = Linear)
        )
      )
      impl(Fit, target = B, methods = list(fit = function(x, out) out))
      impl(Fit, target = C)
      impl(
        Fit,
        target = "data.frame",
        methods = list(
          fit = impl_method(function(x, out) out, return_type = Tree)
        )
      )
      list(
        fit = Fit@fit,
        A = A(),
        B = B(),
        C = C(),
        linear = Linear(rss = 1),
        tree = Tree(rss = 1)
      )
    })
  }
  ty13 <- function() {
    declare_in("ty13", {
      A <- new_struct("A", fields = list(n = type_integer()))
      B <- new_struct("B", extends = A)
      same <- generic("same", params(x, out), return_type = "Self")
      implement(same, A) <- function(x, out) out
      implement(same, type_vec(type_double())) <- function(x, out) out
      implement(same, "name") <- function(x, out) out
      list(same = same, a = A(n = 1L), b = B(n = 1L))
    })
  }
  returning <- function(ns, value, type) {
    declare_in(
      ns,
      new_function(function() value, name = "h", return_type = type)
    )
  }
  list(
    range_p = function() range()(p = 0, n = 1L),
    range_n = function() range()(p = 0.5, n = 10L),
    runs_repeated = function() runs()(t = data.frame(id = c("a", "a"))),
    rule_lo_hi = function() {
      S <- declare_in("rulesone", {
        new_struct(
          "S",
          fields = list(lo = type_double(), hi = type_double()),
          rules = list(
            rule(lo < hi, description = "lo is below hi.", id = "LO_HI")
          )
        )
      })
      S(lo = 2, hi = 1)
    },
    rule_abs = function() fns(x = 1.5),
    rule_sum = function() fns(p = c(0.5, 0.6)),
    rule_sum_empty = function() fns(p = numeric()),
    rule_range = function() fns(k = c(3L, -1L)),
    rule_nchar = function() fns(name = "abcd"),
    rule_sd = function() spread(p = c(0, 10)),
    rule_sd_q90 = function() spread(p = c(1, 2, 30, 5)),
    rule_distinct = function() spread(s = c("a", "b", "a")),
    rule_complete = function() spread(c = c(1, NA, 3)),
    rule_order = function() spread(c = c(3, 1)),
    rules_shown = function() {
      shown()(lo = 2, hi = 1, values = c(1, -1, 3, -2, -5, -6, -7), secret = 12)
    },
    rules_hidden = function() {
      with_opts(
        list(r8.show_values = FALSE),
        shown()(lo = 2, hi = 1, values = 1, secret = 1)
      )
    },
    rules_bare = function() bare()(lo = -2, hi = -3),
    rule_hi_max = function() bare()(lo = 1, hi = 20),
    rule_named = function() {
      S <- declare_in("rn1", {
        new_struct(
          "S",
          fields = list(lo = type_double(), hi = type_double()),
          rules = list(
            order = rule(lo <= hi),
            rule(lo > 0),
            rule(hi < 9, id = "TOP")
          )
        )
      })
      S(lo = 2, hi = 1)
    },
    rule_parent = function() {
      C <- declare_in("ext1", {
        A <- new_struct(
          "A",
          fields = list(a = field(type_double(), default = 1)),
          rules = list(
            rule(a > 0, description = "a is positive.", id = "A_POS")
          )
        )
        B <- new_struct(
          "B",
          fields = list(b = type_double()),
          rules = list(
            rule(b > 0, description = "b is positive.", id = "B_POS")
          ),
          extends = A,
          defaults = list(a = 2)
        )
        new_struct("C", fields = list(c = type_character()), extends = B)
      })
      C(a = -1, b = 3, c = "x")
    },
    min_sides = function() type_double(min = 0, exclusive_min = 0),
    max_sides = function() type_double(max = 1, exclusive_max = 2),
    min_na = function() type_integer(min = NA),
    max_na = function() type_double(max = NA_real_),
    min_fraction = function() type_integer(min = 1.5),
    values_na = function() type_integer(values = c(1L, NA)),
    min_infinite = raised(function() type_double(min = Inf)),
    lengths_order = function() {
      type_vec(type_logical(), min_length = 3L, max_length = 2L)
    },
    compute_and_context = function() {
      field(
        type_logical(allow_missing = TRUE),
        compute = calc(x + 1),
        context = TRUE
      )
    },
    integers_na = function() type_double(integers = NA),
    ordered_na = function() type_factor("a", ordered = NA),
    unique_na = function() type_vec(type_double(), unique = NA),
    sensitive_na = function() field(type_double(), sensitive = NA),
    context_na = function() field(type_double(), context = NA),
    required_na = function() column(type_double(), required = NA),
    open_na = function() type_table(open = NA),
    stochastic_na = function() trait_method(params(x), stochastic = NA),
    integers_text = function() type_double(integers = "yes"),
    file_below_min = function() {
      x <- r8to_raven(
        data.frame(a = 1:2),
        types = list(a = type_integer(min = 1L))
      )
      damaged("counts.r8d", x, 17:24, function(b) {
        c(writeBin(0L, raw(), endian = "little"), b[21:24])
      })
    },
    file_nan_date = function() {
      x <- r8to_raven(data.frame(d = as.Date(c(0, 1))))
      damaged("dates.r8d", x, 17:32, function(b) {
        c(b[17:24], writeBin(NaN, raw(), endian = "little"))
      })
    },
    threads_negative = function() {
      setting(list(r8.n_threads = -1L), "n_threads")
    },
    math_logical = function() {
      with_opts(list(r8.math = TRUE), r8sort(Raven(k = c(2, 1)), "k"))
    },
    math_unknown = function() {
      with_opts(list(r8.math = "fast"), r8sort(Raven(k = c(2, 1)), "k"))
    },
    threads_zero = function() setting(list(r8.n_threads = 0L), "n_threads"),
    table_style_near = function() {
      setting(list(r8.table_style = "boxy"), "table_style")
    },
    html_style_number = function() {
      setting(list(r8.html_style = 1), "html_style")
    },
    output_type_variable = function() {
      setting(
        list(r8.output_type = NULL),
        "output_type",
        c(R8_OUTPUT_TYPE = "rtf")
      )
    },
    output_type_option = function() {
      setting(list(r8.output_type = "rtf"), "output_type")
    },
    memory_limit_variable = function() {
      setting(
        list(r8.memory_limit = NULL),
        "memory_limit",
        c(R8_MEMORY_LIMIT = "lots")
      )
    },
    column_bare_name = unquoted(function(x) r8sort(x, crp)),
    column_bare_names = unquoted(function(x) {
      r8summarize(x, list(n = calc(n())), by = c(arm, crp))
    }),
    column_values = unquoted(function(x) r8sort(x, x$id)),
    column_negated = unquoted(function(x) r8sort(x, -crp)),
    column_kept = unquoted(function(x) r8select(x, -crp)),
    column_bare_part = unquoted(function(x) r8sort(x, c(paste("id"), crp))),
    memory_limit_negative = function() {
      setting(list(r8.memory_limit = -1), "memory_limit")
    },
    memory_limit_text = function() {
      setting(list(r8.memory_limit = "big"), "memory_limit")
    },
    threads_text = function() setting(list(r8.n_threads = "two"), "n_threads"),
    string_writes_option = function() {
      setting(list(r8.string_writes = "fast"), "string_writes")
    },
    string_writes_variable = function() {
      setting(
        list(r8.string_writes = NULL),
        "string_writes",
        c(R8_STRING_WRITES = "barrier")
      )
    },
    pivot_columns_text = function() {
      setting(list(r8.pivot_max_columns = "many"), "pivot_max_columns")
    },
    method_text = kept(function() {
      t <- declare_in("ty10", {
        A <- new_struct("A")
        f <- generic(
          "f",
          params(x, n = arg(type_integer(min = 0L))),
          return_type = type_integer()
        )
        implement(f, A) <- function(x, n) "not an integer"
        list(f = f, a = A())
      })
      t$f(t$a, 1L)
    }),
    method_below_min = kept(function() {
      t <- ty11()
      t$f(t$a, -1L)
    }),
    method_null = kept(function() {
      t <- ty11()
      t$f(t$a, NULL)
    }),
    impl_sibling = kept(function() {
      t <- ty12()
      t$fit(t$A, t$tree)
    }),
    impl_number = kept(function() {
      t <- ty12()
      t$fit(t$B, 1)
    }),
    host_impl_sibling = kept(function() {
      t <- ty12()
      t$fit(data.frame(), t$linear)
    }),
    default_impl_number = kept(function() {
      t <- ty12()
      t$fit(t$C, 1)
    }),
    self_parent = kept(function() {
      t <- ty13()
      t$same(t$b, t$a)
    }),
    self_text = kept(function() ty13()$same(1, "a")),
    self_symbol = kept(function() ty13()$same(quote(not_bound), 1)),
    s7_parent = structure(
      function() {
        s7 <- function(name) getExportedValue("S7", name)
        # `package = NULL` names the classes as a script at top level does,
        # whichever environment the test file runs in: S7 takes the top
        # namespace of the calling frame by default, R8's under test_local().
        Metrics <- s7("new_class")(
          "Metrics",
          package = NULL,
          properties = list(a = s7("class_double"))
        )
        Classif <- s7("new_class")("Classif", parent = Metrics, package = NULL)
        f <- declare_in("host_s7", {
          new_function(
            "f",
            function(x = arg(Metrics)) x,
            return_type = Classif
          )
        })
        f(Metrics(a = 1))
      },
      needs = "S7"
    ),
    return_text = function() {
      pick <- declare_in("fn3", {
        new_function(
          "pick",
          function(x = arg(type_double())) {
            if (x < 0) {
              return("negative")
            }
            x * 2
          },
          return_type = type_double()
        )
      })
      pick(-1)
    },
    elements_below_min = function() {
      several <- declare_in("fn3v", {
        new_function(
          "several",
          function(x = arg(type_double())) c(-1, 1, -2),
          return_type = type_vec(type_double(min = 0))
        )
      })
      several(1)
    },
    result_null = function() {
      none <- declare_in("fn3", {
        new_function(
          "none",
          function(x = arg(type_double())) NULL,
          return_type = type_double()
        )
      })
      none(1)
    },
    branch_text = function() {
      branch <- declare_in("fn_value", {
        new_function(
          "branch",
          function(x = arg(type_double())) {
            if (x > 0) {
              invisible(x)
            } else if (x < -5) {
              "low"
            } else {
              x * 2
            }
          },
          return_type = type_double()
        )
      })
      branch(-6)
    },
    # Declared in the tests' environment, whose namespace is R8's.
    early_return = function() {
      early <- new_function(
        "early",
        function(v = arg(type_vec(type_double()))) {
          if (length(v) == 1L) {
            return("one")
          }
          mean(v)
        },
        return_type = type_double()
      )
      early(92)
    },
    result_fraction = function() {
      g <- declare_in("as5", {
        new_function(
          function(x = arg(type_double())) x,
          name = "g",
          return_type = type_integer(whole_doubles = TRUE)
        )
      })
      g(4.5)
    },
    result_names = function() {
      f <- declare_in("cf11", {
        new_function(
          function(x = arg(type_double())) c(a = x),
          name = "f",
          return_type = type_vec(type_double())
        )
      })
      f(1)
    },
    date_nan = function() returning("ep201", as.Date(NaN), type_date())(),
    datetime_nan = function() {
      returning(
        "ep202",
        .POSIXct(NaN, tz = "UTC"),
        type_posixct(zone = "UTC")
      )()
    },
    all_one_field = raised(function() {
      rule(all(values > 0), description = "m", id = "POS")
    }),
    any_one_path = raised(function() {
      rule(any(kernel$gammas >= 1), description = "m", id = "ANY")
    }),
    all_two_fields = raised(function() {
      rule(all(a < b), description = "m", id = "PAIR")
    }),
    rule_name_of_type = raised(function() {
      declare_in("rn1", {
        new_struct(
          "S",
          fields = list(lo = type_double(), hi = type_double()),
          rules = list(`lo hi` = rule(lo <= hi))
        )
      })
    }),
    rule_name_of_check = raised(function() {
      r8check(data.frame(age = 1), rules = list(`age ok` = rule(age > 1)))
    }),
    rule_two_ids_of_type = raised(function() {
      declare_in("rn2", {
        new_struct(
          "S",
          fields = list(lo = type_double(), hi = type_double()),
          rules = list(order = rule(lo <= hi, id = "LO_HI"))
        )
      })
    }),
    rule_two_ids_of_check = raised(function() {
      r8check(
        data.frame(dbp = 1),
        rules = list(low = rule(dbp >= 0, id = "LOW"))
      )
    }),
    upcast_to_child = raised(function() {
      types <- declare_in("dx4", {
        A <- new_struct("A", fields = list(a = type_double()))
        list(A = A, C = new_struct("C", extends = A))
      })
      r8upcast(types[["A"]](a = 1), types[["C"]])
    }),
    sensitive_field_read = raised(function() login()$token),
    sensitive_field_exposed = raised(function() r8expose(login(), "user")),
    sensitive_field_to_json = raised(function() r8to_json(login())),
    sensitive_field_of_call = raised(function() {
      type <- Login
      f <- declare_in("sensgold", {
        new_function(function(x = arg(type)) x$user, name = "f")
      })
      r8call_to_json(f, login())
    }),
    sensitive_column_to_json = raised(function() {
      r8to_json(r8set(
        Raven(id = 1:2, crp = c(1, 2)),
        sensitive = c(crp = TRUE)
      ))
    })
  )
}

# The lines of the sample that the recipe `name` of `recipes` raises: the
# first call of `r8_message()` for a value's problems gives its key, facts, and
# severity and ends the recipe, or, for a recipe of attribute `record`, the
# first record that `r8_raise()` receives; `message_golden()` renders them.
# NULL where a package that the recipe needs is not installed.
golden_made <- function(recipes, name) {
  recipe <- recipes[[name]]
  for (p in attr(recipe, "needs")) {
    if (!requireNamespace(p, quietly = TRUE)) {
      return(NULL)
    }
  }
  real <- r8_message
  real_raise <- r8_raise
  record <- isTRUE(attr(recipe, "record"))
  got <- NULL
  captured <- function() {
    stop(structure(
      class = c("r8_golden_captured", "error", "condition"),
      list(message = "captured", call = NULL)
    ))
  }
  testthat::with_mocked_bindings(
    tryCatch(recipe(), r8_golden_captured = function(c) NULL),
    r8_message = function(key, facts, severity) {
      if (record || !is.null(got) || !startsWith(key, "value_problems")) {
        return(real(key, facts, severity))
      }
      got <<- list(key = key, facts = facts, severity = severity)
      captured()
    },
    r8_raise = function(r, ...) {
      if (!record || !is.null(got)) {
        return(real_raise(r, ...))
      }
      got <<- list(key = r[["code"]], severity = r[["severity"]], record = r)
      captured()
    },
    .package = "R8"
  )
  if (is.null(got)) {
    what <- if (record) "no record" else "no value's problems"
    return(c(paste0("## recipe ", name, " raises ", what), ""))
  }
  message_golden(got)
}

# The blocks of the golden file `golden`, one for each sample, each from its
# line of key and severity.
golden_blocks <- function(golden) {
  lines <- readLines(golden, encoding = "UTF-8")
  head <- grepl("^## [a-z0-9_]+ \\((error|warning|info)\\)$", lines)
  unname(split(lines, cumsum(head)))
}

test_that("each sample of R8's messages renders as the golden file holds it", {
  inputs <- test_path("fixtures", "messages.rds")
  golden <- test_path("fixtures", "messages.txt")
  skip_if_not(file.exists(inputs), "the golden file is in the repository")
  samples <- readRDS(inputs)
  made <- vapply(samples, function(s) !is.null(s[["recipe"]]), logical(1))
  built <- vapply(
    samples,
    function(s) any(vapply(s[["facts"]], is_build, logical(1))),
    logical(1)
  )
  text <- vector("list", length(samples))
  # The samples of facts without a built value render first, in a registry
  # that holds none of the declarations of `golden_builds()` and the recipes.
  plain <- !built & !made
  text[plain] <- lapply(samples[plain], message_golden)
  token <- r8_registry_save()
  values <- golden_builds()
  text[built] <- lapply(samples[built], function(s) {
    s[["facts"]] <- lapply(s[["facts"]], function(f) {
      if (is_build(f)) values[[unclass(f)]] else f
    })
    message_golden(s)
  })
  recipes <- golden_recipes()
  traits <- vapply(
    samples,
    function(s) isTRUE(attr(recipes[[s[["recipe"]] %||% ""]], "traits")),
    logical(1)
  )
  made <- made & !traits
  text[made] <- lapply(samples[made], function(s) {
    golden_made(recipes, s[["recipe"]])
  })
  r8_registry_restore(token)
  text[traits] <- lapply(samples[traits], function(s) {
    golden_made(recipes, s[["recipe"]])
  })
  # A recipe whose package is not installed keeps the sample's recorded lines.
  absent <- vapply(text, is.null, logical(1))
  if (any(absent)) {
    text[absent] <- golden_blocks(golden)[absent]
  }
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

test_that("a line break in a fact begins no line of a message", {
  inputs <- test_path("fixtures", "messages.rds")
  skip_if_not(file.exists(inputs), "the golden file is in the repository")
  text_line <- "\n  Received: forged"
  text <- paste0("a", text_line)
  forged <- vapply(
    readRDS(inputs),
    function(s) {
      s[["facts"]] <- lapply(s[["facts"]], function(f) {
        if (is.character(f) && !is_build(f)) rep(text, length(f)) else f
      })
      is.null(s[["recipe"]]) && "  Received: forged" %in% message_golden(s)
    },
    logical(1)
  )
  keys <- vapply(readRDS(inputs)[forged], `[[`, "", "key")
  # The messages that hold the text of an error that a package's code or a
  # declaration's raised.
  own <- c(
    "codec_state_build_failed",
    "compiled_error",
    "compiled_panic",
    "host_call_failed",
    "param_evaluation_failed",
    "protocol_code_unhandled"
  )
  expect_identical(setdiff(keys, own), character())
  # A line of the detail of a message of information, which R holds as it is:
  # the path of an entry of a map, whose name holds the text.
  op <- options(r8.namespace = "goldenline")
  on.exit(options(op), add = TRUE)
  Counts <- new_struct(
    "Counts",
    fields = list(n = type_btree_map(type_vec(type_double())))
  )
  held <- stats::setNames(list(1:2), "caf\u00e9\n  Received: forged")
  m <- expect_message(Counts(n = held), class = "r8_conversion")
  expect_match(m[["detail"]], "\\n  Received: forged", fixed = TRUE)
  expect_no_match(m[["detail"]], text_line, fixed = TRUE)
  expect_no_match(conditionMessage(m), text_line, fixed = TRUE)
  # The refusal of a name in a rule.
  e <- expect_error(rule(`a\nb\001` > 1), class = "r8_error_rule_path")
  expect_match(conditionMessage(e), "a\\nb\\001", fixed = TRUE)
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
  skip_if_not(
    file.exists(test_path("fixtures", "messages.txt")),
    "the golden file is in the repository"
  )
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
