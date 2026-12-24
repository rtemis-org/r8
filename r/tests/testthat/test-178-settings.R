# test-178-settings.R
# ::R8::
# 2026- EDG rtemis.org

# R8's settings: the value that a function of R8 takes where an argument such
# as `n_threads` is `NULL`, read from its sources in order, and r8setting(),
# which returns it and says where it comes from.
# spec: R8/class-system#settings

refuses <- function(expr, code) {
  expect_error(expr, class = paste0("r8_error_", code))
}

# The value of `expr` and the message of the setting that it signals.
said <- function(expr) {
  m <- NULL
  value <- withCallingHandlers(expr, r8_setting = function(cond) {
    m <<- cond
    invokeRestart("muffleMessage")
  })
  list(value = value, message = m)
}

# The options of R8's settings unset, and the environment variable of the
# output type unset, with `NO_COLOR` set so that the session gives "plain".
no_sources <- list(
  r8.n_threads = NULL,
  r8.table_style = NULL,
  r8.html_style = NULL,
  r8.theme = NULL,
  r8.output_type = NULL,
  r8.string_writes = NULL,
  r8.pivot_max_columns = NULL,
  r8.memory_limit = NULL
)
quiet_session <- c(
  R8_OUTPUT_TYPE = "",
  NO_COLOR = "1",
  R8_STRING_WRITES = "",
  R8_MEMORY_LIMIT = ""
)

settings_types <- function() {
  declare_in("demo", {
    Model <- new_struct("ModelS", fields = list(n = type_integer()))
    impl(
      Print,
      target = Model,
      methods = list(print = function(x, ...) {
        cat(
          r8setting(key = "output_type", verbosity = 0L),
          class(r8setting(key = "theme", verbosity = 0L))[[1L]],
          "\n"
        )
      })
    )
    list(Model = Model)
  })
}

test_that("r8setting() returns the value of a setting and says where it comes from", {
  with_opts(c(no_sources, list(r8.table_style = "grid")), {
    res <- said(r8setting(key = "table_style"))
  })
  expect_identical(res$value, "grid")
  m <- res$message
  expect_s3_class(m, c("r8_info_setting_value", "r8_setting", "r8_info"))
  expect_identical(m$code, "setting_value")
  expect_identical(m$function_name, "R8::r8setting")
  expect_identical(
    m$headline,
    "`table_style` is \"grid\", from the option `r8.table_style`."
  )
  expect_match(
    conditionMessage(m),
    "Sources, in order: the option `r8.table_style`; the built-in style, \"box\".",
    fixed = TRUE
  )
  expect_match(
    conditionMessage(m),
    "reads the setting at each call whose `table_style` is `NULL`",
    fixed = TRUE
  )
})

test_that("verbosity 0 writes no message", {
  expect_silent(r8setting(key = "table_style", verbosity = 0L))
  refuses(
    r8setting(key = "table_style", verbosity = -1L),
    "value_problems_argument"
  )
})

test_that("an unknown key is refused with the nearest key", {
  e <- expect_error(
    r8setting(key = "threads"),
    class = "r8_error_value_problems_argument"
  )
  expect_match(conditionMessage(e), "n_threads", fixed = TRUE)
  refuses(r8setting(key = 1), "value_problems_argument")
  refuses(r8setting(key = c("theme", "n_threads")), "value_problems_argument")
})

test_that("n_threads reads the option, then the built-in count", {
  with_opts(no_sources, {
    res <- said(r8setting(key = "n_threads"))
    expect_identical(res$value, r8_builtin_threads())
    expect_identical(
      res$message$headline,
      paste0(
        "`n_threads` is ",
        r8_builtin_threads(),
        ", from the built-in count."
      )
    )
    expect_identical(threads_of(NULL), res$value)
  })
  # A whole double is stored as an integer.
  with_opts(list(r8.n_threads = 3), {
    res <- said(r8setting(key = "n_threads"))
    expect_identical(res$value, 3L)
    expect_identical(
      res$message$headline,
      "`n_threads` is 3, from the option `r8.n_threads`."
    )
    expect_identical(threads_of(NULL), 3L)
    expect_identical(threads_of(2L), 2L)
  })
  with_opts(list(r8.n_threads = 0L), {
    e <- expect_error(
      r8setting(key = "n_threads"),
      class = "r8_error_value_problems_option"
    )
    expect_match(conditionMessage(e), "`r8.n_threads`", fixed = TRUE)
  })
})

test_that("the styles read their options, then the built-in style", {
  with_opts(no_sources, {
    expect_identical(r8setting(key = "table_style", verbosity = 0L), "box")
    expect_identical(r8setting(key = "html_style", verbosity = 0L), "inline")
    expect_identical(table_style(), "box")
    expect_identical(determine_html_style(NULL, "html"), "inline")
  })
  with_opts(list(r8.html_style = "classes"), {
    expect_identical(r8setting(key = "html_style", verbosity = 0L), "classes")
    expect_identical(determine_html_style(NULL, "html"), "classes")
  })
  with_opts(list(r8.table_style = "boxy"), {
    e <- expect_error(
      r8setting(key = "table_style"),
      class = "r8_error_value_problems_option"
    )
    expect_match(conditionMessage(e), "`r8.table_style`", fixed = TRUE)
    refuses(print(Raven(a = 1)), "value_problems_option")
  })
  with_opts(list(r8.html_style = 1), {
    refuses(r8setting(key = "html_style"), "value_problems_option")
  })
})

test_that("the theme reads the running print, the option, then R8's theme", {
  with_opts(no_sources, {
    res <- said(r8setting(key = "theme"))
    expect_identical(res$value, r8theme())
    expect_identical(
      res$message$headline,
      "`theme` is R8's theme, from the built-in theme."
    )
    expect_null(determine_theme(NULL))
  })
  th <- r8theme(type_name = list(color = "#FF0000"))
  with_opts(list(r8.theme = th), {
    res <- said(r8setting(key = "theme"))
    expect_identical(res$value, th)
    expect_identical(
      res$message$headline,
      "`theme` is a theme of `r8theme()`, from the option `r8.theme`."
    )
    expect_identical(determine_theme(NULL), unclass(th))
  })
  with_opts(list(r8.theme = "red"), {
    expect_error(r8setting(key = "theme"), class = "r8_error")
    expect_error(r8css(), class = "r8_error")
  })
  # A Print impl reads the theme and the output type of the running print.
  types <- settings_types()
  x <- types$Model(n = 1L)
  with_opts(no_sources, {
    expect_identical(
      capture.output(print(x, output_type = "markdown", theme = th)),
      "markdown r8_theme "
    )
  })
})

test_that("the output type reads the running print, the option, the environment, then the session", {
  with_opts(no_sources, {
    with_env(quiet_session, {
      res <- said(r8setting(key = "output_type"))
      expect_identical(res$value, "plain")
      expect_identical(
        res$message$headline,
        "`output_type` is \"plain\", from the session."
      )
      expect_identical(determine_output()[[1L]], "plain")
    })
    with_env(c(R8_OUTPUT_TYPE = "html", NO_COLOR = "1"), {
      res <- said(r8setting(key = "output_type"))
      expect_identical(res$value, "html")
      expect_identical(
        res$message$headline,
        "`output_type` is \"html\", from the environment variable `R8_OUTPUT_TYPE`."
      )
      with_opts(list(r8.output_type = "markdown"), {
        expect_identical(
          r8setting(key = "output_type", verbosity = 0L),
          "markdown"
        )
        # The caller's choice comes before every source.
        expect_identical(determine_output("ansi")[[1L]], "ansi")
      })
    })
    with_env(c(R8_OUTPUT_TYPE = "rtf"), {
      e <- expect_error(
        r8setting(key = "output_type"),
        class = "r8_error_value_problems_option"
      )
      expect_match(conditionMessage(e), "`R8_OUTPUT_TYPE`", fixed = TRUE)
      # A source after the first that holds a value is not read.
      with_opts(list(r8.output_type = "plain"), {
        expect_identical(
          r8setting(key = "output_type", verbosity = 0L),
          "plain"
        )
      })
    })
    with_opts(list(r8.output_type = "rtf"), {
      refuses(r8setting(key = "output_type"), "value_problems_option")
      refuses(print(r8text("a")), "value_problems_option")
    })
  })
  types <- settings_types()
  x <- types$Model(n = 1L)
  with_opts(no_sources, {
    with_env(quiet_session, {
      expect_identical(capture.output(print(x)), "plain r8_theme ")
      expect_identical(
        capture.output(print(x, output_type = "html")),
        "html r8_theme "
      )
    })
  })
})

test_that("format() with output_type NULL takes the setting", {
  with_opts(c(no_sources, list(r8.output_type = "markdown")), {
    expect_identical(
      format(r8text(r8span("a", "strong")), output_type = NULL),
      "**a**"
    )
  })
})

test_that("memory_limit reads the option, the environment variable, then the memory available at the call", {
  # The quiet session with `R8_MEMORY_LIMIT` set to `value`.
  limit_env <- function(value) {
    env <- quiet_session
    env[["R8_MEMORY_LIMIT"]] <- value
    env
  }
  with_opts(no_sources, {
    with_env(quiet_session, {
      res <- said(r8setting(key = "memory_limit"))
      expect_type(res$value, "double")
      expect_gt(res$value, 0)
      expect_match(
        res$message$headline,
        "^`memory_limit` is .+, from the built-in limit\\.$"
      )
      # The message states the reading where the machine gives one, and
      # otherwise that it gives none.
      text <- conditionMessage(res$message)
      if (is.finite(res$value)) {
        expect_match(
          text,
          "at the call, a reading of the machine's current use",
          fixed = TRUE
        )
      } else {
        expect_match(
          text,
          "The machine gives no reading of its memory",
          fixed = TRUE
        )
      }
    })
    with_env(limit_env("2e9"), {
      res <- said(r8setting(key = "memory_limit"))
      expect_identical(res$value, 2e9)
      expect_identical(
        res$message$headline,
        "`memory_limit` is 1.86 GiB (2,000,000,000 B), from the environment variable `R8_MEMORY_LIMIT`."
      )
      with_opts(list(r8.memory_limit = Inf), {
        res <- said(r8setting(key = "memory_limit"))
        expect_identical(res$value, Inf)
        expect_identical(
          res$message$headline,
          "`memory_limit` is Inf, from the option `r8.memory_limit`."
        )
      })
    })
    with_env(limit_env("lots"), {
      e <- expect_error(
        r8setting(key = "memory_limit"),
        class = "r8_error_value_problems_option"
      )
      expect_match(conditionMessage(e), "`R8_MEMORY_LIMIT`", fixed = TRUE)
    })
  })
  # A whole number of bytes, an integer included, is stored as a double.
  with_opts(list(r8.memory_limit = 1000000L), {
    expect_identical(r8setting(key = "memory_limit", verbosity = 0L), 1e6)
  })
  with_opts(list(r8.memory_limit = -1), {
    refuses(r8setting(key = "memory_limit"), "value_problems_option")
  })
  with_opts(list(r8.memory_limit = "big"), {
    refuses(r8setting(key = "memory_limit"), "value_problems_option")
  })
})

test_that(".memory_limit() is the setting memory_limit as it is set, for a package that passes it to its core", {
  with_opts(no_sources, {
    with_env(quiet_session, {
      # The built-in limit, which the core reads at the call.
      expect_null(.memory_limit())
      # A number of bytes, from the environment variable or the option.
      with_env(c(quiet_session[-4L], R8_MEMORY_LIMIT = "2e9"), {
        expect_identical(.memory_limit(), 2e9)
      })
      with_opts(list(r8.memory_limit = 64e9), {
        expect_identical(.memory_limit(), 64e9)
      })
      # No limit.
      with_opts(list(r8.memory_limit = Inf), {
        expect_identical(.memory_limit(), Inf)
      })
      # A value that is no number of bytes is refused as r8setting() refuses it.
      with_opts(list(r8.memory_limit = "big"), {
        refuses(.memory_limit(), "value_problems_option")
      })
    })
  })
})

test_that("r8setting() without a key is the table of every setting", {
  s <- with_opts(
    c(no_sources, list(r8.table_style = "grid", r8.memory_limit = 64e9)),
    {
      with_env(quiet_session, r8setting())
    }
  )
  expect_s3_class(s, "R8::Settings")
  # Every column of the type is optional, so the constructor accepts a table that
  # lacks one.
  columns <- type_ir(settings_type)[["columns"]]
  expect_named(s, vapply(columns, `[[`, "", "name"))
  expect_identical(
    s$key,
    c(
      "n_threads",
      "table_style",
      "html_style",
      "theme",
      "output_type",
      "string_writes",
      "pivot_max_columns",
      "memory_limit"
    )
  )
  expect_identical(
    s$value,
    c(
      as.character(r8_builtin_threads()),
      "\"grid\"",
      "\"inline\"",
      "R8's theme",
      "\"plain\"",
      "\"api\"",
      "100,000",
      "59.6 GiB (64,000,000,000 B)"
    )
  )
  expect_identical(
    s$source,
    c(
      "the built-in count",
      "the option `r8.table_style`",
      "the built-in style",
      "the built-in theme",
      "the session",
      "the built-in form",
      "the built-in limit",
      "the option `r8.memory_limit`"
    )
  )
  expect_identical(s$type[[2L]], "character {\"box\", \"grid\"}")
  # One line for each setting, its value and its source in columns.
  text <- format(s)
  expect_length(text, 10L)
  expect_identical(text[[1L]], "<R8::Settings table> 8 settings")
  expect_identical(
    text[[3L]],
    paste0(
      "  table_style        \"grid\"                       ",
      "the option `r8.table_style`"
    )
  )
  expect_identical(
    text[[10L]],
    "  r8setting(key = \"n_threads\") gives a setting's sources, in order"
  )
  expect_match(
    s$rule[[5L]],
    "^the running `print\\(\\)`; the option `r8.output_type`; the environment variable `R8_OUTPUT_TYPE`; the session, "
  )
})

scenario(
  "A19",
  "a user sees which value of a setting a call takes, and where it comes from",
  situation = "A user's table functions run on fewer threads than the machine has, on a shared server whose administrator set `options(r8.n_threads = 2)` in the site's profile; the user calls `r8setting(key = \"n_threads\")`.",
  risk = "The user cannot tell where the number of threads comes from, or which option to change, and reads the source code of the functions.",
  result = "`r8setting(key = \"n_threads\")` returns 2, the value that each function of R8 takes where `n_threads` is `NULL`, and its message names the option `r8.n_threads` as the source and the sources in the order R8 reads them; `r8setting()` lists every setting with its value and its source.",
  code = {
    with_opts(list(r8.n_threads = 2L), {
      res <- said(r8setting(key = "n_threads"))
      expect_identical(res$value, 2L)
      expect_match(
        conditionMessage(res$message),
        "`n_threads` is 2, from the option `r8.n_threads`.",
        fixed = TRUE
      )
      expect_match(
        conditionMessage(res$message),
        "Sources, in order: the option `r8.n_threads`; the built-in count",
        fixed = TRUE
      )
      expect_identical(threads_of(NULL), 2L)
      expect_identical(r8setting()$source[[1L]], "the option `r8.n_threads`")
    })
  }
)

scenario(
  "A23",
  "an environment variable of a setting set after R8 loads changes no call",
  situation = "A user loads R8, whose startup message states no form of string writes, then runs `Sys.setenv(R8_STRING_WRITES = \"direct\")` and sorts a table of texts.",
  risk = "The calls after `Sys.setenv()` store strings directly while the startup message and the earlier calls wrote them through `SET_STRING_ELT()`, and no message says so.",
  result = "Every call and `r8setting()` take the value that the variable held when R8 loaded, here none, so the form stays `\"api\"`; the variable applies in the next session, whose startup message states it. An option is read at each call.",
  code = {
    with_opts(list(r8.string_writes = NULL), {
      with_env(c(R8_STRING_WRITES = ""), {
        Sys.setenv(R8_STRING_WRITES = "direct")
        expect_identical(
          r8setting(key = "string_writes", verbosity = 0L),
          "api"
        )
        # As in the next session, which reads the variable when R8 loads.
        r8_read_environment()
        expect_identical(
          r8setting(key = "string_writes", verbosity = 0L),
          "direct"
        )
      })
    })
  }
)
