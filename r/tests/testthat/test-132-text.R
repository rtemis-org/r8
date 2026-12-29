# test-132-text.R
# ::R8::
# 2026- EDG rtemis.org

# The text of values at the console: the layout of a value without a method
# of its own, colors, and the output types.

gbm_types <- function() {
  declare_in("demo", {
    Split <- new_struct(
      "SplitT",
      fields = list(
        train = type_vec(type_integer()),
        test = type_vec(type_integer())
      )
    )
    GBM <- new_struct(
      "GBMT",
      fields = list(
        n_trees = type_integer(),
        shrinkage = type_double(),
        coef = type_vec(type_double()),
        split = Split
      )
    )
    list(Split = Split, GBM = GBM)
  })
}

gbm_value <- function(types) {
  types$GBM(
    n_trees = 500L,
    shrinkage = 0.01,
    coef = c(0.12, -0.5, 1 / 3, 1.5, 2, 3, 4, 5, 6),
    split = types$Split(train = 1:10, test = 11:12)
  )
}

test_that("the default layout names the type, then each field, nested values indented", {
  x <- gbm_value(gbm_types())
  expect_identical(
    format(x),
    c(
      "<demo::GBMT>",
      "  n_trees: 500",
      "  shrinkage: 0.01",
      "  coef: double[9] 0.12 -0.5 0.3333333 1.5 2 3 4 5 ...",
      "  split: <demo::SplitT>",
      "    train: integer[10] 1 2 3 4 5 6 7 8 ...",
      "    test: integer[2] 11 12"
    )
  )
  t <- r8inspect(x, head = 2L)
  expect_s3_class(t, "r8_text")
  expect_identical(attr(t, "r8_depth"), c(0L, 1L, 1L, 1L, 1L, 2L, 2L))
  expect_identical(t[[4L]], "  coef       double[9]  0.12 -0.5 ...")
  spans <- attr(t, "r8_spans")
  first <- spans$line == 1L
  expect_identical(
    spans$role[first],
    c("bracket", "muted", "type_name", "bracket")
  )
  coef <- spans$line == 4L
  expect_identical(
    spans$role[coef],
    c("field_name", "type_number", "summary", "scalar")
  )
  expect_identical(
    spans$role[spans$line == 6L][2:3],
    c("type_integer", "summary")
  )
  ansi <- with_env(c(COLORTERM = ""), format(x, output_type = "ansi"))
  expect_match(
    ansi[[4L]],
    "\033[38;5;32mdouble\033[0m\033[38;5;244m[9]\033[0m",
    fixed = TRUE
  )
  # An atomic vector shows as an element without its name.
  expect_identical(as.character(r8inspect(1:3)), "integer[3]  1 2 3")
  expect_identical(
    as.character(r8inspect(c("a", "b"))),
    "character[2]  \"a\" \"b\""
  )
  expect_error(r8inspect(sum), class = "r8_error_not_inspect")
  expect_error(r8inspect(NULL), class = "r8_error_not_inspect")
})

test_that("each output type reduces to the plain text", {
  x <- gbm_value(gbm_types())
  with_env(c(COLORTERM = "truecolor"), {
    expect_match(
      format(x, output_type = "ansi")[[1L]],
      "\033[38;2;108;163;160m<",
      fixed = TRUE
    )
  })
  plain <- format(x)
  ansi <- format(x, output_type = "ansi")
  expect_identical(gsub("\033\\[[0-9;]*m", "", ansi), plain)
  expect_match(ansi[[1L]], "\033[", fixed = TRUE)
  html <- format(x, output_type = "html")
  expect_match(
    html[[1L]],
    "^<pre class=\"r8\" style=\"line-height:normal;white-space:pre;overflow-x:auto\"><span class=\"r8-line\" data-depth=\"0\">"
  )
  expect_match(html[[6L]], "data-depth=\"2\"", fixed = TRUE)
  unescaped <- gsub("&gt;", ">", gsub("&lt;", "<", gsub("<[^>]+>", "", html)))
  expect_identical(unescaped, plain)
  expect_identical(
    format(x, output_type = "markdown"),
    c("```", plain, "```")
  )
  expect_length(format(x, output_type = "markdown", inline = TRUE), 1L)
  expect_error(
    format(x, output_type = "rtf"),
    class = "r8_error_value_problems_argument"
  )
})

test_that("r8span() and r8text() join pieces on one line, and c() stacks lines", {
  t <- r8text("Model ", r8span("GBM", "type_name"), " has ", 500L, " trees")
  expect_identical(as.character(t), "Model GBM has 500 trees")
  expect_identical(nchar(t), 23L)
  spans <- attr(t, "r8_spans")
  expect_identical(spans$start, c(1L, 7L, 10L, 15L, 18L))
  expect_identical(spans$end, c(6L, 9L, 14L, 17L, 23L))
  expect_identical(spans$role[[2L]], "type_name")
  s <- c(t, r8text(r8span("12 s", "summary")))
  expect_identical(as.character(s), c("Model GBM has 500 trees", "12 s"))
  expect_identical(attr(s, "r8_spans")$line, c(1L, 1L, 1L, 1L, 1L, 2L))
  expect_identical(
    format(r8span("é<b>", "strong"), output_type = "html"),
    "<pre class=\"r8\" style=\"line-height:normal;white-space:pre;overflow-x:auto\"><span class=\"r8-line\" data-depth=\"0\"><span class=\"r8-strong\" style=\"font-weight:bold\">é&lt;b&gt;</span></span></pre>"
  )
  expect_identical(format(r8text()), character())
  expect_error(r8span("a", "red"), class = "r8_error_value_problems_argument")
  # A line break starts a line, each in the role.
  two <- r8span("a\r\nb", "strong")
  expect_identical(format(two), c("a", "b"))
  expect_identical(format(r8text("x ", two)), c("x a", "b"))
  expect_error(
    r8span(c("a", "b"), "strong"),
    class = "r8_error_value_problems_argument"
  )
})

test_that("CR, CRLF, and LF start a line, and every other control character is escaped", {
  # A carriage return starts a line in every role, user text included.
  expect_identical(
    as.character(r8span("Ward A\rICU", "user_text")),
    c("Ward A", "ICU")
  )
  # The lines of the object are the escaped lines, whose width nchar() gives.
  t <- r8text("u\rv\033[31mw")
  expect_identical(as.character(t), c("u", "v\\u{1b}[31mw"))
  expect_identical(nchar(t), c(1L, 12L))
  expect_identical(attr(t, "r8_spans")[["end"]], c(1L, 12L))
  expect_identical(as.character(r8text("a\n", "b")), c("a", "b"))
  # A tab and a character of C1 are escaped in every role.
  expect_identical(as.character(r8span("a\tb", "strong")), "a\\tb")
  expect_identical(as.character(r8span("a\u0085b", "user_text")), "a\\u{85}b")
  expect_identical(as.character(r8text("a\u009bb")), "a\\u{9b}b")
  # Each encoding writes the escaped text.
  expect_identical(
    format(r8span("a\tb", "strong"), output_type = "html"),
    "<pre class=\"r8\" style=\"line-height:normal;white-space:pre;overflow-x:auto\"><span class=\"r8-line\" data-depth=\"0\"><span class=\"r8-strong\" style=\"font-weight:bold\">a\\tb</span></span></pre>"
  )
  ansi <- format(r8span("a\033[31mb", "strong"), output_type = "ansi")
  expect_identical(ansi, "\033[1ma\\u{1b}[31mb\033[0m")
  # A cell with a line break shows `\n`, measured on the escaped text.
  out <- format(Raven(note = c("one\ntwo", "x")), output_type = "plain")
  expect_true(any(grepl("one\\ntwo", out, fixed = TRUE)))
  expect_false(any(grepl("\n", out, fixed = TRUE)))
  grid <- out[grepl("^[\u2502\u250c\u2514\u251c|+]", out)]
  expect_length(unique(nchar(grid)), 1L)
  # The class that a header names keeps every character, written escaped.
  d <- structure(data.frame(a = 1), class = c("my\tdf", "data.frame"))
  expect_true(startsWith(as.character(r8inspect(d))[[1L]], "<my\\tdf> 1 row"))
})

test_that("a character that reorders the text after it is escaped wherever R8 prints a text", {
  # U+202A to U+202E and U+2066 to U+2069 are escaped, and the marks U+200E,
  # U+200F, and U+061C stay.
  given <- "a\u202eb\u2066\u200e\u200f\u061c"
  shown <- "a\\u{202e}b\\u{2066}\u200e\u200f\u061c"
  holds <- function(x) {
    out <- paste(x, collapse = "\n")
    expect_match(out, shown, fixed = TRUE)
    expect_no_match(out, "[\u202a-\u202e\u2066-\u2069]")
  }
  expect_identical(as.character(r8span(given, "user_text")), shown)
  # A cell, a column's name, and a factor's level.
  r <- do.call(
    Raven,
    setNames(list(given, factor(given), 1L), c("note", "arm", given))
  )
  out <- format(r, output_type = "plain")
  expect_identical(
    lengths(regmatches(
      paste(out, collapse = ""),
      gregexpr(shown, paste(out, collapse = ""), fixed = TRUE)
    )),
    3L
  )
  holds(out)
  holds(as.character(r8inspect(r)))
  # A field.
  Note <- declare_in(
    "bidi",
    new_struct("Note", fields = list(text = type_character()))
  )
  holds(format(Note(given)))
  # A message that quotes a text.
  message <- conditionMessage(expect_error(r8select(r, paste0(given, "z"))))
  expect_match(message, "a\\u202eb\\u2066\u200e", fixed = TRUE)
  expect_no_match(message, "[\u202a-\u202e\u2066-\u2069]")
  # An R literal escapes the same characters, and R reads it back.
  text <- format(field(type_character(), default = given))[[1L]]
  literal <- "\"a\\u202eb\\u2066\u200e\u200f\u061c\""
  expect_identical(text, paste("<r8 field> character =", literal))
  expect_identical(eval(str2lang(literal)), given)
})

test_that("text changed outside R8 encodes without its roles", {
  t <- toupper(r8text("a", r8span("b", "strong")))
  expect_warning(out <- format(t, output_type = "ansi"), "plain copy")
  expect_identical(out, "AB")
})

test_that("a nested value whose type implements Display shows the impl's text", {
  types <- gbm_types()
  x <- gbm_value(types)
  declare_in(
    "demo",
    impl(
      Display,
      target = types$Split,
      methods = list(format = function(x, ...) {
        r8text(
          r8span(paste(length(x$train), "train"), "highlight"),
          " / ",
          length(x$test),
          " test"
        )
      })
    )
  )
  expect_identical(format(x)[[5L]], "  split: 10 train / 2 test")
  expect_identical(
    r8inspect(x)[[5L]],
    "  split      demo::SplitT  10 train / 2 test"
  )
  expect_identical(r8inspect(x, head = 0L)[[5L]], "  split      demo::SplitT")
  expect_identical(format(x$split), "10 train / 2 test")
  expect_match(format(x$split, output_type = "ansi"), "\033[1;", fixed = TRUE)
})

test_that("a Print impl returns text in the output type print() determines", {
  types <- gbm_types()
  x <- gbm_value(types)
  declare_in(
    "demo",
    impl(
      Print,
      target = types$GBM,
      methods = list(print = function(x, ...) {
        r8text(
          r8span("GBM", "highlight"),
          " in ",
          r8setting(key = "output_type", verbosity = 0L)
        )
      })
    )
  )
  expect_identical(
    capture.output(print(x, output_type = "plain")),
    "GBM in plain"
  )
  with_env(c(COLORTERM = ""), {
    expect_identical(
      capture.output(print(x, output_type = "ansi")),
      "\033[1;38;5;73mGBM\033[0m in ansi"
    )
  })
  with_opts(list(r8.output_type = "markdown"), {
    expect_identical(capture.output(print(x)), "GBM in markdown")
  })
  expect_identical(format(x)[[1L]], "<demo::GBMT>")
})

test_that("a table prints in 24-bit color under Ark, Positron's R kernel", {
  # Ark attaches this environment; standard output is no terminal there.
  under_ark <- function(code) {
    attach(new.env(), name = "tools:positron", warn.conflicts = FALSE)
    on.exit(detach("tools:positron", character.only = TRUE))
    code
  }
  skip_if("tools:positron" %in% search(), "Ark runs the tests")
  x <- Raven(a = 1:2)
  with_opts(list(r8.output_type = NULL), {
    with_env(c(NO_COLOR = "", R8_OUTPUT_TYPE = "", COLORTERM = ""), {
      under_ark({
        expect_identical(host_kind(), "positron")
        expect_match(
          capture.output(print(x)),
          "\033[38;2;",
          fixed = TRUE,
          all = FALSE
        )
        # A message has the styles in an interactive session alone.
        expect_identical(is.null(message_style()), !interactive())
        # The variable and the option decide before the host.
        with_env(c(NO_COLOR = "1"), {
          expect_no_match(capture.output(print(x)), "\033", fixed = TRUE)
        })
        with_opts(list(r8.output_type = "plain"), {
          expect_no_match(capture.output(print(x)), "\033", fixed = TRUE)
        })
      })
      expect_identical(host_kind() == "positron", .Platform$GUI == "Positron")
    })
  })
})

test_that("r8theme() replaces the styles of the roles it names", {
  th <- r8theme(
    type_name = list(color = "#FF0000"),
    bracket = list(color = NA)
  )
  expect_s3_class(th, "r8_theme")
  expect_identical(th[["type_name"]][["color"]], "#FF0000")
  expect_identical(th[["type_name"]][["index"]], 196L)
  expect_true(th[["type_name"]][["bold"]])
  expect_identical(th[["bracket"]][["color"]], NA_character_)
  x <- gbm_value(gbm_types())
  out <- with_env(
    c(COLORTERM = ""),
    format(x, output_type = "ansi", theme = th)
  )
  expect_match(
    out[[1L]],
    "^<\033\\[38;5;244mdemo::\033\\[0m\033\\[1;38;5;196mGBMT\033\\[0m>$"
  )
  with_opts(list(r8.theme = th), {
    expect_identical(
      with_env(c(COLORTERM = ""), format(x, output_type = "ansi")),
      out
    )
  })
  # The roles are the parameters, each of the type `R8::Style`.
  e <- expect_error(
    r8theme(mutd = list(bold = TRUE)),
    class = "r8_error_unknown_parameter"
  )
  expect_match(
    conditionMessage(e),
    "parameter `muted`, whose name is nearest",
    fixed = TRUE
  )
  e <- expect_error(
    r8theme(bracket = list(color = "teal")),
    class = "r8_error_value_problems_argument"
  )
  expect_match(
    conditionMessage(e),
    "`bracket$color` [pattern_mismatch]",
    fixed = TRUE
  )
  e <- expect_error(
    r8theme(muted = list(colour = "#000000")),
    class = "r8_error_value_problems_argument"
  )
  expect_match(conditionMessage(e), "`color`", fixed = TRUE)
  expect_error(
    r8theme(muted = list(bold = "yes")),
    class = "r8_error_value_problems_argument"
  )
  e <- expect_error(
    r8theme(list(bold = TRUE)),
    class = "r8_error_argument_unnamed"
  )
  expect_match(
    conditionMessage(e),
    "Argument 1 of `R8::theme` has no name.",
    fixed = TRUE
  )
  # A member that a style lacks is refused where it is `NULL` or `NA` too.
  for (cleared in list(NULL, NA)) {
    expect_error(
      r8theme(muted = list(weight = cleared)),
      class = "r8_error_value_problems_argument"
    )
  }
  # A field left out keeps the default; NA clears it.
  expect_identical(r8theme(muted = NULL)[["muted"]], r8theme()[["muted"]])
  expect_false(r8theme(strong = list(bold = NA))[["strong"]][["bold"]])
  expect_error(
    format(x, theme = list()),
    class = "r8_error_not_theme"
  )
  # A theme built by hand of another role or another style is no theme, as an
  # argument, as the option, and in its own print.
  by_hand <- function(...) structure(list(...), class = "r8_theme")
  expect_identical(
    format(x, theme = by_hand(muted = list(bold = TRUE))),
    format(x, theme = r8theme())
  )
  for (built in list(by_hand(mutd = list(bold = TRUE)), by_hand(muted = 3))) {
    expect_error(format(x, theme = built), class = "r8_error_not_theme")
    expect_error(format(built), class = "r8_error_not_theme")
    with_opts(list(r8.theme = built), {
      expect_error(format(x), class = "r8_error_not_theme")
    })
  }
  # The option that is no theme fails as an argument does, with its setter.
  op <- options(r8.theme = 3)
  on.exit(options(op))
  e <- expect_error(format(x), class = "r8_argument_error")
  expect_s3_class(e, "r8_error_not_theme")
  expect_match(
    conditionMessage(e),
    "options(r8.theme = NULL) uses R8's theme",
    fixed = TRUE
  )
})

test_that("a list lays out its elements with types inferred from R objects", {
  # A type of its own: an earlier test implements Display for SplitT.
  Split <- declare_in(
    "demo",
    new_struct(
      "SplitL",
      fields = list(
        train = type_vec(type_integer()),
        test = type_vec(type_integer())
      )
    )
  )
  x <- list(
    model = "GBM",
    n_trees = 500L,
    auc = c(0.81, 0.84, 0.79),
    split = Split(train = 1:3, test = 4L),
    list(a = 1, deep = list(b = list(c = 1))),
    when = as.Date("2026-11-20"),
    named = c(a = 1, b = 2),
    fn = mean,
    NULL
  )
  t <- r8inspect(x)
  expect_identical(
    as.character(t),
    c(
      "<list> 9 elements",
      "  model    character  \"GBM\"",
      "  n_trees  integer    500",
      "  auc      double[3]  0.81 0.84 0.79",
      "  split    demo::SplitL",
      "    train  integer[3]  1 2 3",
      "    test   integer[1]  4",
      "  [[5]]    list[2]",
      "    a     double  1",
      "    deep  list[1]",
      "      b  list[1]",
      "  when     Date       2026-11-20",
      "  named    double[2]  1 2",
      "  fn       function",
      "  [[9]]    NULL"
    )
  )
  spans <- attr(t, "r8_spans")
  expect_identical(
    spans$role[spans$line == 8L],
    c("muted", "type_other", "summary")
  )
  expect_identical(attr(t, "r8_depth")[9:11], c(2L, 2L, 3L))
  expect_identical(as.character(r8inspect(list())), "<list> 0 elements")
  expect_identical(
    as.character(r8inspect(unname(as.list(1:2)))),
    c("<list> 2 elements", "  [[1]]  integer  1", "  [[2]]  integer  2")
  )
  expect_error(
    r8inspect(lm(mpg ~ wt, mtcars)),
    class = "r8_error_not_inspect"
  )
})

test_that("a data frame lays out its columns as a table does, within the limits", {
  t <- r8inspect(iris)
  # The shape is written as a table's header writes it.
  expect_identical(t[[1L]], "<data.frame> 150 rows \u00d7 5 columns")
  expect_identical(
    t[[6L]],
    "  Species       factor (3 levels)  setosa setosa setosa setosa setosa setosa ..."
  )
  one <- r8inspect(data.frame(a = 1))
  expect_identical(one[[2L]], "  a  double  1")
  wide <- r8inspect(as.data.frame(matrix(0, 2, 5000)))
  expect_length(wide, 130L)
  expect_identical(wide[[130L]], "  4,872 more columns")
  nested <- r8inspect(list(df = head(mtcars, 2L)))
  expect_identical(
    nested[[2L]],
    "  df  table[2 x 11]  mpg cyl disp hp drat wt qsec vs ..."
  )
  long <- r8inspect(lapply(1:40, function(i) as.list(1:10)))
  # The lines of the nested lists count, and the twelfth list has six left.
  expect_identical(
    long[c(2L, 3L, 129L:131L)],
    c(
      "  [[1]]   list[10]",
      "    [[1]]   integer  1",
      "    [[6]]  integer  6",
      "    4 more elements",
      "  28 more elements"
    )
  )
  tb <- structure(
    list(a = 1:3),
    class = c("tbl_df", "tbl", "data.frame"),
    row.names = c(NA, -3L)
  )
  expect_identical(r8inspect(tb)[[1L]], "<tbl_df> 3 rows \u00d7 1 column")
})


# The value of `code` with the console `width` characters wide.
at_width <- function(width, code) {
  op <- options(width = width)
  on.exit(options(op))
  code
}

# Lines of text with the signs that a session writing UTF-8 shows in ASCII.
ascii <- function(x) {
  gsub(
    "\u2026",
    "...",
    gsub("\u00d7", "x", unclass(x), fixed = TRUE),
    fixed = TRUE
  )
}

test_that("r8inspect() of a table shows one line per column, its facts, and its rules", {
  r <- r8to_raven(
    data.frame(
      id = 1:12,
      dose = c(2.5, NA, 4, 1:9),
      arm = factor(rep(c("a", "b"), 6L)),
      when = as.POSIXct(1e9 + 1:12, tz = "UTC"),
      note = strrep(letters[1:12], 20L)
    ),
    rules = list(rule(id > 0)),
    verbosity = 0L
  )
  t <- ascii(at_width(80L, format(r8inspect(r))))
  expect_identical(
    t,
    c(
      "<raven table> 12 rows x 5 columns",
      "  id    integer            1 2 3 4 5 6 7 8 ...",
      "  dose  double             2.5 NA 4 1 2 3 4 5 ...",
      "  arm   factor (2 levels)  a b a b a b a b ...",
      "  when  POSIXct (UTC)      2001-09-09 01:46:41 +00:00 ...",
      "  note  character          \"aaaaaaaaaaaaaaaaaaaa\" \"bbbbbbbbbbbbbbbbbbbb\" ...",
      "rule: id > 0"
    )
  )
  expect_identical(
    at_width(80L, format(r8inspect(r, head = 2L)))[[2L]],
    "  id    integer            1 2 ..."
  )
  # str() of a value shows its structure; print() shows the grid.
  expect_identical(
    at_width(80L, utils::capture.output(str(r))),
    at_width(80L, utils::capture.output(print(r8inspect(r))))
  )
  expect_match(utils::capture.output(print(r))[[2L]], "^[^ ]")
  expect_error(r8inspect(r, head = -1L), class = "r8_error")
})

test_that("r8inspect() of a table aligns the names of every script by display width", {
  x <- data.frame(1L, 2L, 3L, 4L, 5L)
  names(x) <- c(
    "x",
    "\u03b4\u03cc\u03c3\u03b7",
    "\u03b4\u03bf\u0301\u03c3\u03b7",
    "\u0432\u043e\u0437\u0440\u0430\u0441\u0442",
    "\ub098\uc774"
  )
  r <- r8to_raven(x, verbosity = 0L)
  t <- at_width(80L, format(r8inspect(r)))[2:6]
  before <- substr(t, 1L, regexpr("integer", t, fixed = TRUE) - 1L)
  expect_identical(nchar(before, type = "width"), rep(11L, 5L))
})

test_that("r8inspect() of a declared table shows units, descriptions, and the type's rules first", {
  ns <- declare_in("inspect1", {
    Visit <- new_table_type(
      "Visit",
      columns = list(
        id = column(type_integer(), description = "Visit number"),
        w = column(type_double(min = 0), unit = "kg")
      ),
      rules = list(rule(w < 500))
    )
    Fit <- new_struct(
      "Fit",
      fields = list(data = field(Visit), n = field(type_integer()))
    )
    list(Visit = Visit, Fit = Fit)
  })
  v <- ns$Visit(id = 1:3, w = c(70, 80, 90))
  expect_identical(
    ascii(format(r8inspect(v))),
    c(
      "<inspect1::Visit table> 3 rows x 2 columns",
      "  id  integer      1 2 3",
      "    description: Visit number",
      "  w   double (kg)  70 80 90",
      "rule: w < 500"
    )
  )
  # A table in a field shows the same lines, one level deeper.
  expect_identical(
    format(r8inspect(ns$Fit(data = v, n = 3L))),
    c(
      "<inspect1::Fit>",
      "  data  inspect1::Visit  3 rows \u00d7 2 columns",
      "    id  integer      1 2 3",
      "      description: Visit number",
      "    w   double (kg)  70 80 90",
      "  n     integer          3"
    )
  )
})

test_that("r8size() gives bytes that print in IEC units with the exact count", {
  s <- r8size(r8to_raven(iris))
  expect_s3_class(s, "r8_size")
  expect_identical(
    as.numeric(s),
    as.numeric(utils::object.size(r8to_raven(iris)))
  )
  k <- structure(7240, class = "r8_size")
  expect_identical(format(k), "7.07 KiB (7,240 B)")
  expect_identical(utils::capture.output(print(k)), "7.07 KiB (7,240 B)")
  expect_identical(format(structure(120, class = "r8_size")), "120 B")
  # Arithmetic and comparison give plain numbers and logicals.
  expect_identical(s + 0, as.numeric(s))
  expect_identical(class(s * 2), "numeric")
  expect_identical(-s, -as.numeric(s))
  expect_true(s > 1024)
  expect_error(r8size(iris), class = "r8_error")
})

test_that("a factor of one level states its level in the singular", {
  t <- r8inspect(list(f = factor(c("u", NA))))
  expect_true(any(grepl("f  factor[2] (1 level)  u NA", t, fixed = TRUE)))
})

test_that("a sensitive field is withheld from the text of a value", {
  K <- declare_in("sensitive", {
    new_struct(
      "K",
      fields = list(
        user = type_character(),
        token = field(type_character(), sensitive = TRUE),
        pin = field(
          type_integer(allow_missing = TRUE),
          default = NA,
          sensitive = TRUE
        )
      )
    )
  })
  k <- K(user = "ana", token = "s3cret")
  expect_identical(
    format(k),
    c(
      "<sensitive::K>",
      "  user: \"ana\"",
      "  token: <sensitive>",
      "  pin: NA"
    )
  )
  expect_output(str(k), "token  character  <sensitive>", fixed = TRUE)
  # The value holds its content (`test-202-sensitive-fields.R`).
  expect_identical(r8expose(k, "token"), "s3cret")
})
