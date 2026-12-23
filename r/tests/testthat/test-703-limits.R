# test-703-limits.R
# ::R8::
# 2026- EDG rtemis.org

# Scenarios of limits: values, declarations, and lists that nest deeper than the
# stack of a process holds, arguments that R8's own routines do not expect, and
# functions that change a vector in place.

nested_list <- function(n) {
  out <- list(1)
  for (i in seq_len(n)) {
    out <- list(out)
  }
  out
}

sharing_table <- function(ns) {
  declare_in(ns, {
    new_struct(
      "W",
      fields = list(
        tab = type_table(columns = list(a = column(type_double(min = 0))))
      )
    )
  })
}

scenario(
  "F6",
  "a value that nests too deep is an error",
  situation = "A user builds a chain of values, each a field of the next, or puts a list of many levels into a field of JSON, as a recursive function or a parser may give it.",
  risk = "Each walk of the value takes a part of the stack per level, and the session ends.",
  result = "The value is refused with the limit, which every JSON parser reads, and with what holds a longer chain. A chain within the limit is printed, hashed, compared, written, and read.",
  code = {
    Node <- declare_in(
      "f7",
      new_struct("Node", fields = list(v = type_double()))
    )
    Node <- declare_in("f7", {
      new_struct(
        "Node",
        fields = list(v = type_double(), nx = optional(Node))
      )
    })
    chain <- function(n) {
      x <- Node(v = 0)
      for (i in seq_len(n)) {
        x <- Node(v = as.double(i), nx = x)
      }
      x
    }
    x <- chain(99L)
    expect_identical(r8validate(x), x)
    # The print shows the fields to `max_depth` (3) and each deeper value
    # as its one-line text.
    expect_length(format(x), 7L)
    expect_match(format(x)[[7L]], "nx: <f7::Node> v = 96, ", fixed = TRUE)
    expect_true(r8equal(r8from_json(Node, r8to_json(x)), x))
    expect_identical(r8hash(unserialize(serialize(x, NULL))), r8hash(x))
    expect_error(chain(200L), class = "r8_error_value_problems")
    J <- declare_in(
      "f7",
      new_struct("J", fields = list(j = type_semi_structured()))
    )
    for (n in c(200L, 1e5L)) {
      expect_error(J(j = nested_list(n)), class = "r8_error_value_problems")
      expect_error(
        r8update(nested_list(n)),
        class = "r8_error_too_deep"
      )
      expect_error(
        r8from_json(
          J,
          paste0(
            "{\"$type\":\"f7::J\",\"$types\":{\"f7::J\":1},\"j\":",
            strrep("[", n),
            strrep("]", n),
            "}"
          )
        ),
        class = "r8_error_value_problems"
      )
    }
  }
)

scenario(
  "F7",
  "a declaration without end, or that nests too deep, is an error",
  situation = "A user gives a field of a recursive type a default that leaves the field to its default, or builds a type by wrapping it many times.",
  risk = "The first value, or the declaration itself, ends the session.",
  result = "The declaration is refused, with the field and what to change.",
  code = {
    Node <- declare_in(
      "f8",
      new_struct("Node", fields = list(v = type_double()))
    )
    expect_error(
      declare_in("f8", {
        new_struct(
          "Node",
          fields = list(
            v = type_double(),
            nx = field(type_vec(Node), default = list(Node(v = 1)))
          )
        )
      }),
      class = "r8_error_declaration_failed"
    )
    nest <- function(n) {
      t <- type_double()
      for (i in seq_len(n)) {
        t <- type_vec(t)
      }
      declare_in("f8", new_struct("Deep", fields = list(a = t)))
    }
    expect_error(nest(150L), class = "r8_error_declaration_failed")
    expect_error(nest(1e4L), class = "r8_error_declaration_failed")
  }
)

scenario(
  "F8",
  "a method that calls itself without end is an error",
  situation = "A user's format, print, or generic method calls itself on the same value.",
  risk = "The calls go through R8's compiled code, and the session ends.",
  result = "R's own error of a recursion without end, and R8 works afterwards.",
  code = {
    out <- declare_in("f8b", {
      P <- new_struct("P", fields = list(x = type_double()))
      implement(format, P) <- function(x, ...) format(x)
      again <- generic("again", params(x, y = arg(P)))
      implement(again, P) <- function(x, y) again(x, y)
      list(P = P, again = again)
    })
    p <- out$P(x = 1)
    # A handler that R calls at the end of the stack has no room to run.
    caught <- function(e) tryCatch(e, error = function(e) "error")
    expect_identical(caught(format(p)), "error")
    expect_identical(caught(out$again(p, p)), "error")
    expect_identical(p$x, 1)
    expect_identical(r8validate(p), p)
  }
)

scenario(
  "F9",
  "a text in another encoding is translated, or refused where it cannot be",
  situation = "A user reads a file that was written in Latin-1, or cuts a string inside a character, and gives it to a field, a document, or the name of a variant.",
  risk = "The bytes are taken for UTF-8: the session ends, or the text is stored, hashed, and written with other letters.",
  result = "A text that R marks as Latin-1 is translated, and has the hash and the document of the same text in UTF-8. Bytes that are no text are an error that gives the position and what reads the file.",
  code = {
    Type <- declare_in("f9", {
      new_struct(
        "T",
        fields = list(
          s = type_character(),
          j = type_semi_structured(),
          m = optional(type_index_map(type_double())),
          f = optional(type_factor_open()),
          v = optional(type_vec(type_character()))
        )
      )
    })
    E <- declare_in("f9", {
      new_enum("E", variants = list(Warm = variant(), Cold = variant()))
    })
    latin1 <- "caf\xe9"
    Encoding(latin1) <- "latin1"
    unmarked <- "caf\xe9"
    cut <- rawToChar(charToRaw("W\u00e4rme")[1:2])
    Encoding(cut) <- "UTF-8"
    bytes <- "\xff\xfe"
    Encoding(bytes) <- "bytes"
    x <- Type(
      s = latin1,
      j = list(latin1),
      m = setNames(list(1), latin1),
      f = factor(latin1)
    )
    y <- Type(
      s = "caf\u00e9",
      j = list("caf\u00e9"),
      m = list("caf\u00e9" = 1),
      f = factor("caf\u00e9")
    )
    expect_true(r8equal(x, y))
    expect_identical(r8hash(x), r8hash(y))
    expect_identical(r8to_json(x), r8to_json(y))
    for (bad in list(cut, bytes, unmarked)) {
      expect_error(Type(s = bad, j = 1), class = "r8_error_value_problems")
      expect_error(
        Type(s = "a", j = list(bad)),
        class = "r8_error_value_problems"
      )
      expect_error(
        Type(s = "a", j = setNames(list(1), bad)),
        class = "r8_error_value_problems"
      )
      expect_error(
        Type(s = "a", j = 1, m = setNames(1, bad)),
        class = "r8_error_value_problems"
      )
      expect_error(
        Type(s = "a", j = 1, v = c("a", bad)),
        class = "r8_error_value_problems"
      )
      expect_error(Raven(a = c("a", bad)), class = "r8_error_value_problems")
      expect_error(
        r8is_variant(E@Warm, bad),
        "[not_utf8]",
        fixed = TRUE,
        class = "r8_argument_error"
      )
    }
    doc <- paste0(
      "{\"$type\":\"f9::T\",\"$types\":{\"f9::T\":1},\"",
      unmarked,
      "\":1}"
    )
    expect_error(
      r8from_json(Type, doc),
      class = "r8_error_json_not_utf8"
    )
    expect_error(
      r8from_json(Type, globalenv()),
      class = "r8_error_value_problems_argument"
    )
  }
)

scenario(
  "F10",
  "a long call ends when a time limit is reached",
  situation = "A user sets a time limit, or interrupts, while R8 checks, hashes, or writes a value of hundreds of thousands of values, or filters, orders, binds, and writes a table of millions of rows.",
  risk = "The call goes on to its end, whatever the user does.",
  result = "The call ends with R's own error of the time limit, which no class of R8's wraps, and R8 works afterwards.",
  code = {
    # The scenario allocates hundreds of MB.
    skip_on_cran()
    out <- declare_in("f10", {
      P <- new_struct("P", fields = list(x = type_double()))
      list(P = P, H = new_struct("H", fields = list(ps = type_vec(P))))
    })
    # R looks at the time every 0.05 s, so each call is one call of R8 whose
    # input makes it last at least 3 times that interval in a release build,
    # as measured on 2026-12-14 (Apple M5); the bind's table holds four
    # columns of the texts of `s`, 6 x 10^6 rows in all.
    h <- out$H(ps = rep(list(out$P(x = 1)), 1.2e6))
    x <- runif(3e6)
    s <- as.character(seq_len(3e6))
    r <- Raven(x = x, s = s)
    texts <- Raven(x = x, s1 = s, s2 = s, s3 = s, s4 = s)
    calls <- list(
      r8validate = r8validate,
      r8hash = r8hash,
      `r8to_json() of a struct` = r8to_json,
      `a struct's constructor` = function(h) out$H(ps = h$ps),
      r8filter = function(h) {
        r8filter(r, rule(log(x + exp(x)) > 1 && nchar(paste0("", x)) > 2))
      },
      r8sort = function(h) r8sort(r, "s"),
      rbind = function(h) rbind(texts, texts),
      `r8to_json() of a table` = function(h) r8to_json(r)
    )
    for (call in names(calls)) {
      e <- tryCatch(
        {
          setTimeLimit(elapsed = 0.01, transient = TRUE)
          calls[[call]](h)
          "done"
        },
        error = identity
      )
      setTimeLimit()
      expect_s3_class(e, "simpleError")
      expect_false(any(startsWith(class(e), "r8_")), info = call)
      expect_identical(
        conditionMessage(e),
        "reached elapsed time limit",
        info = call
      )
    }
    expect_identical(r8validate(out$P(x = 1)), out$P(x = 1))
  }
)

scenario(
  "F11",
  "data.table changes no value, whether the table was given or read",
  situation = "A user gives a data.table to a field, and turns a table that a field gives into a data.table. The user then changes both in place.",
  risk = "The value changes without a check, and holds what its type refuses.",
  result = "The value is as it was: the columns of a data.table given are copied, and a data.table made from what a field gives has columns of its own.",
  code = {
    skip_if_not_installed("data.table")
    W <- sharing_table("f11")
    dt <- data.table::data.table(a = as.numeric(1:1000))
    w <- converted(W(tab = dt))
    before <- r8hash(w)
    data.table::set(dt, 1L, "a", -1)
    data.table::setnames(dt, "a", "q")
    x <- w$tab
    data.table::setDT(x)
    data.table::set(x, 1L, "a", -1)
    y <- data.table::as.data.table(w$tab)
    data.table::set(y, j = "a", value = NULL)
    expect_identical(r8hash(w), before)
    expect_identical(r8validate(w), w)
  }
)

scenario(
  "F12",
  "a vector that data.table changes in place is found on demand",
  situation = "A user gives a data frame to a field, turns that data frame into a data.table with setDT(), and changes a column in place. Or the user calls set() on the data frame that a field gives.",
  risk = "The value changes without a check: the vectors are shared, since a copy of each would double the memory, and data.table does not ask R before it changes one.",
  result = "The value holds the change, and r8validate() reports it. A large data.table that is changed in place is held in a field of host_class(), which R8 does not check, and r8validate() checks it against a type where the code asks.",
  code = {
    skip_if_not_installed("data.table")
    W <- sharing_table("f12")
    df <- data.frame(a = runif(1000))
    w <- W(tab = df)
    data.table::setDT(df)
    data.table::set(df, 1L, "a", -1)
    expect_error(r8validate(w), class = "r8_error_value_problems")
    w <- W(tab = data.frame(a = runif(1000)))
    data.table::set(w$tab, 1L, "a", -1)
    expect_error(r8validate(w), class = "r8_error_value_problems")
    D <- declare_in("f12b", {
      new_struct(
        "D",
        fields = list(data = optional(host_class("data.table")))
      )
    })
    d <- D(data = data.table::data.table(a = c(1, -1)))
    data.table::set(d$data, 1L, "a", 2)
    expect_identical(d$data$a, c(2, -1))
    type <- type_table(columns = list(a = column(type_double(min = 0))))
    expect_error(
      r8validate(d$data, type = type),
      class = "r8_error_value_problems"
    )
  }
)

scenario(
  "F73",
  "a rule that nests too deep is an error",
  situation = "A user, or a program that writes rules, chains a test of one field into a rule of many levels: a call inside a call, or `||` after `||`.",
  risk = "The rule is accepted, and a document that holds it exceeds the nesting that a JSON reader takes, so the type's own document cannot be read.",
  result = "A rule of 58 levels is declared. A rule of 59 is refused with `too_deep`, which states the bound and that the calls `` `&&`(...) ``, `` `||`(...) ``, `` `+`(...) ``, and `` `*`(...) `` take any count of operands in one level.",
  code = {
    nested_rule <- function(levels) {
      e <- quote(a)
      for (i in seq_len(levels - 2L)) {
        e <- call("abs", e)
      }
      eval(bquote(rule(.(call(">", e, 0)), description = "m", id = "DEEP")))
    }
    S <- declare_in(
      "f73",
      new_struct(
        "S",
        fields = list(a = type_double()),
        rules = list(nested_rule(58L))
      )
    )
    expect_identical(r8validate(S(a = 1)), S(a = 1))
    e <- expect_error(
      declare_in(
        "f73",
        new_struct(
          "T",
          fields = list(a = type_double()),
          rules = list(nested_rule(59L))
        )
      ),
      class = "r8_error_declaration_failed"
    )
    expect_match(conditionMessage(e), "too_deep", fixed = TRUE)
    expect_match(conditionMessage(e), "at most 58 levels", fixed = TRUE)
    expect_match(conditionMessage(e), "`&&`(...), `||`(...)", fixed = TRUE)
  }
)
