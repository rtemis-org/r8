# test-201-session.R
# ::R8::
# 2026- EDG rtemis.org

# Scenarios of one session: a user declares a type at the console, builds
# values, and then changes the declaration.
#
# A script that is run again, and an exploration at the console, declare a type
# several times. The values of the earlier declaration are still there, and so
# are the structs that extend the type and the methods that take it.

scenario(
  "A1",
  "a type declared again unchanged changes nothing",
  situation = "A user runs the same script twice in one session.",
  risk = "The values that the first run built are refused, or differ from those of the second.",
  result = "The values are valid, and equal those of the second run.",
  code = {
    point <- function() {
      declare_in("a1", {
        new_struct("Point", fields = list(x = type_double(), y = type_double()))
      })
    }
    p <- point()(x = 1, y = 2)
    q <- point()(x = 1, y = 2)
    expect_identical(r8validate(p), p)
    expect_true(r8equal(p, q))
    expect_identical(r8hash(p), r8hash(q))
  }
)

scenario(
  "A2",
  "a value of an earlier declaration can be looked at, and is used once it is updated",
  situation = "A user declares a type again with its fields in another order, and then reads, changes, and compares a value built before.",
  risk = "A write replaces another field than the one it names, since each field has another position.",
  result = "The value prints and gives its fields by name. A write, a comparison, and a document are errors that say what differs. r8update() gives the value under the new declaration.",
  code = {
    p <- declare_in("a2", {
      new_struct(
        "Point",
        fields = list(x = type_double(min = 0), y = type_double())
      )
    })(x = 6, y = 2)
    Point <- declare_in("a2", {
      new_struct(
        "Point",
        fields = list(y = type_double(), x = type_double(min = 0))
      )
    })
    expect_identical(p$x, 6)
    expect_identical(as.list(p), list(x = 6, y = 2))
    shown <- paste(format(p), collapse = " ")
    expect_match(shown, "x: 6")
    expect_match(shown, "in the order x, y, and are in the order y, x")
    other <- "another declaration of.*in the order x, y.*r8update\\(\\) converts"
    expect_error(p$y <- 9, class = "r8_error_value_problems")
    expect_error(p["y"] <- list(9), class = "r8_error_value_problems")
    expect_error(p[["y"]] <- 9, class = "r8_error_value_problems")
    expect_error(
      r8equal(p, Point(x = 6, y = 2)),
      class = "r8_error_declaration_changed"
    )
    expect_error(r8to_json(p), class = "r8_error_value_problems")
    q <- r8update(p)
    expect_true(r8equal(q, Point(x = 6, y = 2)))
    expect_identical(q, Point(x = 6, y = 2))
    q$y <- 9
    expect_identical(as.list(q), list(y = 9, x = 6))
    expect_identical(r8update(q), q)
  }
)

scenario(
  "A3",
  "a value that the new declaration does not admit is not updated",
  situation = "A user declares a type again with a tighter bound, or with a new field that has no default. A value built before is outside the bound, and lacks the field.",
  risk = "The value is written or hashed as one of the new declaration, or becomes a field of another value.",
  result = "Every use of the value is an error, and so is r8update(), which names what the value lacks or violates.",
  code = {
    p <- declare_in("a3", {
      new_struct("Point", fields = list(x = type_double(min = 0)))
    })(x = 3)
    Point <- declare_in("a3", {
      new_struct(
        "Point",
        fields = list(x = type_double(min = 5), z = type_double())
      )
    })
    Holder <- declare_in("a3", {
      new_struct("Holder", fields = list(p = Point))
    })
    expect_error(r8validate(p), class = "r8_error_value_problems")
    expect_error(r8to_json(p), class = "r8_error_value_problems")
    expect_error(r8hash(p), class = "r8_error_value_problems")
    expect_error(Holder(p = p), class = "r8_error_value_problems")
    expect_error(p$x <- 6, class = "r8_error_value_problems")
    expect_error(r8update(p), class = "r8_error_update_refused")
    declare_in("a3", {
      new_struct(
        "Point",
        fields = list(
          x = type_double(min = 5),
          z = field(type_double(na = TRUE), default = NA)
        )
      )
    })
    expect_error(r8update(p), class = "r8_error_value_problems")
  }
)

scenario(
  "A4",
  "a method refuses a value of an earlier declaration",
  situation = "A user declares a type again with a tighter bound, and passes a value built before, outside the bound, to a function that takes the type, to a generic that dispatches on it, and to a method of a base generic.",
  risk = "The function receives a value outside the bound.",
  result = "Each call is an error that says what differs.",
  code = {
    out <- declare_in("a4", {
      Dose <- new_struct("Dose", fields = list(mg = type_double(min = 0)))
      give <- generic("give", params(x, dose = arg(Dose)))
      implement(give, type_vec(type_double())) <- function(x, dose) x * dose$mg
      size <- generic("size", params(x))
      implement(size, Dose) <- function(x) x$mg
      implement(summary, Dose) <- function(object, ...) object$mg
      list(Dose = Dose, give = give, size = size)
    })
    d <- out$Dose(mg = 500)
    calls <- function() {
      c(out$give(2, d), out$size(d), summary(d))
    }
    expect_identical(calls(), c(1000, 500, 500))
    declare_in("a4", {
      Dose <- new_struct(
        "Dose",
        fields = list(mg = type_double(min = 0, max = 100))
      )
    })
    other <- "was double \\[0, Inf\\), and is double \\[0, 100\\]"
    expect_error(out$give(2, d), class = "r8_error_value_problems_argument")
    expect_error(out$size(d), class = "r8_error_declaration_changed_dispatch")
    expect_error(summary(d), class = "r8_error_declaration_changed")
    # A value of the new declaration, and the earlier declaration again.
    expect_error(r8update(d), class = "r8_error_value_problems")
    d2 <- out$Dose(mg = 50)
    expect_identical(
      c(out$give(2, d2), out$size(d2), summary(d2)),
      c(100, 50, 50)
    )
    declare_in("a4", {
      Dose <- new_struct("Dose", fields = list(mg = type_double(min = 0)))
    })
    expect_identical(calls(), c(1000, 500, 500))
  }
)

scenario(
  "A5",
  "a struct is refused once the struct it extends changes",
  situation = "A user declares a struct and another that extends it, builds a value of the child, and declares the parent again with another field.",
  risk = "The child keeps the fields of the earlier parent, and methods of the parent meet a value of another shape.",
  result = "The declaration warns that the child is stale. The child is refused until it is declared again.",
  code = {
    ty <- declare_in("a5", {
      Base <- new_struct("Base", fields = list(a = type_double()))
      Child <- new_struct(
        "Child",
        fields = list(b = type_double()),
        extends = Base
      )
      list(Base = Base, Child = Child)
    })
    x <- ty$Child(a = 1, b = 2)
    expect_warning(
      declare_in("a5", {
        Base <- new_struct(
          "Base",
          fields = list(a = type_double(), c = type_double())
        )
      }),
      class = "r8_warning_declaration_leaves_stale"
    )
    expect_error(ty$Child(a = 1, b = 2), class = "r8_error_value_problems")
    expect_error(r8validate(x), class = "r8_error_value_problems")
  }
)

scenario(
  "A6",
  "a value of a variant that is gone is refused where R8 checks it",
  situation = "A user declares an enum again without one of its variants. A value of that variant was built before.",
  risk = "Code that handles every variant meets one that it does not know.",
  result = "Validation, a document, and r8update() are errors that name the variant.",
  code = {
    Kind <- declare_in("a6", {
      new_enum(
        "Kind",
        variants = list(A = variant(), B = variant(), C = variant())
      )
    })
    k <- Kind@C
    declare_in("a6", {
      new_enum("Kind", variants = list(A = variant(), B = variant()))
    })
    expect_identical(r8variant_name(k), "C")
    gone <- "the declaration in this session has no variant `C`"
    expect_error(r8validate(k), class = "r8_error_value_problems")
    expect_error(r8to_json(k), class = "r8_error_value_problems")
    expect_error(r8update(k), class = "r8_error_update_refused")
  }
)

scenario(
  "A7",
  "a changed rule applies to a value once it is updated",
  situation = "A user declares a type again with a stricter rule, and uses values built before, of which one violates the rule.",
  risk = "The earlier rule still runs, or no rule does.",
  result = "The values are refused until r8update(), which runs the new rule.",
  code = {
    I <- declare_in("a7", {
      new_struct("I", fields = list(lo = type_double(), hi = type_double()))
    })
    bad <- I(lo = 5, hi = 1)
    good <- I(lo = 1, hi = 5)
    declare_in("a7", {
      new_struct(
        "I",
        fields = list(lo = type_double(), hi = type_double()),
        rules = list(rule(lo <= hi))
      )
    })
    differ <- "the rules of `a7::I` differ"
    expect_error(r8validate(good), class = "r8_error_value_problems")
    expect_error(good$hi <- 9, class = "r8_error_value_problems")
    expect_error(r8update(bad), class = "r8_error_value_problems")
    x <- r8update(list(a = good, b = 1))
    expect_identical(x$b, 1)
    expect_error(x$a$hi <- 0, class = "r8_error_value_problems")
    x$a$hi <- 9
    expect_identical(x$a$hi, 9)
  }
)

scenario(
  "A8",
  "a method or a generic declared again replaces the earlier one",
  situation = "A user corrects the body of a method and runs its declaration again, then declares the generic again and the method after it.",
  risk = "Calls run the earlier method, which the dispatch of R8 keeps for speed.",
  result = "The next call runs the method that was declared last.",
  code = {
    P <- declare_in("a8", new_struct("P", fields = list(a = type_double())))
    size <- declare_in("a8", generic("size", params(x)))
    declare_in("a8", implement(size, P) <- function(x) "first")
    expect_identical(size(P(a = 1)), "first")
    declare_in("a8", implement(size, P) <- function(x) "second")
    expect_identical(size(P(a = 1)), "second")
    size <- declare_in("a8", generic("size", params(x)))
    declare_in("a8", implement(size, P) <- function(x) "third")
    expect_identical(size(P(a = 1)), "third")
  }
)


scenario(
  "A9",
  "an agent calls a typed function from a document",
  situation = "A user declares a typed function with described parameters, gives an agent its schema, and runs the documents of a call that the agent writes.",
  risk = "A document runs a function that the user did not offer, or runs with an argument of the wrong type, or reports one problem at a time.",
  result = "The schema states each parameter with its type, default, and description. A document of a call runs only a function the user named, and a document with problems is refused with every problem, each at its path in the document, before the function runs.",
  code = {
    clip <- declare_in("a9", {
      new_function(
        "clip",
        function(
          x = arg(type_vec(type_double()), description = "The values."),
          lo = arg(type_double(), 0, description = "The lower bound."),
          hi = arg(type_double(), description = "The upper bound.")
        ) {
          pmin(pmax(x, lo), hi)
        },
        rules = list(order = rule(lo <= hi))
      )
    })
    schema <- gsub("[[:space:]]+", " ", r8to_json_schema(clip))
    expect_match(
      schema,
      '"hi": { "type": "number", "description": "The upper bound." }',
      fixed = TRUE
    )
    expect_match(schema, '"required": [ "x", "hi" ]', fixed = TRUE)
    expect_identical(
      r8call_from_json(
        list(clip),
        '{"$function": "a9::clip", "arguments": {"x": [-1, 2], "hi": 1}}'
      ),
      c(0, 1)
    )
    e <- expect_error(
      r8call_from_json(
        list(clip),
        '{"$function": "a9::clip", "arguments": {"x": ["a"], "lo": 2, "hi": "b"}}'
      ),
      class = "r8_error_value_problems_argument"
    )
    expect_setequal(
      e[["problems"]][["path"]],
      c("/arguments/x/0", "/arguments/hi")
    )
    expect_identical(
      r8check_call(
        list(clip),
        '{"$function": "base::system", "arguments": {}}'
      )[[
        "code"
      ]],
      "unknown_function"
    )
  }
)

scenario(
  "A10",
  "a loop of conversions prints one message and one count",
  situation = "A user builds 10,000 values in a loop from integers, for a field that holds doubles, in a script and then at the console.",
  risk = "The console fills with one message for each value, or the conversions pass without a word.",
  result = "The first call prints its message. The other calls are counted, and one message states their number and their values when the top-level expression ends. The next expression prints its first message again.",
  how = "installed",
  code = {
    out <- run_r(
      character(),
      c(
        "suppressPackageStartupMessages(library(R8))",
        "options(r8.namespace = 'demo')",
        "P <- new_struct('P', fields = list(x = type_double()))",
        "v <- lapply(1:10000, function(i) P(x = i))",
        "w <- P(x = 1L)",
        "cat('done\\n')"
      )
    )
    info <- paste(out, collapse = "\n")
    expect_identical(
      sum(out == "Converted 1 value given to `demo::P`. [converted]"),
      2L,
      info = info
    )
    expect_identical(
      out[grep("further", out)],
      "Converted values given to `demo::P` in 9,999 further calls. [converted_repeated]",
      info = info
    )
    expect_true(
      "  `x`: 9,999 integers stored as doubles [stored_as_double]" %in% out,
      info = info
    )
    expect_identical(out[[length(out)]], "done", info = info)
  }
)

scenario(
  "A11",
  "every handler sees every conversion",
  situation = "A user muffles the messages of a loop with suppressMessages(), and later in the same script turns a conversion into an error with a handler, after the same conversion printed its message.",
  risk = "The muffled loop prints a count after it, or the handler misses the conversion and the script goes on.",
  result = "Each call signals its message, which a handler sees before R8 prints or counts it: suppressMessages() leaves nothing to print, and the handler sees the call.",
  code = {
    P <- declare_in(
      "cm7",
      new_struct("P", fields = list(x = type_double()))
    )
    command_end()
    expect_identical(
      printed(suppressMessages(
        for (i in 1:100) {
          P(x = i)
        }
      )),
      character()
    )
    expect_null(command_end())
    expect_length(printed(P(x = 1L)), 2L)
    expect_error(
      withCallingHandlers(
        for (i in 1:100) {
          P(x = i)
        },
        r8_conversion = function(m) stop("strict")
      ),
      "strict"
    )
    command_end()
  }
)

scenario(
  "A12",
  "a conversion or a note heard by no handler is counted without its signal",
  situation = "A script converts values in loops at the top level, inside tryCatch() for errors, under a handler of warnings, and under handlers of messages that R establishes in each of its ways: withCallingHandlers() under another name and through do.call(), tryCatch(), suppressMessages(), rlang's try_fetch(), a global handler, and a handler 50 frames deep. It then indexes a column of a table whose rule the result leaves, in a loop under a handler of `r8_rules` and in a loop inside tryCatch() for errors.",
  risk = "A handler of messages misses the repeated calls, or a loop that no handler hears pays for a signal at every call.",
  result = "R8 finds each handler of messages, which sees every call of its loop. A call that only handlers of other conditions surround, after its messages have printed in the command, is counted without its signal, and the command's end states the count.",
  how = "installed",
  code = {
    # rlang's try_fetch() when the library holds rlang, without a dependency.
    rlang <- if (nzchar(system.file(package = "rlang"))) "TRUE" else "FALSE"
    out <- run_r(
      character(),
      c(
        "suppressPackageStartupMessages(library(R8))",
        "options(r8.namespace = 'demo')",
        "P <- new_struct('P', fields = list(x = type_double()))",
        "heard <- function() .Call(R8:::.r8_c_heard, environment())",
        "deep <- function(k, f) if (k == 0L) f() else deep(k - 1L, f)",
        "cat('check', R8:::r8_hearing_check(), '\\n')",
        "cat('unheard', heard(), tryCatch(heard(), error = identity), withCallingHandlers(heard(), warning = identity), deep(30L, heard), '\\n')",
        "cat('heard', withCallingHandlers(heard(), message = identity), withCallingHandlers(heard(), r8_conversion = identity), tryCatch(heard(), message = identity), suppressMessages(heard()), deep(50L, heard), '\\n')",
        "n <- 0L",
        "count <- function(m) { n <<- n + 1L; invokeRestart('muffleMessage') }",
        "h <- withCallingHandlers",
        "h(for (i in 1:50) P(x = i), message = count)",
        "do.call(withCallingHandlers, list(quote(for (i in 1:50) P(x = i)), r8_conversion = count))",
        "for (i in 1:50) tryCatch(P(x = i), message = function(m) n <<- n + 1L)",
        "deep(50L, function() withCallingHandlers(for (i in 1:50) P(x = i), message = count))",
        paste0(
          "if (",
          rlang,
          ") rlang::try_fetch(for (i in 1:50) P(x = i), ",
          "message = function(m) { n <<- n + 1L; rlang::cnd_muffle(m) }) else n <- n + 50L"
        ),
        "globalCallingHandlers(message = count)",
        "for (i in 1:50) P(x = i)",
        "globalCallingHandlers(NULL)",
        "cat('seen', n, '\\n')",
        "suppressMessages(for (i in 1:50) P(x = i))",
        "tryCatch(for (i in 1:50) P(x = i), error = identity)",
        "withCallingHandlers(for (i in 1:50) P(x = i), warning = identity)",
        "bp <- r8to_raven(data.frame(sbp = c(120, 130), dbp = c(80, 85)), rules = list(PRESSURES = rule(dbp < sbp)), verbosity = 0L)",
        "cat('heard notes', withCallingHandlers(heard(), r8_rules = identity), withCallingHandlers(heard(), r8_cost = identity), '\\n')",
        "m <- 0L",
        "withCallingHandlers(for (i in 1:50) bp['sbp'], r8_rules = function(c) { m <<- m + 1L; invokeRestart('muffleMessage') })",
        "cat('seen rules', m, '\\n')",
        "tryCatch(for (i in 1:50) bp['sbp'], error = identity)",
        "cat('done\\n')"
      )
    )
    info <- paste(out, collapse = "\n")
    expect_true("check TRUE " %in% out, info = info)
    expect_true("unheard FALSE FALSE FALSE FALSE " %in% out, info = info)
    expect_true("heard TRUE TRUE TRUE TRUE TRUE " %in% out, info = info)
    expect_true("seen 300 " %in% out, info = info)
    expect_true("heard notes TRUE TRUE " %in% out, info = info)
    expect_true("seen rules 50 " %in% out, info = info)
    expect_identical(
      out[grep("rules_dropped_repeated", out)],
      "Rules dropped in 49 further calls of `[`. [rules_dropped_repeated]",
      info = info
    )
    expect_identical(
      out[grep("converted_repeated", out, fixed = TRUE)],
      rep(
        "Converted values given to `demo::P` in 49 further calls. [converted_repeated]",
        2L
      ),
      info = info
    )
    expect_identical(
      sum(out == "Converted 1 value given to `demo::P`. [converted]"),
      2L,
      info = info
    )
    expect_identical(out[[length(out)]], "done", info = info)
  }
)

scenario(
  "A13",
  "the parts of an R object that a type does not hold are refused, and discarded on request",
  situation = "A user builds a value from the result of quantile(), whose names the field does not hold, and conforms a list read from a file in which the member site is misspelled sitee.",
  risk = "R8 drops the names and the misspelled member without a word, so the field site stays empty and nothing shows why.",
  result = "Construction refuses the names and gives the call that removes them. r8conform() refuses both, and suggests the field's name and the argument that permits each change; with remove_attributes = TRUE and drop_members = TRUE it makes the changes and states each in one message.",
  code = {
    S <- declare_in(
      "sc13",
      new_struct(
        "S",
        fields = list(
          w = type_vec(type_double()),
          site = field(type_character(na = TRUE), default = NA)
        )
      )
    )
    q <- stats::quantile(c(1, 2, 3))
    e <- tryCatch(S(w = q), error = identity)
    expect_identical(e$problems$code, "unknown_attributes")
    expect_identical(
      vapply(e$suggestions, `[[`, "", "text"),
      "remove the names with `unname(x)`"
    )
    given <- list(w = q, sitee = "north")
    e <- tryCatch(r8conform(given, S), error = identity)
    expect_setequal(e$problems$code, c("unknown_attributes", "unknown_field"))
    expect_setequal(
      vapply(e$suggestions, `[[`, "", "text"),
      c(
        "rename `sitee` to `site`",
        "drop the members that are not fields with `drop_members = TRUE` in `r8conform()`",
        "remove the names with `remove_attributes = TRUE` in `r8conform()`"
      )
    )
    got <- conversion_lines(
      r8conform(given, S, remove_attributes = TRUE, drop_members = TRUE)
    )
    expect_identical(
      got$lines,
      c(
        "  `sitee`: a member that is not a field, dropped [members_dropped]",
        "  `w`: the attribute \"names\" removed [attributes_removed]"
      )
    )
    expect_identical(got$value$w, unname(q))
  }
)

scenario(
  "A14",
  "a factor whose levels are in another order is refused, and re-coded on request",
  situation = "A user declares a field of the levels lo and hi, in that order, and gives it factor(x), whose levels R sorts, hi before lo.",
  risk = "The codes of the factor are read under the declared levels, so that every lo becomes hi; or the order changes without a word, and with it the reference level of a model.",
  result = "Construction refuses the factor, with the call that orders its levels and the argument that re-codes it. r8conform() with reorder_levels = TRUE re-codes it by its labels and states the change.",
  code = {
    G <- declare_in(
      "sc14",
      new_struct("G", fields = list(g = type_factor(c("lo", "hi"))))
    )
    x <- c("lo", "hi", "lo")
    e <- tryCatch(G(g = factor(x)), error = identity)
    expect_identical(e$problems$code, "levels_order")
    expect_match(
      vapply(e$suggestions, `[[`, "", "text"),
      "`factor(x, levels = c(\"lo\", \"hi\"))`, or with `reorder_levels = TRUE`",
      fixed = TRUE
    )
    got <- conversion_lines(
      r8conform(list(g = factor(x)), G, reorder_levels = TRUE)
    )
    expect_identical(
      got$lines,
      "  `g`: levels \"hi\", \"lo\" reordered to \"lo\", \"hi\" [levels_reordered]"
    )
    expect_identical(got$value$g, factor(x, levels = c("lo", "hi")))
  }
)

scenario(
  "A15",
  "a date-time below the microsecond is refused, and rounded on request",
  situation = "A user gives a field date-times read from a log that records them to the nanosecond.",
  risk = "R8 rounds the times without a word, so that two events a nanosecond apart become one time, or a value read back from a file differs from the value in the session.",
  result = "Construction refuses the times, with three ways to round them: R's expression, round_to_microsecond = TRUE in a conversion, and the same flag on the type. The argument rounds them and states the change; the type's flag rounds them without a message, since the declaration states it.",
  code = {
    t <- declare_in("sc15", {
      list(
        L = new_struct("L", fields = list(t = type_posixct(zone = "UTC"))),
        R = new_struct(
          "R",
          fields = list(
            t = type_posixct(zone = "UTC", round_to_microsecond = TRUE)
          )
        )
      )
    })
    t0 <- .POSIXct(1.0000004, tz = "UTC")
    e <- tryCatch(t$L(t = t0), error = identity)
    expect_identical(e$problems$code, "not_microsecond")
    expect_match(
      vapply(e$suggestions, `[[`, "", "text"),
      "`round_to_microsecond = TRUE` in the type",
      fixed = TRUE
    )
    got <- conversion_lines(
      r8conform(list(t = t0), t$L, round_to_microsecond = TRUE)
    )
    expect_identical(
      got$lines,
      "  `t`: a date-time rounded to the nearest microsecond [datetime_rounded]"
    )
    declared <- unconverted(t$R(t = t0))
    expect_identical(unclass(declared$t), unclass(got$value$t))
    expect_identical(got$value$t, .POSIXct(1, tz = "UTC"))
  }
)

scenario(
  "A16",
  "a grouped tibble or a keyed data.table given for a table field is stored as a data frame, with a message",
  situation = "A user groups a table with dplyr, or keys a data.table, and gives it to a struct's table field.",
  risk = "R8 stores a plain data frame without a word, so that the groups or the key are gone and a later step that relies on them gives other results; or R8 refuses the table, and every dplyr pipeline needs a call of ungroup() first.",
  result = "Construction stores the columns as a plain data frame and states the change, naming the groups or the key that it drops. r8conform() makes the change without a message, since it names the type. An attribute that no table keeps is refused, with the call that removes it.",
  code = {
    skip_if_not_installed("dplyr")
    group_by <- getExportedValue("dplyr", "group_by")
    Trial <- declare_in(
      "sc16",
      new_struct(
        "Trial",
        fields = list(
          visits = type_table(
            columns = list(id = type_integer(), arm = type_character())
          )
        )
      )
    )
    v <- data.frame(id = 1:4, arm = c("a", "b", "a", "b"))
    got <- conversion_lines(Trial(visits = group_by(v, arm)))
    expect_identical(
      got$lines,
      "  `visits`: a grouped tibble stored as a data frame, its groups by `arm` dropped [stored_as_data_frame]"
    )
    expect_identical(got$value$visits, v)
    conformed <- unconverted(r8conform(list(visits = group_by(v, arm)), Trial))
    expect_identical(conformed$visits, v)
    attr(v, "source") <- "visits.csv"
    e <- tryCatch(Trial(visits = v), error = identity)
    expect_identical(e$problems$code, "unknown_attributes")
    expect_identical(
      vapply(e$suggestions, `[[`, "", "text"),
      "remove the attribute with `attr(x, \"source\") <- NULL`"
    )
  }
)

scenario(
  "A17",
  "a list of date-times in one zone given for a map keeps the zone, and two zones are refused",
  situation = "A user takes the last visit of each site with lapply(split(times, site), max), a named list of date-times, and gives it to a map of date-times of any zone.",
  risk = "R8 stores the times in the session's zone without a word, so that a time in Tokyo prints as a time in another zone; or, given times in two zones, it keeps one zone for both.",
  result = "Construction stores the map as one vector in the zone of its times, and states that it stored the list as a vector. Times in two zones are refused, with the call that gives them one zone.",
  code = {
    Sites <- declare_in(
      "sc17",
      new_struct(
        "Sites",
        fields = list(last = type_btree_map(type_posixct_open()))
      )
    )
    times <- .POSIXct(c(0, 3600, 7200), tz = "Asia/Tokyo")
    last <- lapply(split(times, c("a", "b", "b")), max)
    got <- conversion_lines(Sites(last = last))
    expect_identical(
      got$lines,
      "  `last`: a named list stored as a named vector [stored_as_map]"
    )
    expect_identical(got$value$last, c(a = times[[1L]], b = times[[3L]]))
    mixed <- list(a = last$a, b = .POSIXct(7200, tz = "UTC"))
    e <- tryCatch(Sites(last = mixed), error = identity)
    expect_identical(e$problems$code, "zones_differ")
    expect_identical(
      vapply(e$suggestions, `[[`, "", "text"),
      "give the date-times one zone, as one vector: `.POSIXct(unlist(x), tz = attr(x[[1]], \"tzone\"))`"
    )
  }
)

scenario(
  "A18",
  "a function that writes a column of a raven of 100 columns returns the raven",
  situation = "A user writes a function that replaces a column of a raven of 100 columns and returns it, labels the raven with attr(), and saves it.",
  risk = "R copies an object of 64 or more elements inside a wrapper of its own, which a reader that knows a raven by its class alone reads as a plain list: the write in the function fails, or the label takes away its type, while the same code works on a raven of 10 columns.",
  result = "The copy is the raven at every width: the write in a function, the label, and a save and a load keep its type, and its hash is that of the raven built directly; a write to the labeled raven is refused and names the label (unknown_attributes).",
  code = {
    wide <- as.data.frame(
      stats::setNames(as.list(as.double(1:100)), paste0("x", 1:100))
    )
    v <- r8to_raven(wide)
    twice <- function(r) {
      r$x1 <- r$x1 * 2
      r
    }
    w <- twice(v)
    expect_identical(w$x1, 2)
    wide$x1 <- 2
    expect_identical(r8hash(w), r8hash(r8to_raven(wide)))
    expect_identical(twice(w)$x1, 4)
    attr(w, "label") <- "wide"
    expect_identical(r8hash(w), r8hash(r8to_raven(wide)))
    e <- tryCatch(twice(w), r8_error_value_problems = identity)
    expect_identical(e$problems$code, "unknown_attributes")
    saved <- unserialize(serialize(w, NULL))
    expect_identical(r8hash(saved), r8hash(w))
  }
)

scenario(
  "A27",
  "a rule with a minus of a number in parentheses prints a text that reads back to it",
  situation = "A user writes rule(x > -(1L)), prints it, and copies the printed rule into a script.",
  risk = "The print drops the parentheses, x > -1L, which R8 reads as the negative literal: the copied rule is another rule.",
  result = "The rule prints as x > -(1L), and the printed text reads back to the same rule.",
  code = {
    r <- rule(x > -(1L))
    text <- r8_rule_text(unclass(r)[["invariant"]])
    expect_identical(text, "x > -(1L)")
    again <- eval(str2lang(paste0("rule(", text, ")")))
    expect_identical(unclass(again)[["invariant"]], unclass(r)[["invariant"]])
  }
)

scenario(
  "A28",
  "a function that drops duplicated rows is refused where it adds a row or moves a column",
  situation = "A user writes drop_duplicates() for a cleaning script, declares with `ensures` that its result has no more rows than its table and the same columns in the same order, and later replaces the body by a merge() with the table of the distinct keys.",
  risk = "merge() repeats a row for each match and puts the key first: the table has the right type, so the rows counted twice and the moved column reach the analysis.",
  result = "The first body passes. The call of the second is refused after the body, and the message names each guarantee that the result violates and the sizes and the names that it compared.",
  code = {
    drop_with <- function(fn) {
      formals(fn) <- alist(
        x = arg(type_dyn(Table)),
        by = arg(type_vec(type_character()), columns_of = "x")
      )
      declare_in("a28", {
        new_function(
          "drop_duplicates",
          fn,
          ensures = list(
            no_new_row = rule(nrow(.result) <= nrow(x)),
            same_columns = rule(colnames(.result) == colnames(x)),
            same_types = rule(column_types(.result) == column_types(x))
          ),
          return_type = type_dyn(Table)
        )
      })
    }
    visits <- Raven(
      sbp = c(120, 135, 118, 121),
      id = c("p1", "p2", "p1", "p1"),
      day = c(1L, 1L, 2L, 1L)
    )
    drop_duplicates <- drop_with(function() {
      x[!duplicated(as.data.frame(x)[by]), ]
    })
    kept <- drop_duplicates(visits, by = c("id", "day"))
    expect_identical(kept$sbp, c(120, 135, 118))
    drop_duplicates <- drop_with(function() {
      d <- as.data.frame(x)
      r8to_raven(merge(d, d[by], by = by))
    })
    e <- expect_error(
      drop_duplicates(visits, by = c("id", "day")),
      class = "r8_error_value_problems_result"
    )
    text <- conditionMessage(e)
    expect_match(text, "breaks 3 of its guarantees", fixed = TRUE)
    expect_match(text, "nrow(x) = 4", fixed = TRUE)
    expect_match(text, "guarantee `same_columns`", fixed = TRUE)
  }
)

scenario(
  "A29",
  "a filter of cells keeps the genes and the order of the cells, or is refused",
  situation = "A user filters a matrix of counts, with genes in rows and cells in columns, to the cells with at least `min_genes` genes, and a colleague changes the body to sort the cells by their number of genes and to drop the genes without a count.",
  risk = "The matrix is a valid matrix of counts, and the labels of the cells, kept in another object in the first order, are then read against the wrong cells.",
  result = "The first body passes, also where one cell or none is left, and a matrix without names is refused before the body. The call of the second is refused, and the message names the guarantee on the genes and the one on the order of the cells.",
  code = {
    filter_with <- function(fn) {
      formals(fn) <- alist(
        counts = arg(type_matrix(type = type_integer(min = 0L))),
        min_genes = arg(type_integer(min = 0L), 1L)
      )
      declare_in("a29", {
        new_function(
          "filter_cells",
          fn,
          ensures = list(
            same_genes = rule(rownames(.result) == rownames(counts)),
            cells_in_order = rule(is_subsequence(
              colnames(.result),
              colnames(counts)
            ))
          ),
          return_type = type_matrix(type = type_integer(min = 0L))
        )
      })
    }
    counts <- matrix(
      c(1L, 0L, 0L, 2L, 3L, 0L, 0L, 0L, 0L),
      nrow = 3L,
      dimnames = list(c("CD3D", "MS4A1", "NKG7"), c("c1", "c2", "c3"))
    )
    filter_cells <- filter_with(function() {
      counts[, colSums(counts > 0L) >= min_genes, drop = FALSE]
    })
    expect_identical(filter_cells(counts), counts[, 1:2])
    expect_identical(filter_cells(counts, 2L), counts[, 2L, drop = FALSE])
    # No cell is left, and R holds no names of a dimension of size 0.
    expect_identical(dim(filter_cells(counts, 3L)), c(3L, 0L))
    expect_error(
      filter_cells(unname(counts), 3L),
      class = "r8_error_value_problems_argument"
    )
    filter_cells <- filter_with(function() {
      genes <- colSums(counts > 0L)
      by_genes <- order(genes, decreasing = TRUE)
      cells <- by_genes[genes[by_genes] >= min_genes]
      counts[rowSums(counts) > 0L, cells, drop = FALSE]
    })
    e <- expect_error(
      filter_cells(counts),
      class = "r8_error_value_problems_result"
    )
    text <- conditionMessage(e)
    expect_match(text, "guarantee `same_genes`", fixed = TRUE)
    expect_match(text, "guarantee `cells_in_order`", fixed = TRUE)
  }
)

scenario(
  "A30",
  "a step that adds columns is refused where it replaces one of the table's",
  situation = "A user writes add_z_scores(x, cols), which adds a column `<name>_z` for each column of `cols`, and runs it twice on the same table.",
  risk = "The second run writes the new columns over those of the first, and the table looks like the result of one run: no message tells the reader that its columns hold the scores of the second run.",
  result = "The first run passes: it adds one column for each name, after the table's own. The second is refused, since its result has no more columns than its table, and the message states both numbers.",
  code = {
    add_z_scores <- declare_in("a30", {
      new_function(
        "add_z_scores",
        function(
          x = arg(type_dyn(Table)),
          cols = arg(type_vec(type_character()), columns_of = "x")
        ) {
          d <- as.data.frame(x)
          for (name in cols) {
            v <- d[[name]]
            d[[paste0(name, "_z")]] <- (v - mean(v)) / stats::sd(v)
          }
          r8to_raven(d)
        },
        ensures = list(
          same_rows = rule(nrow(.result) == nrow(x)),
          one_for_each = rule(ncol(.result) == ncol(x) + length(cols)),
          columns_kept = rule(is_subsequence(colnames(x), colnames(.result)))
        ),
        return_type = type_dyn(Table)
      )
    })
    labs <- Raven(id = 1:3, crp = c(1, 2, 3), wbc = c(4, 6, 8))
    once <- add_z_scores(labs, c("crp", "wbc"))
    expect_identical(names(once), c("id", "crp", "wbc", "crp_z", "wbc_z"))
    expect_identical(once$crp_z, c(-1, 0, 1))
    e <- expect_error(
      add_z_scores(once, c("crp", "wbc")),
      class = "r8_error_value_problems_result"
    )
    text <- conditionMessage(e)
    expect_match(text, "guarantee `one_for_each`", fixed = TRUE)
    expect_match(text, "ncol(x) + length(cols) = 7", fixed = TRUE)
  }
)

scenario(
  "A31",
  "a function's body becomes a workflow, one refusal at a time",
  situation = "An analyst has a function that filters a table, calls a helper of their own on it, and returns a count. They give it to new_workflow() as it is, and follow each refusal.",
  risk = "The refusals name R8's own terms, or the analyst corrects one line and meets a refusal that the earlier correction caused.",
  result = "Each refusal names the line and what to write: a type for the helper, a line for each call, and a name for the last line. The workflow is declared after them, and nothing ran.",
  code = {
    op <- options(r8.namespace = "a31")
    on.exit(options(op))
    ran <- 0L
    count_rows <- function(x) {
      ran <<- ran + 1L
      nrow(x)
    }
    refused <- function(code, fn) {
      e <- expect_error(
        new_workflow("adults", fn),
        class = "r8_error_declaration_failed"
      )
      expect_match(conditionMessage(e), paste0("[", code, "]"), fixed = TRUE)
      conditionMessage(e)
    }
    text <- refused("workflow_form", function(raw = arg(type_dyn(Table))) {
      count_rows(r8filter(raw, rule(age >= 18)))
    })
    expect_match(text, "r8filter()", fixed = TRUE)
    text <- refused("workflow_callee", function(raw = arg(type_dyn(Table))) {
      old <- r8filter(raw, rule(age >= 18))
      n <- count_rows(old)
    })
    expect_match(text, "new_function(\"count_rows\"", fixed = TRUE)
    count_rows <- new_function(
      "count_rows",
      function(x = arg(type_dyn(Table))) {
        ran <<- ran + 1L
        nrow(x)
      },
      return_type = type_integer()
    )
    adults <- new_workflow("adults", function(raw = arg(type_dyn(Table))) {
      old <- r8filter(raw, rule(age >= 18))
      n <- count_rows(old)
    })
    expect_s3_class(adults, "r8_workflow")
    expect_identical(ran, 0L)
    # The lines give in the console what the workflow states.
    raw <- Raven(age = c(12, 40, 71))
    old <- r8filter(raw, rule(age >= 18))
    expect_identical(count_rows(old), 2L)
  }
)

scenario(
  "A32",
  "a function changed after its workflow is named at the workflow's next use",
  situation = "An analyst edits a function at the console, first to add an optional argument and then to give an argument another name, and does not run the line of the workflow again.",
  risk = "The workflow goes on with the function as it was, or stops in the middle with an error of the function's.",
  result = "The first use after the first edit says which function changed, and the next one says nothing. After the second edit the use is refused, and the refusal names the step, the argument, and the function.",
  code = {
    op <- options(r8.namespace = "a32")
    on.exit(options(op))
    declare <- function(fn) {
      new_function("scale_by", fn, return_type = type_double())
    }
    scale_by <- declare(function(x = arg(type_double())) x)
    scaled <- new_workflow("scaled", function(x = arg(type_double())) {
      out <- scale_by(x = x)
    })
    not_run <- "r8_error_workflow_not_run"
    expect_no_message(expect_error(scaled(1), class = not_run))
    declare(function(x = arg(type_double()), by = arg(type_double(), 1)) x * by)
    said <- expect_message(
      expect_error(scaled(1), class = not_run),
      class = "r8_info_workflow_rechecked"
    )
    expect_match(conditionMessage(said), "`a32::scale_by()`", fixed = TRUE)
    expect_no_message(expect_error(scaled(1), class = not_run))
    declare(function(value = arg(type_double())) value)
    e <- expect_error(scaled(1), class = "r8_error_workflow_changed")
    for (named in c("`a32::scale_by`", "step `out`", "`x`")) {
      expect_match(conditionMessage(e), named, fixed = TRUE)
    }
  }
)
