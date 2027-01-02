# test-701-misuse.R
# ::R8::
# 2026- EDG rtemis.org

# Scenarios of misuse and damage: a value that R code takes apart, and a saved
# value whose bytes are damaged.
#
# R lets any code change the attributes of an object. These tests state what R8
# finds out, and where.

misuse_type <- function(ns) {
  declare_in(ns, {
    new_struct(
      "Point",
      fields = list(x = type_double(min = 0), y = type_double())
    )
  })
}

scenario(
  "F2",
  "a typed argument refuses a value that was taken apart and rebuilt",
  situation = "A user removes the class of a value, puts in an invalid field, and restores the class.",
  risk = "A function that takes the type receives an invalid value.",
  result = "The call is an error that says what the object is: the type and the fields of a value are in the object, where R code does not reach, and a write of an element that R8 does not make leaves a list.",
  code = {
    Point <- misuse_type("f2")
    f <- declare_in("f2", {
      area <- generic("area", params(x, corner = arg(Point)))
      implement(area, Point) <- function(x, corner) x$x * corner$y
      area
    })
    p <- Point(x = 1, y = 2)
    forged <- unclass(p)
    forged$x <- -1
    class(forged) <- class(p)
    expect_error(f(forged, p), class = "r8_error_object_altered_dispatch")
    expect_error(f(p, forged), class = "r8_error_value_problems_argument")
    copied <- list(x = -1, y = 2)
    attributes(copied) <- attributes(p)
    expect_error(f(copied, p), class = "r8_error_object_altered_dispatch")
    expect_error(f(p, copied), class = "r8_error_value_problems_argument")
    expect_identical(f(p, p), 2)
    # A value that was only looked at is a value.
    same <- unclass(p)
    class(same) <- class(p)
    expect_identical(f(same, same), 2)
  }
)

scenario(
  "F3",
  "a value whose fields or class R code changed is not written or compared",
  situation = "A user changes a field of a value, its class, or its attributes with R's own functions.",
  risk = "The value is written to a file or compared as a valid one, or as a value of another type.",
  result = "A list in place of the value is an error, and a class that R code gives a value changes nothing that R8 reads.",
  code = {
    Point <- misuse_type("f3")
    Other <- declare_in(
      "f3",
      new_struct("Other", fields = list(a = type_character()))
    )
    p <- Point(x = 1, y = 2)
    forged <- unclass(p)
    forged$x <- -1
    class(forged) <- class(p)
    expect_error(r8validate(forged), class = "r8_error_value_without_identity")
    expect_error(r8to_json(forged), class = "r8_error_value_without_identity")
    expect_error(r8hash(forged), class = "r8_error_value_without_identity")
    expect_error(
      r8write(forged, tempfile(fileext = ".r8d")),
      class = "r8_error_not_value"
    )
    expect_error(forged$x <- 1, class = "r8_error_value_without_identity")
    expect_match(format(forged)[[1L]], "is not one")
    renamed <- p
    class(renamed) <- c("f3::Other", "r8_value")
    attr(renamed, "r8_type") <- "f3::Other"
    expect_identical(r8to_json(renamed), r8to_json(p))
    expect_true(r8equal(renamed, p))
    Holder <- declare_in("f3", new_struct("Holder", fields = list(o = Other)))
    expect_error(Holder(o = renamed), class = "r8_error_value_problems")
  }
)

scenario(
  "F4",
  "R's functions that change a vector are refused on a value",
  situation = "A user calls names<-, length<-, or an assignment by position on a value.",
  risk = "A field is renamed, dropped, or replaced without a check.",
  result = "Each is an error, and the value is as it was.",
  code = {
    p <- misuse_type("f4")(x = 1, y = 2)
    expect_error(names(p) <- c("y", "x"), class = "r8_error_attr_set_of_value")
    expect_error(length(p) <- 1L, class = "r8_error_attr_set_of_value")
    expect_error(p[1] <- list(5), class = "r8_error_not_by_name")
    expect_error(p[[1]] <- 5, class = "r8_error_not_by_name")
    expect_identical(as.list(p), list(x = 1, y = 2))
  }
)

scenario(
  "F5",
  "a saved value of Rust with invalid fields is not given to Rust code",
  situation = "A file that holds a value of a type whose values Rust holds is damaged, or edited, in the numbers and the texts of its fields. Damage to R's own part of a file is R's to find, and r8read_rds() finds it.",
  risk = "The Rust code computes with a value that its type refuses.",
  result = "The fields read as the file holds them. The Rust code is given the value once its fields are checked, and an invalid one is an error.",
  how = "installed",
  code = {
    lib <- install_test_packages()
    out <- run_r(
      lib,
      c(
        "suppressPackageStartupMessages(library(r8pkgR))",
        "bytes <- function(x) writeBin(x, raw(), endian = 'little')",
        "find <- function(b, p) which(vapply(seq_len(length(b) - length(p) + 1L), function(i) all(b[seq_along(p) + i - 1L] == p), NA))",
        "edit <- function(x, from, to) { b <- serialize(x, NULL, xdr = FALSE); at <- find(b, bytes(from)); b[at + seq_along(bytes(to)) - 1L] <- bytes(to); unserialize(b) }",
        "msg <- function(x) tryCatch(x, error = conditionMessage)",
        "x <- edit(Interval(lo = 2, hi = 5), 5, 1)",
        "cat('fields', x$lo, x$hi, '\\n')",
        "cat('width', msg(width(x)), '\\n')",
        "cat('write', msg({ y <- x; y$hi <- 9; width(y) }), '\\n')",
        "cat('validate', inherits(tryCatch(R8::r8validate(x), error = identity), 'r8_value_error'), '\\n')",
        "p <- Panel(range = Interval(lo = 3, hi = 7), frame = Interval(lo = 0, hi = 1), figure = Square(side = 1))",
        "cat('nested', msg(contents(edit(p, 7, 1))), '\\n')",
        "set.seed(2)",
        "res <- character()",
        "for (i in 1:300) {",
        "  b <- serialize(Strip(lo = 2, hi = 5, label = 'abcdef', weights = c(3, 4), number = 77L), NULL, xdr = FALSE)",
        "  part <- list(bytes(2), bytes(5), bytes(3), bytes(4), charToRaw('abcdef'), bytes(77L))[[sample(6L, 1L)]]",
        "  k <- find(b, part)[1L] + sample(length(part), sample(2L, 1L)) - 1L",
        "  b[k] <- as.raw(sample(if (length(part) == 6L) 97:122 else 0:255, length(k), TRUE))",
        "  res <- c(res, tryCatch({ x <- unserialize(b); for (f in names(x)) x[[f]]; ok <- tryCatch({ R8::r8validate(x); TRUE }, error = function(e) FALSE); given <- tryCatch({ width(x); TRUE }, error = function(e) FALSE); if (ok == given) paste('same', ok) else 'differ' }, error = function(e) 'error'))",
        "}",
        "cat('random', all(res %in% c('same TRUE', 'same FALSE')), all(c('same TRUE', 'same FALSE') %in% res), '\\n')"
      )
    )
    info <- paste(out, collapse = "\n")
    expect_true("fields 2 1 " %in% out, info = info)
    # The whole refusal: the rule, the fields that it reads, and the call.
    refused <- function(what, type, lo, method) {
      sprintf(
        "%s `pkgr::%s` has 1 cross-field rule violation. [value_problems]\n  rule `ordered` [rule_violation]\n    Expected: lo <= hi\n    Received: lo = %d, hi = 1\n  in an argument of the call of `pkgr::%s` (method `%s`) \n",
        what,
        type,
        lo,
        method,
        method
      )
    }
    expect_match(
      info,
      refused("width", "Interval", 2L, "width"),
      fixed = TRUE
    )
    expect_true("write 7 " %in% out, info = info)
    expect_true("validate TRUE " %in% out, info = info)
    expect_match(
      info,
      refused("nested", "Panel", 3L, "contents"),
      fixed = TRUE
    )
    expect_true("random TRUE TRUE " %in% out, info = info)
  }
)

scenario(
  "F13",
  "a condition on columns means the same whatever the table and the session hold",
  situation = "A user filters a table by a column, in a session that has a variable of the column's name, or a table that later gains a column of a variable's name. Or the user forgets rule().",
  risk = "The line reads a variable where the user means a column, or the other way round, and keeps other rows without an error.",
  result = "A name in rule() is a column, and val() is R's value; every other index is R's own. A condition on a column without rule() is an error that writes the rule.",
  code = {
    r <- Raven(age = c(17, 30, 80), score = c(1, 2, 3))
    age <- c(100, 100, 100)
    expect_identical(r8filter(r, rule(age >= 18))$score, c(2, 3))
    cutoff <- 50
    older <- function(x) r8filter(x, rule(age >= val(cutoff)))$score
    expect_identical(older(r), 3)
    r <- r8set(r, list(cutoff = c(0, 0, 0)))
    expect_identical(older(r), 3)
    expect_error(r[score > 1, ], class = "r8_error_column_name_unquoted")
    expect_error(
      r8filter(r, rule(age >= limit)),
      class = "r8_error_expression_problems"
    )
  }
)

scenario(
  "F14",
  "a missing cell decides nothing that another condition decides",
  situation = "A rule has two conditions, and a cell that one of them reads is missing. The rule checks the rows of a table, and filters another.",
  risk = "The order in which the conditions are written decides whether a row is valid, or whether it is kept.",
  result = "Conditions combine as R combines them: a false one is false with a missing one, in either order. A check fails where the rule is false, and a filter keeps the rows where it is true; a row where it is missing is refused until `%??%` decides it.",
  code = {
    one <- rule(dose > 0 && arm == "a")
    two <- rule(arm == "a" && dose > 0)
    x <- Raven(dose = c(1, NA, NA, -1), arm = c("a", "a", "b", "b"), row = 1:4)
    for (r in list(one, two)) {
      expect_identical(r8filter(x, decided(r))$row, 1L)
      expect_identical(r8filter(x, decided(!r))$row, 3:4)
      expect_error(r8filter(x, r), class = "r8_error_condition_missing")
      Doses <- declare_in("f14", {
        new_table_type(
          "Doses",
          columns = list(
            dose = type_double(allow_missing = TRUE),
            arm = type_character()
          ),
          rules = list(r)
        )
      })
      expect_identical(nrow(Doses(dose = c(1, NA), arm = c("a", "a"))), 2L)
      expect_error(
        Doses(dose = NA_real_, arm = "b"),
        class = "r8_error_value_problems"
      )
    }
  }
)

scenario(
  "F15",
  "a calculation gives values that the type of its source does not admit",
  situation = "A user standardizes a column that is declared to be at least 0, takes the logarithm of another, which gives NaN, and computes a column from two.",
  risk = "The calculation is an error that the user did not expect, or its result keeps a range, a rule, or a unit that is not its own.",
  result = "A calculation is R's, and its result keeps nothing of its source: under another name, it is a column without a range, a rule, or a unit, whose doubles admit Inf and NaN as R's do, so the NaN of the logarithm is kept. Where a result replaces the declared column, the error says so, and gives another name and r8set() of a raven with the column's new type in types = , whose replaced column has no unit.",
  code = {
    Patients <- declare_in("f15", {
      new_table_type(
        "Patients",
        columns = list(
          weight = column(type_double(exclusive_min = 0), unit = "kg"),
          height = column(type_double(exclusive_min = 0), unit = "m"),
          auc = type_double(min = 0, max = 1, allow_missing = TRUE)
        ),
        open = TRUE,
        rules = list(rule(auc >= 0.5))
      )
    })
    # A bound refuses NaN, and admits a missing value, on which a rule has no answer.
    p <- Patients(weight = c(60, 80), height = c(1.6, 1.8), auc = c(0.7, NA))
    z <- (p$weight - mean(p$weight)) / sd(p$weight)
    p <- r8set(
      p,
      list(
        weight_z = z,
        bmi = p$weight / p$height^2,
        log_dose = suppressWarnings(log(p$weight - 70))
      )
    )
    expect_identical(p$log_dose, c(NaN, log(10)))
    expect_identical(r8columns(p)$unit, c("kg", "m", NA, NA, NA, NA))
    expect_error(p$auc <- c(0.4, NaN), class = "r8_error_value_problems")
    e <- expect_error(p$weight <- z, class = "r8_error_value_problems")
    expect_match(
      conditionMessage(e),
      "r8set(r8to_raven(x), list(weight = value), types = list(weight = type_double()))",
      fixed = TRUE
    )
    r <- types_changed(r8set(
      r8to_raven(p),
      list(weight = z),
      types = list(weight = type_double())
    ))
    expect_identical(r$weight, z)
    expect_identical(r8columns(r)$unit[1:2], c(NA, "m"))
    # A check, and a rule, for what is new.
    expect_identical(
      r8validate(p$bmi, type = type_vec(type_double(min = 0))),
      p$bmi
    )
    expect_identical(nrow(r8filter(p, rule(bmi > 24))), 1L)
  }
)

scenario(
  "F16",
  "a function that a summary calls for each group is checked as a direct call",
  situation = "A user summarizes each ward's blood pressure with a trimmed mean of their own, where one ward has a missing reading, and writes the same summary with R's own mean(x, trim =).",
  risk = "The function receives cells that its declaration refuses, a missing cell is dropped without notice, or an R function runs with a meaning that the expression does not show.",
  result = "The function is called once for each group with the group's cells and checked as each direct call is: a missing cell is the call's error, with the ward, and a function whose parameter's type has `allow_missing = TRUE` receives it. An R function that is not a typed function is refused, with new_function().",
  code = {
    trimmed <- new_function(
      "trimmed",
      function(
        v = arg(type_vec(type_double())),
        trim = arg(type_double(), 0.1)
      ) {
        mean(v, trim = trim)
      },
      return_type = type_double()
    )
    counted <- new_function(
      "counted",
      function(v = arg(type_vec(type_double(allow_missing = TRUE)))) {
        sum(!is.na(v))
      },
      return_type = type_integer()
    )
    v <- Raven(
      ward = c("ICU", "ICU", "ICU", "Oncology", "Oncology"),
      sbp = c(142, 150, NA, 118, 126)
    )
    e <- expect_error(
      r8summarize(v, list(sbp = calc(trimmed(sbp))), by = "ward"),
      class = "r8_error_calc_call_failed"
    )
    expect_s3_class(e$parent, "r8_argument_error")
    s <- ran_in_r(r8summarize(
      r8filter(v, rule(!is.na(sbp))),
      list(sbp = calc(trimmed(sbp, trim = 0.2))),
      by = "ward"
    ))
    expect_identical(s$sbp, c(mean(c(142, 150), trim = 0.2), 122))
    expect_identical(
      ran_in_r(r8summarize(v, list(n = calc(counted(sbp))), by = "ward"))$n,
      c(2L, 2L)
    )
    expect_error(
      calc(stats::weighted.mean(sbp, trim = 0.1)),
      class = "r8_error_calc_host_function"
    )
  }
)

scenario(
  "F17",
  "tables of genomic ranges on different sequences bind into one",
  situation = "A user holds the ranges of two experiments in a table type whose column seqnames is type_factor_open(), as Bioconductor's GRanges holds its sequence names. One experiment covers chr1 and chr2, the other chr3 and chr1, and the user binds them with rbind().",
  risk = "The bind is refused, or the codes of the second table are read against the levels of the first, so a range on chr3 reads as one on chr1.",
  result = "The bind combines the levels as c() of two GRanges does: the first table's levels, then each new level in the order it appears. Every range keeps its sequence name. A column of fixed levels, such as the strand, keeps its type; an ordered column of open levels whose levels differ is refused, and the refusal names both sets of levels.",
  code = {
    Ranges <- declare_in("f17", {
      new_table_type(
        "Ranges",
        columns = list(
          seqnames = type_factor_open(),
          start = type_integer(min = 1L),
          strand = type_factor(levels = c("+", "-", "*"))
        )
      )
    })
    strand <- function(x) factor(x, levels = c("+", "-", "*"))
    first <- Ranges(
      seqnames = factor(c("chr1", "chr2", "chr1")),
      start = c(100L, 200L, 300L),
      strand = strand(c("+", "-", "+"))
    )
    second <- Ranges(
      seqnames = factor(c("chr3", "chr1"), levels = c("chr3", "chr1")),
      start = c(50L, 400L),
      strand = strand(c("*", "-"))
    )
    both <- rbind(first, second)
    expect_identical(levels(both$seqnames), c("chr1", "chr2", "chr3"))
    expect_identical(
      as.character(both$seqnames),
      c(as.character(first$seqnames), as.character(second$seqnames))
    )
    expect_identical(both$strand, strand(c("+", "-", "+", "*", "-")))
    expect_identical(
      levels(rbind(second, first)$seqnames),
      c("chr3", "chr1", "chr2")
    )
  }
)

scenario(
  "F18",
  "a date-time keeps the zone that its type states",
  situation = "A trial records the time of each dose in Tokyo in a struct whose field is type_posixct(zone = \"Asia/Tokyo\"). A colleague in New York gives a time that their session read in its own zone, and another gives a time without a zone.",
  risk = "The time is stored in another zone, read back as another day, or depends on the zone of the session that reads it.",
  result = "A time in Tokyo is stored and read back identical. A time in another zone, or without one, is refused, and the refusal names both zones. type_posixct() states a zone that is unset, R's \"\", and type_posixct_open() takes a time in any zone and keeps its zone and its instant.",
  code = {
    Dose <- declare_in("f18", {
      new_struct(
        "Dose",
        fields = list(
          at = type_posixct(zone = "Asia/Tokyo"),
          logged = field(type_posixct_open(allow_missing = TRUE), default = NA)
        )
      )
    })
    tokyo <- as.POSIXct("2026-03-01 09:00:00", tz = "Asia/Tokyo")
    d <- Dose(at = tokyo)
    expect_identical(d$at, tokyo)
    expect_identical(format(d$at), "2026-03-01 09:00:00")
    new_york <- as.POSIXct("2026-02-28 19:00:00", tz = "America/New_York")
    expect_identical(as.numeric(new_york), as.numeric(tokyo))
    e <- expect_error(Dose(at = new_york), class = "r8_error_value_problems")
    expect_match(conditionMessage(e), "\"Asia/Tokyo\"", fixed = TRUE)
    expect_match(conditionMessage(e), "\"America/New_York\"", fixed = TRUE)
    expect_error(
      Dose(at = .POSIXct(as.numeric(tokyo))),
      class = "r8_error_value_problems"
    )
    logged <- Dose(at = tokyo, logged = new_york)$logged
    expect_identical(attr(logged, "tzone"), "America/New_York")
    expect_identical(as.numeric(logged), as.numeric(new_york))
  }
)

scenario(
  "F27",
  "a saved table whose levels or zone were edited does not load",
  situation = "A user saves a raven of visits whose `arm` is a factor of the levels placebo and drug and whose `seen` is in UTC; the file is later edited, or written by code that changed the vectors' attributes without the table's types.",
  risk = "The table loads with levels in another order, or with times in another zone, while its types state the original ones, so a model fitted on it predicts with other codes, or a later write is checked against a type other than the one the vectors hold.",
  result = "readRDS() refuses the value and names the column, what its vector holds, and what its type states. The cells are not read at the load; r8validate() checks them against the stored types and the rules.",
  code = {
    visits <- r8to_raven(data.frame(
      arm = factor(c("placebo", "drug"), levels = c("placebo", "drug")),
      seen = .POSIXct(c(0, 86400), tz = "UTC")
    ))
    text <- rawToChar(serialize(visits, NULL, ascii = TRUE))
    # Each level is its flags, its length, and its text.
    swapped <- sub(
      "\n7\nplacebo\n([0-9]+)\n4\ndrug\n",
      "\n4\ndrug\n\\1\n7\nplacebo\n",
      text
    )
    expect_false(identical(swapped, text))
    expect_error(
      unserialize(charToRaw(swapped)),
      "Column `arm` has the level \"drug\" at position 1, where its type has \"placebo\"",
      fixed = TRUE
    )
    expect_true(r8equal(unserialize(charToRaw(text)), visits))
  }
)

scenario(
  "F67",
  "a value that carries an attribute of another package is refused where R8 makes a new value from it",
  situation = "A user labels a value with attr(x, \"label\") <- \"Visit\", as a reporting package does, and then writes a field, validates the value, or converts it to an ancestor.",
  risk = "The write gives a new value without the label and says nothing, or the value carries state that its type does not declare.",
  result = "Each of these calls is refused (unknown_attributes) and names the attribute; r8conform(x, T, remove_attributes = TRUE) gives the value without it, with a message. A read, the hash, and equality take the value as it is.",
  code = {
    Point <- misuse_type("f67")
    p <- Point(x = 1, y = 2)
    labeled <- p
    attr(labeled, "label") <- "Visit"
    expect_error(labeled$x <- 3, class = "r8_error_value_problems")
    expect_error(r8validate(labeled), "the attribute \"label\"", fixed = TRUE)
    expect_identical(labeled$x, 1)
    expect_true(r8equal(labeled, p))
    clean <- converted(r8conform(labeled, Point, remove_attributes = TRUE))
    expect_identical(names(attributes(clean)), c("names", "class"))
  }
)

scenario(
  "F68",
  "c() and unlist() of a value are refused",
  situation = "A user collects two values with c(a, b), or flattens one with unlist(a), as they would with S4 or S7 objects.",
  risk = "R takes each value apart into its fields: c() gives a plain list of the fields of both, and unlist() of a raven turns its dates and factors into numbers.",
  result = "c(), append(), and unlist() of a value are errors that suggest list(a, b) and as.list(a). A value after the first argument of c(), and a value inside a list given to unlist(), reach no method of R8, and base R splices their fields.",
  code = {
    make <- misuse_type("f68")
    a <- make(x = 1, y = 2)
    b <- make(x = 3, y = 4)
    expect_error(c(a, b), class = "r8_error_combine_of_value")
    expect_error(append(a, b), class = "r8_error_combine_of_value")
    expect_error(unlist(a), class = "r8_error_flatten_of_value")
    expect_identical(length(list(a, b)), 2L)
    expect_identical(c(list(0), a), list(0, x = 1, y = 2))
  }
)

scenario(
  "F69",
  "a saved table whose column name is not UTF-8 text does not load",
  situation = "A user saves a raven, and the file is later edited, or written by code that wrote a name of its columns as bytes of another encoding.",
  risk = "The table loads with a name that no key of a call can match, and a later call reads its columns under names other than the ones its types state.",
  result = "readRDS() refuses the value (object_altered) and states that a name of its columns is missing or is not UTF-8 text.",
  code = {
    x <- r8to_raven(data.frame(a = c(3L, 1L, 2L), bq = c(2, 9, 1)))
    text <- rawToChar(serialize(x, NULL, ascii = TRUE))
    # The flags 9 mark a string in the native encoding; its bytes 62 FF are no
    # UTF-8 text.
    edited <- sub("262153\n2\nbq\n", "9\n2\nb\\377\n", text, fixed = TRUE)
    expect_false(identical(edited, text))
    e <- expect_error(
      unserialize(charToRaw(edited)),
      "a name of its columns is missing or is not UTF-8 text",
      fixed = TRUE
    )
    expect_identical(e$code, "object_altered")
    expect_true(r8equal(unserialize(charToRaw(text)), x))
  }
)

scenario(
  "F70",
  "the names of a table changed by data.table",
  situation = "A user renames a column of a raven with data.table::setattr(), which sets a new vector of names, or with data.table's routine that writes one name into the vector the raven holds.",
  risk = "A call finds its keys among names that differ from the ones the raven's types state, reads a column under a name other than the one the user sees, or fails inside R8 on a name that is not UTF-8 text.",
  result = "A new vector of names loses the raven's identity, and a call refuses the value (not_r8_table). A name written into the raven's own vector is the name that a call finds: a key of that name is found, and a rule reads the column by it; a name that is not UTF-8 text matches no key, and a call that reads the whole table reads it with U+FFFD in place of its bytes that are no text; a name that two columns then have is refused (index_ambiguous), and a rename of every name in order renames each column.",
  code = {
    skip_if_not_installed("data.table")
    setattr <- getExportedValue("data.table", "setattr")
    write_name <- function(x, i, name) {
      .Call(
        getNativeSymbolInfo("Csetcharvec", "data_table"),
        attr(x, "names", exact = TRUE),
        i,
        name
      )
      invisible(x)
    }
    make <- function() {
      r8to_raven(data.frame(a = c(3L, 1L, 2L), bq = c(2, 9, 1)))
    }
    x <- make()
    setattr(x, "names", c("a", "z"))
    e <- expect_error(r8sort(x, "a"))
    expect_identical(e$code, "not_r8_table")
    x <- write_name(make(), 2L, "z")
    expect_identical(names(x), c("a", "z"))
    expect_identical(r8sort(x, "z")$a, c(2L, 3L, 1L))
    expect_identical(r8filter(x, rule(z > 1))$a, c(3L, 1L))
    x <- write_name(make(), 2L, rawToChar(as.raw(c(0x62, 0xff))))
    expect_identical(r8sort(x, "a")$a, c(1L, 2L, 3L))
    kept <- r8filter(x, rule(a > 1))
    expect_identical(kept$a, c(3L, 2L))
    expect_identical(r8summarize(x, calcs(n = n()))$n, 3L)
    e <- expect_error(r8sort(x, "caf\u00e9"))
    expect_identical(e$code, "unknown_column")
    x <- write_name(make(), 2L, "a")
    e <- expect_error(r8sort(x, "a"))
    expect_identical(e$code, "index_ambiguous")
    e <- expect_error(r8select(x, "a"))
    expect_identical(e$code, "index_ambiguous")
    expect_identical(names(r8rename(x, names(x), c("p", "q"))), c("p", "q"))
  }
)

scenario(
  "F71",
  "a write through an index of rows that is NULL",
  situation = "A user writes cells through an index of rows that code computed and that found no row, so that it is NULL: `k <- NULL; x[k, \"dose\"] <- 0`.",
  risk = "The write takes the NULL index for a missing one and overwrites the column in every row.",
  result = "NULL is the empty index, as `integer(0)` is and as in a data frame: the write changes no cell and gives the table as it was, and `x[NULL, ]` reads no row.",
  code = {
    x <- r8to_raven(data.frame(id = 1:3, dose = c(10, 20, 30)))
    k <- NULL
    x[k, "dose"] <- 0
    expect_identical(x$dose, c(10, 20, 30))
    x[NULL, "dose"] <- 0
    expect_identical(x$dose, c(10, 20, 30))
    expect_identical(nrow(x[k, ]), 0L)
  }
)

scenario(
  "F72",
  "a typed parameter whose default names itself",
  situation = "A user's function passes a parameter whose default is its own name, `cols = cols`, to a parameter that names columns: `h <- function(x, cols = cols) r8select(x, cols); h(x)`.",
  risk = "The search for the hint of a column's name follows the parameter's promise to itself and never ends.",
  result = "R raises its own error of a promise under evaluation, and the call ends.",
  code = {
    x <- r8to_raven(data.frame(id = 1:3, dose = c(10, 20, 30)))
    h <- function(x, cols = cols) r8select(x, cols)
    e <- tryCatch(h(x), error = identity)
    expect_false(inherits(e, "r8_error"))
    expect_match(
      conditionMessage(e),
      "promise already under evaluation",
      fixed = TRUE
    )
  }
)
