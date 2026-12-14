# test-183-string-writes.R
# ::R8::
# 2026- EDG rtemis.org

# The setting `string_writes`: R8 writes the strings of a new character vector
# through `SET_STRING_ELT()`, or, where the session sets "direct", stores them
# into the vector's array. Every verb that writes strings gives the same result
# in both forms; a column whose source is an ALTREP vector is written through
# `SET_STRING_ELT()`; a result keeps its strings through collections after its
# inputs are gone.
# spec: R8/class-system#settings

# Whether this R is at most R 4.6, the newest version on which R8 checked
# direct stores.
direct_checked <- getRversion() < "4.7.0"

# The columns of texts written since the counts were last taken, which the
# call clears: `direct`, those stored directly, and `api`, those written
# through `SET_STRING_ELT()`. A build with the oracle registers the routine.
string_writes_counts <- function() {
  .Call("wrap__r8_string_writes_counts", PACKAGE = "R8")
}

# The value of `expr` with the setting `string_writes` at `form`, and, in a
# build with the oracle, `counts`, the columns of texts that it wrote directly
# and through `SET_STRING_ELT()`; `NULL` in another build.
written <- function(form, expr) {
  oracle <- has_oracle()
  if (oracle) {
    string_writes_counts()
  }
  value <- with_opts(list(r8.string_writes = form), expr)
  list(value = value, counts = if (oracle) string_writes_counts())
}

# Texts of `n` rows of the source `kind`: "plain", strings that R holds as an
# array, some repeated; "missing", the same with a missing cell; and "altrep",
# a deferred conversion of integers, whose strings R makes as they are read.
texts <- function(kind, n, from = 0L) {
  i <- seq_len(n) + from
  switch(
    kind,
    plain = sprintf("s%02d", i %% 4L),
    missing = replace(sprintf("s%02d", i %% 4L), min(n, 2L), NA),
    altrep = as.character(i)
  )
}

# A table of `n` rows whose columns of texts come from the source `kind`.
table_of <- function(kind, n) {
  Raven(
    id = seq_len(n),
    site = texts(kind, n),
    dx1 = texts(kind, n, 10L),
    dx2 = texts(kind, n, 20L)
  )
}

# The calls of each verb that writes the strings of a new character vector,
# of a table `x` whose texts come from the source `kind`.
verbs <- list(
  filter = function(x, kind) r8filter(x, rule(id > 1L)),
  sort = function(x, kind) r8sort(x, "id", descending = "id"),
  index = function(x, kind) x[rev(seq_len(nrow(x))), ],
  join = function(x, kind) {
    k <- seq_len(min(nrow(x), 2L))
    y <- Raven(id = c(2L, 99L)[k], note = texts(kind, length(k), 30L))
    r8join(x, y, by = "id", how = "full")
  },
  pivot = function(x, kind) r8pivot(x, "id", values_from = "dx1", by = "site"),
  bind = function(x, kind) rbind(x, x),
  copy = function(x, kind) r8to_data_frame(x, copy = TRUE),
  unpivot = function(x, kind) r8unpivot(x, c("dx1", "dx2")),
  unpivot_drop = function(x, kind) {
    r8unpivot(x, c("dx1", "dx2"), drop_missing = TRUE)
  },
  unpivot_by_column = function(x, kind) {
    r8unpivot(x, c("dx1", "dx2"), row_order = "column_major")
  },
  unpivot_by_column_drop = function(x, kind) {
    r8unpivot(
      x,
      c("dx1", "dx2"),
      drop_missing = TRUE,
      row_order = "column_major"
    )
  }
)

test_that("every verb gives the same result in both forms of string writes, and stores directly where it writes a string of an array", {
  for (kind in c("plain", "missing", "altrep")) {
    for (n in c(6L, 0L)) {
      x <- table_of(kind, n)
      for (verb in names(verbs)) {
        label <- paste(verb, kind, n)
        api <- written("api", verbs[[verb]](x, kind))
        direct <- written("direct", verbs[[verb]](x, kind))
        expect_identical(direct$value, api$value, label = label)
        if (is.null(direct$counts)) {
          next
        }
        expect_identical(api$counts[["direct"]], 0L, label = label)
        stored <- direct$counts[["direct"]]
        if (!direct_checked || kind == "altrep" || n == 0L) {
          expect_identical(stored, 0L, label = label)
        } else {
          expect_gt(stored, 0L, label = label)
        }
      }
    }
  }
})

test_that("each column of texts is written directly, or through SET_STRING_ELT() where its source is ALTREP", {
  skip_without_oracle()
  skip_if_not(direct_checked)
  x <- Raven(id = 1:4, site = texts("plain", 4L), code = texts("altrep", 4L))
  expect_identical(
    written("direct", r8sort(x, "id"))$counts,
    c(direct = 1L, api = 1L)
  )
  expect_identical(
    written("api", r8sort(x, "id"))$counts,
    c(direct = 0L, api = 2L)
  )
  # A value column of a plain and an ALTREP source, and a repeated column of
  # texts written directly.
  expect_identical(
    written("direct", r8unpivot(x, c("code", "site")))$counts,
    c(direct = 0L, api = 1L)
  )
  y <- Raven(
    id = 1:4,
    site = texts("plain", 4L),
    a = texts("plain", 4L, 1L),
    b = texts("plain", 4L, 2L)
  )
  expect_identical(
    written("direct", r8unpivot(y, c("a", "b")))$counts,
    c(direct = 2L, api = 0L)
  )
  # A column of rbind() of one ALTREP part.
  z <- Raven(id = 5:6, site = texts("altrep", 2L), code = texts("plain", 2L))
  expect_identical(
    written("direct", rbind(x, z))$counts,
    c(direct = 0L, api = 2L)
  )
})

test_that("a full join fills each column of a table of no rows with its missing cell, its texts in the form of the setting", {
  x <- Raven(
    id = integer(),
    d = double(),
    b = logical(),
    s = character(),
    f = factor(character(), levels = c("a", "b"))
  )
  y <- Raven(id = c(2L, 5L), note = c("u", "v"))
  api <- written("api", r8join(x, y, by = "id", how = "full", verbosity = 0L))
  direct <- written(
    "direct",
    r8join(x, y, by = "id", how = "full", verbosity = 0L)
  )
  expect_identical(direct$value, api$value)
  v <- r8to_data_frame(api$value)
  expect_identical(v$id, c(2L, 5L))
  expect_identical(v$d, c(NA_real_, NA_real_))
  expect_identical(v$b, c(NA, NA))
  expect_identical(v$s, c(NA_character_, NA_character_))
  expect_identical(v$f, factor(c(NA, NA), levels = c("a", "b")))
  expect_identical(v$note, c("u", "v"))
  skip_without_oracle()
  skip_if_not(direct_checked)
  expect_identical(api$counts[["direct"]], 0L)
  expect_identical(direct$counts[["api"]], 0L)
  expect_gt(direct$counts[["direct"]], 0L)
})

test_that("the startup message states the setting where it is \"direct\", and a call that stores strings directly signals nothing", {
  x <- table_of("plain", 6L)
  # The second line of the text on attach, or `NULL` where it has one line.
  second <- function() {
    lines <- strsplit(r8_startup_text("1.2.3", 1L), "\n", fixed = TRUE)[[1L]]
    expect_lte(length(lines), 2L)
    if (length(lines) == 2L) lines[[2L]]
  }
  with_opts(list(r8.string_writes = "api"), expect_null(second()))
  with_opts(list(r8.string_writes = "direct"), {
    if (direct_checked) {
      expect_identical(
        second(),
        "`string_writes` is \"direct\", from the option `r8.string_writes`: R8 stores the strings of new character vectors directly, without `SET_STRING_ELT()`, and their reference counts stay below their references."
      )
    } else {
      expect_match(
        second(),
        "R8 writes the strings of new character vectors through `SET_STRING_ELT()`.",
        fixed = TRUE
      )
    }
    heard <- character()
    withCallingHandlers(
      {
        r8unpivot(x, c("dx1", "dx2"))
        r8sort(x, "id")
        r8filter(x, rule(id > 1L))
        x[2:1, ]
        rbind(x, x)
        r8to_data_frame(x, copy = TRUE)
      },
      condition = function(cond) heard <<- c(heard, class(cond)[[1L]])
    )
    expect_identical(heard, character())
  })
  with_opts(list(r8.string_writes = NULL), {
    with_env(c(R8_STRING_WRITES = "direct"), {
      expect_match(
        second(),
        "`string_writes` is \"direct\", from the environment variable `R8_STRING_WRITES`",
        fixed = TRUE
      )
    })
  })
  # A value outside the setting's type adds no line; the first call that
  # reads it refuses it.
  with_opts(list(r8.string_writes = "fast"), expect_null(second()))
})

test_that("a value of the option or the environment variable outside the setting's type is refused at the call", {
  x <- table_of("plain", 3L)
  with_opts(list(r8.string_writes = "fast"), {
    e <- expect_error(r8sort(x, "id"), class = "r8_error_value_problems_option")
    expect_match(conditionMessage(e), "`r8.string_writes`", fixed = TRUE)
    expect_error(
      r8unpivot(x, c("dx1", "dx2")),
      class = "r8_error_value_problems_option"
    )
    # A call that writes no strings reads no setting.
    expect_identical(nrow(r8sort(Raven(id = 2:1), "id")), 2L)
  })
  with_opts(list(r8.string_writes = NULL), {
    with_env(c(R8_STRING_WRITES = "barrier"), {
      expect_error(rbind(x, x), class = "r8_error_value_problems_option")
      expect_error(
        r8setting(key = "string_writes"),
        class = "r8_error_value_problems_option"
      )
    })
    with_env(c(R8_STRING_WRITES = "direct"), {
      expect_identical(
        r8setting(key = "string_writes", verbosity = 0L),
        "direct"
      )
    })
  })
})

test_that("r8setting() states the source of string_writes and the risk of direct stores", {
  m <- NULL
  with_opts(list(r8.string_writes = "direct"), {
    value <- withCallingHandlers(
      r8setting(key = "string_writes"),
      r8_setting = function(cond) {
        m <<- cond
        invokeRestart("muffleMessage")
      }
    )
  })
  expect_identical(value, "direct")
  expect_identical(
    m$headline,
    "`string_writes` is \"direct\", from the option `r8.string_writes`."
  )
  expect_match(
    conditionMessage(m),
    "the session alone sets it: no function takes it as an argument.",
    fixed = TRUE
  )
  expect_match(
    conditionMessage(m),
    "Direct stores leave the reference counts of the strings below their references",
    fixed = TRUE
  )
})

scenario(
  "A22",
  "a result whose strings R8 stored directly keeps them after its inputs are gone",
  situation = "A user sets `options(r8.string_writes = \"direct\")`, then unpivots and sorts a table whose texts were made in the session, drops the table, and keeps working while R collects memory.",
  risk = "A string that only the result holds, stored without R's write barrier, is freed by a collection, and the result reads freed memory or another string.",
  result = "Each result holds strings that its input columns held before it, so a collection that keeps the result keeps them: after the inputs are gone and R collects under `gctorture()`, the results read the same texts as the results of `SET_STRING_ELT()`, and an assignment into a result changes only its copy.",
  code = {
    skip_on_cran()
    skip_if_not(direct_checked)
    # The results of a table of new strings, the table gone when it returns;
    # `torture` collects at each allocation of the verbs.
    make <- function(n, torture) {
      x <- Raven(
        id = seq_len(n),
        site = paste0("site-", sample.int(1e6L, n)),
        dx1 = paste0("dx-", sample.int(1e6L, n)),
        dx2 = paste0("dx-", sample.int(1e6L, n))
      )
      if (torture) {
        gctorture(TRUE)
        on.exit(gctorture(FALSE))
      }
      list(
        long = r8unpivot(x, c("dx1", "dx2"), verbosity = 0L),
        sorted = r8sort(x, "site"),
        copied = r8to_data_frame(x, copy = TRUE)
      )
    }
    # The characters of each string of each column of texts, which hold no
    # reference to the strings.
    characters <- function(results) {
      lapply(results, function(r) {
        lapply(unclass(r), function(col) {
          if (is.character(col)) lapply(col, utf8ToInt) else col
        })
      })
    }
    set.seed(7L)
    got <- with_opts(list(r8.string_writes = "direct"), make(40L, TRUE))
    for (i in 1:3) {
      invisible(paste0("churn-", seq_len(1e5L)))
      gc(full = i == 3L)
    }
    # Read before any other object holds the same strings.
    read <- characters(got)
    set.seed(7L)
    expected <- written("api", make(40L, FALSE))$value
    expect_identical(read, characters(expected))
    expect_identical(got, expected)
    texts_of <- got$copied$site
    texts_of[1L] <- "changed"
    expect_identical(got$copied$site, expected$copied$site)
    expect_identical(texts_of[-1L], expected$copied$site[-1L])
  }
)
