# test-167-conform-corpus.R
# ::R8::
# 2026- EDG rtemis.org

# The cases of the operation `conform` of the conformance corpus
# (`conformance/conform/`), which the crate's tests run too: a value in a
# host's form, which R builds from the input's tags ("Host forms" of the
# corpus's README), constructed under the case's permissions, with the problems
# that refuse it, or the changes that its stored form makes and the stored
# value's document. The crate reads the same tags as the facts of R's view, so
# a case that passes in both states that R's objects report those facts. A
# source package has no corpus, so the test skips outside the repository.

# The type objects that `conform_declare()` declares, by qualified name.
CONFORM_TYPES <- new.env(parent = emptyenv())

# The R field type of an IR field type, for the kinds that the suites declare.
# `allow_missing` states that the type admits `NA`: the IR's option of an atomic type, or
# a factor's member `missing`.
conform_type <- function(t, allow_missing = isTRUE(t[["missing"]])) {
  switch(
    t[["kind"]],
    option = if (
      t[["inner"]][["kind"]] %in%
        c(
          "factor",
          "vec",
          "btree_map",
          "index_map",
          "semi_structured",
          "table",
          "named"
        )
    ) {
      optional(conform_type(t[["inner"]]))
    } else {
      conform_type(t[["inner"]], allow_missing = TRUE)
    },
    integer = type_integer(allow_missing = allow_missing),
    double = type_double(allow_missing = allow_missing),
    character = type_character(allow_missing = allow_missing),
    logical = type_logical(allow_missing = allow_missing),
    date = type_date(allow_missing = allow_missing),
    posixct = type_posixct(zone = t[["zone"]], allow_missing = allow_missing),
    posixct_open = type_posixct_open(allow_missing = allow_missing),
    civil_datetime = type_civil_datetime(allow_missing = allow_missing),
    factor = type_factor(
      unlist(t[["levels"]]),
      ordered = isTRUE(t[["ordered"]]),
      allow_missing = allow_missing || isTRUE(t[["missing"]])
    ),
    vec = type_vec(conform_type(t[["element"]])),
    btree_map = type_btree_map(conform_type(t[["value"]])),
    index_map = type_index_map(conform_type(t[["value"]])),
    semi_structured = type_semi_structured(),
    named = CONFORM_TYPES[[t[["name"]]]],
    table = type_table(
      columns = stats::setNames(
        lapply(t[["columns"]], function(c) conform_type(c[["type"]])),
        vapply(t[["columns"]], `[[`, "", "name")
      )
    ),
    stop("the runner of `conform` has no type of the kind ", t[["kind"]])
  )
}

# A parsed JSON value with the members of each object sorted by name, so that
# two values compare whatever the order of their members.
sorted_members <- function(x) {
  if (!is.list(x)) {
    return(x)
  }
  x <- lapply(x, sorted_members)
  if (!is.null(names(x))) {
    x <- x[order(names(x))]
  }
  x
}

# Whether the IR field type `t` holds a value of the declared type `qname`.
conform_names <- function(t, qname) {
  if (identical(t[["kind"]], "named")) {
    return(identical(t[["name"]], qname))
  }
  inner <- c(t["inner"], t["element"], t["value"])
  any(vapply(
    inner[!vapply(inner, is.null, TRUE)],
    conform_names,
    TRUE,
    qname = qname
  ))
}

# Declares each struct of the suite's IR in R, and checks that R's IR of it is
# the suite's. A type that names itself is declared first without the fields
# that do, so that the second declaration has an object to name.
conform_declare <- function(ir) {
  ns <- ir[["namespace"]]
  for (t in ir[["types"]]) {
    qname <- paste0(ns, "::", t[["name"]])
    own <- vapply(
      t[["fields"]],
      function(f) conform_names(f[["type"]], qname),
      TRUE
    )
    if (any(own)) {
      first <- lapply(t[["fields"]][!own], function(f) {
        conform_type(f[["type"]])
      })
      names(first) <- vapply(t[["fields"]][!own], `[[`, "", "name")
      CONFORM_TYPES[[qname]] <- declare_in(
        ns,
        new_struct(t[["name"]], fields = first)
      )
    }
    fields <- stats::setNames(
      lapply(t[["fields"]], function(f) {
        type <- conform_type(f[["type"]])
        if ("default" %in% names(f)) {
          stopifnot(is.null(f[["default"]]))
          type <- field(type, default = NA)
        }
        type
      }),
      vapply(t[["fields"]], `[[`, "", "name")
    )
    CONFORM_TYPES[[qname]] <- declare_in(
      ns,
      new_struct(t[["name"]], fields = fields)
    )
    expect_identical(
      sorted_members(r8_json_parse(r8_ir_json(r8_type_ir(qname)))),
      sorted_members(t),
      info = qname
    )
  }
}

# The R object of the input `x` at a field of the IR type `t`. The value of a
# declared type is built by its constructor, from the innermost out, so a case
# states a problem or a change at its outermost value alone.
conform_field <- function(x, t, types) {
  if (is.null(x)) {
    return(NULL)
  }
  switch(
    t[["kind"]],
    option = conform_field(x, t[["inner"]], types),
    named = do.call(
      CONFORM_TYPES[[t[["name"]]]],
      conform_members(x, t[["name"]], types)
    ),
    vec = if (identical(t[["element"]][["kind"]], "named")) {
      lapply(x, conform_field, t = t[["element"]], types = types)
    } else {
      conform_object(x)
    },
    conform_object(x)
  )
}

# The R objects of the input `x` of the declared type `qname`, by field. A
# member that is no field is converted by its tags alone.
conform_members <- function(x, qname, types) {
  fields <- types[[qname]]
  stats::setNames(
    lapply(names(x), function(n) {
      t <- fields[[n]]
      if (is.null(t)) {
        conform_object(x[[n]])
      } else {
        conform_field(x[[n]], t, types)
      }
    }),
    names(x)
  )
}

# The IR type of each field of each type of `ir`, by qualified name.
conform_types <- function(ir) {
  by_name <- function(x, value) {
    stats::setNames(lapply(x, value), vapply(x, `[[`, "", "name"))
  }
  types <- by_name(ir[["types"]], function(t) {
    by_name(t[["fields"]], function(f) f[["type"]])
  })
  stats::setNames(types, paste0(ir[["namespace"]], "::", names(types)))
}

# The document `x` of a value of the IR type `t`, without the absent fields of
# each value of a declared type. A null within a semi-structured value is data.
conform_document <- function(x, t, types) {
  if (is.null(x)) {
    return(NULL)
  }
  switch(
    t[["kind"]],
    option = conform_document(x, t[["inner"]], types),
    named = {
      x <- x[!vapply(x, is.null, TRUE)]
      fields <- types[[t[["name"]]]]
      x[] <- lapply(names(x), function(n) {
        conform_document(x[[n]], fields[[n]], types)
      })
      x
    },
    vec = if (identical(t[["element"]][["kind"]], "named")) {
      lapply(x, conform_document, t = t[["element"]], types = types)
    } else {
      x
    },
    x
  )
}

# The outcome of a case: the problems that refuse the value, as `path code`,
# or the changes, as `path code count`, and the stored value's document
# without its envelope and its absent fields.
conform_run <- function(case, types) {
  members <- conform_members(case[["input"]], case[["type"]], types)
  options <- case[["options"]]
  flag <- function(k) isTRUE(options[[k]])
  # The routine `enter` takes the verbosity, whether the call names its target
  # type, and the permissions, in this order.
  state <- .Call(
    .r8_c_enter,
    1L,
    FALSE,
    flag("reorder_levels"),
    flag("round_to_microsecond"),
    flag("convert_zones"),
    flag("remove_attributes"),
    flag("drop_members")
  )
  on.exit(.Call(.r8_c_leave, state), add = TRUE)
  changes <- NULL
  value <- withCallingHandlers(
    {
      v <- r8_new_value(members, case[["type"]], "")
      if (inherits(v, "r8_problems")) {
        r8_conversion_drop()
      } else {
        .Call(.r8_c_inform, 1L)
      }
      v
    },
    r8_conversion = function(m) {
      changes <<- rbind(changes, m[["changes"]])
      invokeRestart("muffleMessage")
    }
  )
  if (inherits(value, "r8_problems")) {
    e <- problems_of(value)
    return(list(errors = sort(paste(e[["path"]], e[["code"]]))))
  }
  doc <- r8_json_parse(r8to_json(value))
  doc <- doc[setdiff(names(doc), c("$type", "$types", "$declarations"))]
  doc <- conform_document(
    doc,
    list(kind = "named", name = case[["type"]]),
    types
  )
  list(
    changes = if (is.null(changes)) {
      character()
    } else {
      sort(paste(changes[["path"]], changes[["code"]], changes[["count"]]))
    },
    value = sorted_members(doc)
  )
}

test_that("the cases of `conform` hold for R's objects", {
  dir <- corpus_dir("conform")
  skip_if(is.null(dir), "the corpus is in the repository alone")
  suites <- corpus_suites(dir)
  expect_gt(length(suites), 0L)
  n <- 0L
  report <- corpus_report("conform", "conform")
  report$run(
    for (file in names(suites)) {
      suite <- suites[[file]]
      conform_declare(suite[["ir"]])
      types <- conform_types(suite[["ir"]])
      for (case in suite[["cases"]]) {
        report$start(paste0("conform/", file), case)
        id <- paste(file, case[["id"]])
        got <- conform_run(case, types)
        want <- case[["expect"]]
        if (!is.null(want[["errors"]])) {
          expect_identical(
            got[["errors"]],
            sort(vapply(
              want[["errors"]],
              function(e) paste(e[["path"]], e[["code"]]),
              ""
            )),
            info = id
          )
        } else {
          expect_null(got[["errors"]], info = id)
          expect_identical(
            got[["changes"]],
            sort(vapply(
              want[["changes"]],
              function(c) {
                count <- if (is.null(c[["count"]])) NA else c[["count"]]
                paste(c[["path"]], c[["code"]], count)
              },
              ""
            )),
            info = id
          )
          expect_identical(
            got[["value"]],
            sorted_members(want[["value"]]),
            info = id
          )
        }
        n <- n + 1L
      }
    }
  )
  report$close()
  expect_gt(n, 40L)
})
