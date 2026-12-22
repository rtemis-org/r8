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
# spec: R8/class-system#validation

# The R field type of an IR field type, for the kinds that the suites declare.
# `na` states that the type admits `NA`: the IR's option of an atomic type, or
# a factor's member `missing`.
conform_type <- function(t, na = isTRUE(t[["missing"]])) {
  switch(
    t[["kind"]],
    option = if (
      t[["inner"]][["kind"]] %in%
        c("factor", "vec", "btree_map", "index_map", "semi_structured", "table")
    ) {
      optional(conform_type(t[["inner"]]))
    } else {
      conform_type(t[["inner"]], na = TRUE)
    },
    integer = type_integer(na = na),
    double = type_double(na = na),
    character = type_character(na = na),
    logical = type_logical(na = na),
    date = type_date(na = na),
    posixct = type_posixct(zone = t[["zone"]], na = na),
    posixct_open = type_posixct_open(na = na),
    civil_datetime = type_civil_datetime(na = na),
    factor = type_factor(
      unlist(t[["levels"]]),
      ordered = isTRUE(t[["ordered"]]),
      na = na
    ),
    vec = type_vec(conform_type(t[["element"]])),
    btree_map = type_btree_map(conform_type(t[["value"]])),
    index_map = type_index_map(conform_type(t[["value"]])),
    semi_structured = type_semi_structured(),
    table = type_table(
      columns = stats::setNames(
        lapply(t[["columns"]], function(c) {
          type <- c[["type"]]
          if (identical(type[["inner"]][["kind"]], "factor")) {
            # A factor column with missing cells is the IR's option of it.
            conform_type(type[["inner"]], na = TRUE)
          } else {
            conform_type(type)
          }
        }),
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

# Declares each struct of the suite's IR in R, and checks that R's IR of it is
# the suite's.
conform_declare <- function(ir) {
  ns <- ir[["namespace"]]
  for (t in ir[["types"]]) {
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
    declare_in(ns, new_struct(t[["name"]], fields = fields))
    qname <- paste0(ns, "::", t[["name"]])
    expect_identical(
      sorted_members(r8_json_parse(r8_ir_json(r8_type_ir(qname)))),
      sorted_members(t),
      info = qname
    )
  }
}

# The outcome of a case: the problems that refuse the value, as `path code`,
# or the changes, as `path code count`, and the stored value's document
# without its envelope and its absent fields.
conform_run <- function(case) {
  members <- lapply(case[["input"]], conform_object)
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
  doc <- doc[!vapply(doc, is.null, TRUE)]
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
      for (case in suite[["cases"]]) {
        report$start(paste0("conform/", file), case)
        id <- paste(file, case[["id"]])
        got <- conform_run(case)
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
