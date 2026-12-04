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
conform_type <- function(t) {
  switch(
    t[["kind"]],
    option = type_option(conform_type(t[["inner"]])),
    integer = type_integer(),
    double = type_double(),
    character = type_character(),
    logical = type_logical(),
    date = type_date(),
    posixct = type_posixct(zone = t[["zone"]]),
    posixct_open = type_posixct_open(),
    civil_datetime = type_civil_datetime(),
    factor = type_factor(
      unlist(t[["levels"]]),
      ordered = isTRUE(t[["ordered"]])
    ),
    vec = type_vec(conform_type(t[["element"]])),
    btree_map = type_btree_map(conform_type(t[["value"]])),
    index_map = type_index_map(conform_type(t[["value"]])),
    json = type_json(),
    table = type_table(stats::setNames(
      lapply(t[["columns"]], function(c) conform_type(c[["type"]])),
      vapply(t[["columns"]], `[[`, "", "name")
    )),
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
      lapply(t[["fields"]], function(f) conform_type(f[["type"]])),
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

# A number, or an array of numbers and nulls, as doubles with `NA`.
conform_numbers <- function(x) {
  if (!is.list(x)) {
    return(as.double(x))
  }
  vapply(x, function(v) if (is.null(v)) NA_real_ else as.double(v), 0)
}

# `x` in the storage of a tag's `storage`, doubles when it is absent.
conform_storage <- function(x, storage) {
  if (identical(storage, "integers")) {
    storage.mode(x) <- "integer"
  }
  x
}

# The R object of a node of a case's input: a tagged node as its tag states it;
# an untagged number as a double, an array of scalars as an atomic vector, an
# object with `$length` as a data frame, and any other array or object as a
# list.
conform_object <- function(x) {
  if (is.null(x) || !is.list(x)) {
    return(if (is.numeric(x)) as.double(x) else x)
  }
  nm <- names(x)
  if (
    length(x) == 1L && !is.null(nm) && startsWith(nm, "$") && nm != "$length"
  ) {
    return(conform_tagged(nm, x[[1L]]))
  }
  if (!is.null(nm) && "$length" %in% nm) {
    columns <- lapply(x[setdiff(nm, "$length")], conform_object)
    return(structure(
      columns,
      class = "data.frame",
      row.names = .set_row_names(as.integer(x[["$length"]]))
    ))
  }
  items <- lapply(x, conform_object)
  if (!is.null(nm)) {
    return(items)
  }
  present <- !vapply(items, is.null, TRUE)
  scalar <- vapply(
    items,
    function(v) is.null(v) || (is.atomic(v) && length(v) == 1L),
    TRUE
  )
  kinds <- unique(vapply(items[present], typeof, ""))
  if (length(items) > 0L && all(scalar) && length(kinds) == 1L) {
    out <- vector(kinds, length(items))
    out[!present] <- NA
    out[present] <- unlist(items[present])
    return(out)
  }
  items
}

# The R object of a tagged node.
conform_tagged <- function(tag, b) {
  switch(
    tag,
    `$integer` = conform_storage(conform_numbers(b), "integers"),
    `$double` = conform_numbers(b),
    `$date` = structure(
      conform_storage(conform_numbers(b[["days"]]), b[["storage"]]),
      class = "Date"
    ),
    `$datetime` = structure(
      conform_storage(conform_numbers(b[["seconds"]]), b[["storage"]]),
      class = c("POSIXct", "POSIXt"),
      tzone = if (is.null(b[["zone"]])) "" else b[["zone"]]
    ),
    `$civil` = structure(
      conform_numbers(b[["micros"]]),
      class = "r8_civil_datetime"
    ),
    `$factor` = structure(
      conform_storage(conform_numbers(b[["codes"]]), "integers"),
      levels = as.character(unlist(b[["levels"]])),
      class = if (isTRUE(b[["ordered"]])) c("ordered", "factor") else "factor"
    ),
    `$map` = conform_map(b),
    `$attributes` = conform_attributes(conform_object(b[["value"]]), b),
    `$table` = conform_table(conform_object(b[["value"]]), b),
    stop("no tag ", tag)
  )
}

# A map of `$map`: a named list, or a named vector of its storage.
conform_map <- function(b) {
  entries <- b[["entries"]]
  keys <- vapply(entries, function(e) e[[1L]], "")
  values <- lapply(entries, function(e) conform_object(e[[2L]]))
  storage <- b[["storage"]]
  if (identical(storage, "list")) {
    return(stats::setNames(values, keys))
  }
  v <- unlist(values)
  if (storage %in% c("integers", "doubles")) {
    v <- conform_storage(as.double(v), storage)
  }
  stats::setNames(v, keys)
}

# `v` with the attributes of `$attributes`: the names of its elements; a class
# before its own, which makes it another kind of object; or an attribute that
# holds its name.
conform_attributes <- function(v, b) {
  for (a in b[["attributes"]]) {
    name <- a[["name"]]
    if (!is.null(a[["of"]])) {
      stop("the runner of `conform` sets no attribute of an attribute")
    }
    if (identical(name, "names")) {
      names(v) <- paste0("n", seq_along(v))
    } else if (identical(name, "class")) {
      class(v) <- c("r8_conform_other", class(v))
    } else {
      attr(v, name) <- name
    }
  }
  v
}

# The data frame `df` in the table form of `$table`.
conform_table <- function(df, b) {
  dropped <- b[["dropped"]]
  part <- function(k) {
    for (d in dropped) {
      if (!is.null(d[[k]])) {
        return(as.character(unlist(d[[k]])))
      }
    }
    NULL
  }
  groups_attr <- function(keys) {
    g <- if (length(keys) > 0L) unique(df[keys]) else df[0L]
    rows <- if (length(keys) > 0L) {
      lapply(seq_len(nrow(g)), function(i) {
        which(Reduce(`&`, Map(function(k) df[[k]] == g[[k]][[i]], keys)))
      })
    } else {
      list(seq_len(nrow(df)))
    }
    n <- length(rows)
    structure(
      c(unclass(g), list(.rows = rows)),
      class = c("tbl_df", "tbl", "data.frame"),
      row.names = .set_row_names(n)
    )
  }
  tbl <- c("tbl_df", "tbl", "data.frame")
  switch(
    b[["form"]],
    tibble = structure(df, class = tbl),
    `grouped tibble` = structure(
      df,
      class = c("grouped_df", tbl),
      groups = groups_attr(part("groups"))
    ),
    `rowwise tibble` = structure(
      df,
      class = c("rowwise_df", tbl),
      groups = groups_attr(character())
    ),
    data.table = {
      key <- part("key")
      out <- structure(df, class = c("data.table", "data.frame"))
      if (!is.null(key)) {
        attr(out, "sorted") <- key
      }
      out
    },
    stop("the runner of `conform` has no table form ", b[["form"]])
  )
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
    flag("drop_members"),
    flag("sort_names")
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
    e <- value[["errors"]]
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
  for (file in names(suites)) {
    suite <- suites[[file]]
    conform_declare(suite[["ir"]])
    for (case in suite[["cases"]]) {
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
  expect_gt(n, 40L)
})
