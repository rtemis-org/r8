# helper-corpus.R
# ::R8::
# 2026- EDG rtemis.org

# The directory `area` of the conformance corpus at the root of the repository
# (`conformance/README.md`), or `NULL` outside the repository: a source package
# has no corpus.
corpus_dir <- function(area) {
  dir <- normalizePath(test_path(), mustWork = FALSE)
  repeat {
    if (file.exists(file.path(dir, "conformance", "corpus.schema.json"))) {
      return(file.path(dir, "conformance", area))
    }
    up <- dirname(dir)
    if (identical(up, dir)) {
      return(NULL)
    }
    dir <- up
  }
}

# The suites of the corpus's directory `area`, each read as R8 reads JSON.
corpus_suites <- function(dir) {
  files <- list.files(dir, pattern = "[.]json$", full.names = TRUE)
  stats::setNames(
    lapply(files, function(file) {
      r8_json_parse(paste(
        readLines(file, encoding = "UTF-8", warn = FALSE),
        collapse = "\n"
      ))
    }),
    basename(files)
  )
}

# The bytes of the base64 text `text` (RFC 4648, section 4).
corpus_bytes <- function(text) {
  alphabet <- c(LETTERS, letters, 0:9, "+", "/")
  sextets <- match(strsplit(sub("=+$", "", text), "")[[1L]], alphabet) - 1L
  bits <- as.vector(vapply(
    sextets,
    function(v) bitwAnd(bitwShiftR(v, 5:0), 1L),
    integer(6L)
  ))
  bits <- matrix(bits[seq_len(length(bits) %/% 8L * 8L)], nrow = 8L)
  as.raw(colSums(bits * 2L^(7:0)))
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
    `$na` = if (is.null(b)) NA else rep(NA, length(b)),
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
  # R holds a map of its own as a list.
  if (identical(storage, "list") || identical(storage, "map")) {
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

# The JSON text of a value that `r8_json_parse()` gives: a named list as an
# object, an unnamed one as an array, `NULL` as null.
corpus_json <- function(x) {
  if (is.null(x)) {
    return("null")
  }
  if (is.list(x)) {
    parts <- vapply(x, corpus_json, "")
    if (is.null(names(x))) {
      return(paste0("[", paste(parts, collapse = ","), "]"))
    }
    keys <- vapply(names(x), function(k) corpus_json(k), "")
    return(paste0("{", paste(keys, parts, sep = ":", collapse = ","), "}"))
  }
  if (is.character(x)) {
    return(paste0(
      "\"",
      gsub("\"", "\\\\\"", gsub("\\\\", "\\\\\\\\", x)),
      "\""
    ))
  }
  if (is.logical(x)) {
    return(if (x) "true" else "false")
  }
  if (is.double(x) && x == 0 && 1 / x < 0) {
    return("-0.0")
  }
  format(x, digits = 17L, scientific = FALSE)
}

# A cell of a column as text, for the comparison of a result with a case's
# expectation: `NULL` as `NA`, a number by its value, so that 2 and 2.0, and
# 0 and -0, are one cell.
cell_text <- function(v) {
  if (is.null(v)) {
    return(NA_character_)
  }
  if (is.numeric(v)) {
    return(format(as.double(v), digits = 17L))
  }
  as.character(v)
}
