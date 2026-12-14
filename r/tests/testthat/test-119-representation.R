# test-119-representation.R
# ::R8::
# 2026- EDG rtemis.org

# A value as an R object: its identity and fields are in an ALTREP object, where
# R code does not reach, and its attributes are its names and its class.
#
# spec: R8/class-system#values-in-r

representation_types <- function(ns) {
  declare_in(ns, {
    Point <- new_struct(
      "Point",
      fields = list(x = type_double(min = 0), y = type_double())
    )
    Shape <- new_enum(
      "Shape",
      variants = list(
        Round = variant(fields = list(size = type_double())),
        Square = variant(fields = list(size = type_double())),
        Nothing = variant()
      )
    )
    Empty <- new_struct("Empty", fields = list())
    list(Point = Point, Shape = Shape, Empty = Empty)
  })
}

is_one <- function(x) {
  inherits(tryCatch(r8validate(x), error = identity), "r8_value")
}

test_that("the attributes of a value are its names and its class", {
  t <- representation_types("rep1")
  p <- t[["Point"]](x = 1, y = 2)
  expect_identical(
    attributes(p),
    list(names = c("x", "y"), class = c("rep1::Point", "r8_value"))
  )
  expect_identical(
    attributes(t[["Shape"]]@Round(size = 1)),
    list(
      names = "size",
      class = c("rep1::Shape@Round", "rep1::Shape", "r8_value")
    )
  )
  expect_identical(
    class(t[["Shape"]]@Nothing),
    c("rep1::Shape@Nothing", "rep1::Shape", "r8_value")
  )
})

test_that("identical() tells the variants of an enum apart", {
  t <- representation_types("rep2")
  Shape <- t[["Shape"]]
  expect_identical(Shape@Round(size = 1), Shape@Round(size = 1))
  expect_false(identical(Shape@Round(size = 1), Shape@Square(size = 1)))
  expect_false(Shape@Square(size = 1) %in% list(Shape@Round(size = 1)))
  expect_length(
    unique(list(
      Shape@Round(size = 1),
      Shape@Square(size = 1),
      Shape@Round(size = 1)
    )),
    2L
  )
})

test_that("a value stays one wherever R code moves it", {
  t <- representation_types("rep3")
  p <- t[["Point"]](x = 1, y = 2)
  path <- tempfile(fileext = ".rds")
  on.exit(unlink(path))
  saveRDS(p, path)
  e <- new.env()
  e$p <- p
  ways <- list(
    copy = {
      q <- p
      q
    },
    list = list(1, p)[[2L]],
    modified = {
      l <- list(p, 1)
      l[[2L]] <- 2
      l[[1L]]
    },
    lapply = lapply(list(p), identity)[[1L]],
    map = Map(function(v) v, list(p))[[1L]],
    rbind = do.call(rbind, list(data.frame(i = 1, v = I(list(p)))))$v[[1L]],
    data.frame = data.frame(i = 1:2, v = I(list(p, p)))[2L, "v"][[1L]],
    split = split(I(list(p, p)), 1:2)[[1L]][[1L]],
    modifyList = utils::modifyList(list(a = 1, b = p), list(a = 2))$b,
    unclassed = {
      u <- unclass(p)
      class(u) <- class(p)
      u
    },
    subclass = structure(p, class = c("mine", class(p))),
    environment = e$p,
    serialize = unserialize(serialize(p, NULL)),
    ascii = unserialize(serialize(p, NULL, ascii = TRUE)),
    rds = readRDS(path),
    nested = unserialize(serialize(list(a = p, b = list(p)), NULL))$b[[1L]]
  )
  for (w in names(ways)) {
    expect_true(is_one(ways[[w]]), info = w)
    expect_identical(as.list(ways[[w]]), list(x = 1, y = 2), info = w)
    expect_true(r8equal(ways[[w]], p), info = w)
  }
  # A value that carries another attribute reads as the value, and
  # r8validate() refuses it (unknown_attributes).
  labeled <- list(
    structure = structure(p, note = "x"),
    cloned = local({
      f <- function(v) {
        attr(v, "x") <- 1
        v
      }
      f(p)
    })
  )
  for (w in names(labeled)) {
    expect_false(is_one(labeled[[w]]), info = w)
    expect_identical(as.list(labeled[[w]]), list(x = 1, y = 2), info = w)
    expect_true(r8equal(labeled[[w]], p), info = w)
  }
  expect_true(is_one(unserialize(serialize(t[["Empty"]](), NULL))))
  expect_true(is_one(unserialize(serialize(t[["Shape"]]@Nothing, NULL))))
})

test_that("an object that R code makes from the parts of a value is not one", {
  t <- representation_types("rep4")
  p <- t[["Point"]](x = 1, y = 2)
  q <- unclass(p)
  q$x <- -1
  class(q) <- class(p)
  renamed <- unclass(p)
  names(renamed) <- c("y", "x")
  class(renamed) <- class(p)
  copied <- list(x = 1, y = 2)
  attributes(copied) <- attributes(p)
  shorter <- unclass(p)[1L]
  class(shorter) <- class(p)
  text <- eval(parse(text = deparse(p)))
  ways <- list(
    written = q,
    renamed = renamed,
    attributes = copied,
    structure = structure(list(x = 1, y = 2), class = class(p)),
    mostattributes = local({
      l <- list(x = 1, y = 2)
      mostattributes(l) <- attributes(p)
      l
    }),
    shorter = shorter,
    deparsed = text,
    unclassed = unclass(p),
    version2 = unserialize(serialize(p, NULL, version = 2))
  )
  for (w in names(ways)) {
    expect_false(is_one(ways[[w]]), info = w)
    expect_error(r8to_json(ways[[w]]), class = "r8_error", info = w)
  }
  # The value is as it was.
  expect_true(is_one(p))
  expect_identical(p$x, 1)
})

test_that("an object that is not a value prints as a list, with what it is", {
  p <- representation_types("rep5")[["Point"]](x = 1, y = 2)
  copied <- structure(list(x = 1, y = 2), class = class(p))
  expect_match(format(copied)[[1L]], "is not one")
  expect_output(print(copied), "\\$x")
  expect_output(str(copied), "is not one")
  expect_identical(copied$x, 1)
  expect_identical(as.list(copied), list(x = 1, y = 2))
})

test_that("a saved value is small, and its declaration is written once", {
  t <- representation_types("rep6")
  Point <- t[["Point"]]
  size <- function(n) {
    points <- lapply(as.numeric(seq_len(n)), function(x) Point(x = x, y = 1))
    length(serialize(points, NULL))
  }
  # The bytes of each value after the first.
  expect_lt((size(1000L) - size(1L)) / 999, 250)
  # A stream of 10,000 values, and of the variants of an enum, holds the
  # record of their declarations once.
  magic <- c(charToRaw("R8D"), as.raw(0L))
  records <- function(x) {
    length(grepRaw(magic, serialize(x, NULL), fixed = TRUE, all = TRUE))
  }
  expect_identical(
    records(lapply(as.numeric(seq_len(10000L)), function(x) {
      Point(x = x, y = 1)
    })),
    1L
  )
  Shape <- t[["Shape"]]
  expect_identical(
    records(list(Shape@Round(size = 1), Shape@Square(size = 2), Shape@Nothing)),
    1L
  )
})

test_that("a load reads the record of a declaration that the session holds for another type", {
  Pa <- declare_in("rep11", new_struct("Pa", fields = list(x = type_double())))
  x <- Pa(x = 1)
  bytes <- serialize(x, NULL)
  # The session holds an identity of `rep11::Pa` and its declaration, so the
  # record of a stream of a value of that declaration is checked for its
  # format, and the session's record serves: a stream whose record is changed
  # after its header loads.
  magic <- c(charToRaw("R8D"), as.raw(0L))
  at <- grepRaw(magic, bytes, fixed = TRUE)
  n <- readBin(bytes[(at - 4L):(at - 1L)], "integer", size = 4L, endian = "big")
  damaged <- bytes
  damaged[at + n - 1L] <- xor(bytes[at + n - 1L], as.raw(1L))
  expect_identical(unserialize(damaged), x)
  # The same stream that names `rep11::Pb`, of which the session holds no
  # identity, has its record read: the first "rep11::Pa" of the stream is the
  # type of its state.
  renamed <- bytes
  renamed[grepRaw("rep11::Pa", bytes, fixed = TRUE) + 8L] <- charToRaw("b")
  e <- expect_error(
    unserialize(renamed),
    "The serialized value of `rep11::Pb` does not read",
    fixed = TRUE
  )
  expect_identical(e$code, "object_altered")
})

test_that("a value saved with its declaration named by a symbol does not load", {
  # A struct's value and a table's value that the R8 of r8 d4174b5 wrote with
  # `r8write_rds()`, whose identity names the declaration by a symbol of its
  # text: list(type, variant, declaration, record), and the state of the table
  # after them.
  types <- c(point = "Point", table = "Tab")
  for (kind in names(types)) {
    type <- types[[kind]]
    file <- test_path(
      "fixtures",
      paste0("saved-declaration-symbol-", kind, ".rds")
    )
    for (read in list(r8read_rds, readRDS)) {
      e <- expect_error(
        read(file),
        paste0("The serialized value of `old1::", type, "` does not read"),
        fixed = TRUE
      )
      expect_identical(e$code, "object_altered")
      expect_match(
        conditionMessage(e),
        "its state is not the one that R8 writes",
        fixed = TRUE
      )
    }
  }
  # The value that this R8 writes reads.
  Point <- representation_types("rep12")[["Point"]]
  p <- Point(x = 1, y = 2)
  file <- tempfile(fileext = ".rds")
  on.exit(unlink(file))
  r8write_rds(p, file, verbosity = 0L)
  expect_identical(r8read_rds(file), p)
  expect_identical(readRDS(file), p)
})

test_that("a saved value whose record of declarations does not read does not load", {
  Point <- representation_types("rep7")[["Point"]]
  bytes <- serialize(Point(x = 1, y = 2), NULL)
  magic <- c(charToRaw("R8D"), as.raw(0L))
  at <- grepRaw(magic, bytes, fixed = TRUE)
  # A record of another format.
  format <- as.integer(bytes[at + 4L])
  other <- bytes
  other[at + 4L] <- as.raw(format - 1L)
  e <- expect_error(
    unserialize(other),
    paste0(
      "holds the record of its declarations in format ",
      format - 1L,
      ", written by rtemis-r8 "
    ),
    fixed = TRUE
  )
  expect_identical(e$code, "record_version_differs")
  # A record written by rtemis-r8 of another major version: the writer's first
  # character, after the format and the writer's length, becomes "9".
  writer <- bytes
  writer[at + 6L] <- charToRaw("9")
  e <- expect_error(
    unserialize(writer),
    "written by rtemis-r8 9.",
    fixed = TRUE
  )
  expect_identical(e$code, "record_version_differs")
  # A declaration that the session does not hold, whose record holds
  # declarations of another hash: the first of the 32 bytes of the hash, the
  # raw vector of length 32 that the record's pointer holds, changes.
  hash <- grepRaw(as.raw(c(0, 0, 0, 24, 0, 0, 0, 32)), bytes, fixed = TRUE)
  moved <- bytes
  moved[hash + 8L] <- xor(bytes[hash + 8L], as.raw(1L))
  e <- expect_error(
    unserialize(moved),
    "do not hash to the hash that names them"
  )
  expect_identical(e$code, "object_altered")
  # Names of the value other than those of the fields of its type: the last
  # string "y" of the stream is that of the attribute `names`.
  y <- grepRaw(
    c(as.raw(c(0L, 0L, 0L, 1L)), charToRaw("y")),
    bytes,
    fixed = TRUE,
    all = TRUE
  )
  renamed <- bytes
  renamed[y[length(y)] + 4L] <- charToRaw("z")
  e <- expect_error(
    unserialize(renamed),
    "The serialized value of `rep7::Point` does not read",
    fixed = TRUE
  )
  expect_identical(e$code, "object_altered")
  expect_match(
    conditionMessage(e),
    "its names are not those of the fields of its type",
    fixed = TRUE
  )
})
