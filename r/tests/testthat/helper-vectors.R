# helper-vectors.R
# ::R8::
# 2026- EDG rtemis.org

# How R holds a vector: at which address, and whether R has written it out.
# spec: R8/class-system#values-in-r

# The address of the object `x`, as tracemem() gives it, in an R built with
# memory profiling.
address <- function(x) {
  on.exit(untracemem(x))
  tracemem(x)
}

# That `x` and `y` are one object. An R without memory profiling states no
# address, and the test goes on without the comparison.
expect_same_vector <- function(x, y) {
  if (!capabilities("profmem")) {
    return(invisible())
  }
  expect_identical(address(x), address(y))
}

# Whether `x` is a sequence, or texts made from one, that R has not written
# out: serialize() writes it as its few numbers then, in fewer bytes than it has
# elements, and in 4 bytes or more for each element otherwise.
is_compact <- function(x) {
  length(serialize(x, NULL)) < length(x)
}

# How R represents `x`: "altrep" for an ALTREP class, such as that of a view
# of a field, "wrapper" for base R's wrapper of a vector, or "plain". It takes an
# R8 with the oracle.
vector_representation <- function(x) {
  .Call("wrap__r8_representation", x, PACKAGE = "R8")
}

# That R represents `x` as `expected`. An R8 without the oracle goes on without
# the comparison.
expect_representation <- function(x, expected) {
  if (has_oracle()) {
    expect_identical(vector_representation(x), expected)
  }
}

# Whether Rust holds the value `x`, whose structure then states the bytes of
# its state after its type.
rust_stored <- function(x) {
  grepl("^<[^>]+> [0-9.]+ ([KMG]i)?B", format(R8::r8inspect(x))[1L])
}

# The list `x` in base R's wrapper, which R makes by itself for a list of 64 or
# more elements alone: the bytes that serialize() writes for the wrapper of an
# ALTREP list (R Internals, "Serialization Formats"), read back. They are the
# code of an ALTREP object, 238; its class, package, and type; a pair of the
# list and its two marks, the order `NA` and 0 for possible missing values;
# and no attributes, 254.
wrapped <- function(x) {
  class <- pairlist(as.name("wrap_list"), as.name("base"), 19L)
  b <- serialize(list(class, pairlist(x)), NULL, version = 3L)
  head <- 18L + readBin(b[15:18], "integer", endian = "big")
  marks <- serialize(c(NA, 0L), NULL, version = 3L)[-seq_len(head)]
  w <- unserialize(c(
    b[seq_len(head)],
    as.raw(c(0, 0, 0, 238)),
    b[seq.int(head + 9L, length(b) - 4L)],
    marks,
    as.raw(c(0, 0, 0, 254))
  ))
  attributes(w) <- attributes(x)
  w
}

# The source of the functions above for the R sessions of the package tests.
VECTORS <- unlist(lapply(
  c("vector_representation", "rust_stored", "wrapped"),
  function(name) c(paste(name, "<-"), deparse(get(name)))
))
