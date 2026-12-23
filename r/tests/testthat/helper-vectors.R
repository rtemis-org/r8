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

# That R represents `x` as `expected`: "altrep" for an ALTREP class, such as
# that of a view of a field, "wrapper" for base R's wrapper of a vector, or
# "plain". An R8 without the oracle goes on without the comparison.
expect_representation <- function(x, expected) {
  if (!has_oracle()) {
    return(invisible())
  }
  found <- .Call("wrap__r8_representation", x, PACKAGE = "R8")
  expect_identical(found, expected)
}
