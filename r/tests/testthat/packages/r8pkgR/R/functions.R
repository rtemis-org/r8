# functions.R
# ::r8pkgR::
# 2026- EDG rtemis.org

# Typed functions whose bodies are in Rust (src/rust/src/functions.rs).
# `spread()`, `portion()`, `share()`, `counted()`, and `filled()` return one
# value, which the expressions of R8::calc() call once for each group;
# `count_of()` gives the calls of `counted()` so far. `count_n()` takes a
# Rust-stored `Count`, whose codec builds the value of a default that a
# declaration's IR gives it. `wide()` forces 33 typed parameters, beyond the
# 32 that a call holds on the C stack (`R8_FORCED`, R8's `src/view.c`), beside
# `...`.

clip <- R8::new_function(
  "clip",
  function(
    x = R8::arg(R8::type_vec(R8::type_double()), description = "The values."),
    lo = R8::arg(R8::type_double(), description = "The lower bound."),
    hi = R8::arg(R8::type_double(), description = "The upper bound.")
  ) {
    R8::rust()
  },
  rules = list(order = R8::rule(lo <= hi)),
  return_type = R8::type_vec(R8::type_double()),
  description = "Holds each element between `lo` and `hi`."
)

level <- R8::new_function(
  "level",
  function(
    x = R8::arg(
      R8::type_vec(R8::type_double()),
      description = "Inflows, in order."
    ),
    lo = R8::arg(R8::type_double(), 0, description = "The floor."),
    hi = R8::arg(R8::type_double(), description = "The capacity.")
  ) {
    R8::rust()
  },
  rules = list(order = R8::rule(lo <= hi)),
  return_type = R8::type_vec(R8::type_double()),
  description = "Holds a running sum between `lo` and `hi`."
)

tally <- R8::new_function(
  "tally",
  function(
    x = R8::arg(R8::type_vec(R8::type_integer())),
    label = R8::arg(R8::type_character(), "n"),
    flags = R8::arg(R8::optional(R8::type_vec(R8::type_logical())), NULL),
    bytes = R8::arg(
      R8::optional(R8::type_raw()),
      description = "The bytes; three where omitted."
    ),
    na.rm = R8::arg(R8::type_logical(), FALSE),
    data = NULL,
    k = R8::arg(
      R8::optional(R8::type_integer()),
      description = "The count; the length of `x` where omitted."
    ),
    ...
  ) {
    R8::rust()
  },
  return_type = R8::type_character()
)

fraction <- R8::new_function(
  "fraction",
  function(
    part = R8::arg(R8::type_double()),
    whole = R8::arg(R8::type_double())
  ) {
    R8::rust()
  },
  return_type = R8::type_double(max = 1)
)

unwound <- R8::new_function(
  "unwound",
  function() R8::rust(),
  return_type = R8::type_double()
)

spread <- R8::new_function(
  "spread",
  function(
    x = R8::arg(R8::type_vec(R8::type_double()), description = "The values.")
  ) {
    R8::rust()
  },
  return_type = R8::type_double(),
  description = "The largest value less the smallest."
)

portion <- R8::new_function(
  "portion",
  function(
    x = R8::arg(R8::type_vec(R8::type_double()), description = "The parts."),
    whole = R8::arg(
      R8::type_vec(R8::type_double()),
      description = "The wholes."
    ),
    scale = R8::arg(
      R8::type_double(),
      1,
      description = "The factor of the ratio."
    )
  ) {
    R8::rust()
  },
  rules = list(scale = R8::rule(scale > 0)),
  return_type = R8::type_double(min = 0),
  description = "`scale` times the sum of `x` over the sum of `whole`."
)

share <- R8::new_function(
  "share",
  function(
    x = R8::arg(R8::type_vec(R8::type_double()), description = "The parts."),
    n = R8::arg(R8::type_integer(), description = "The number of shares.")
  ) {
    R8::rust()
  },
  ensures = list(bound = R8::rule(.result <= sum(x) / n)),
  return_type = R8::type_double(),
  description = "The sum of `x` over `n`; twice it for more than two parts; an error for none."
)

counted <- R8::new_function(
  "counted",
  function(
    x = R8::arg(R8::type_vec(R8::type_double()), description = "The values.")
  ) {
    R8::rust()
  },
  return_type = R8::type_double(),
  description = "The sum of `x`, counting its calls; an error for a negative value."
)

count_n <- R8::new_function(
  "count_n",
  function(c = R8::arg(Count, description = "A count.")) {
    R8::rust()
  },
  return_type = R8::type_integer(),
  description = "The number `n` of `c`."
)

count_of <- R8::new_function(
  "count_of",
  function() R8::rust(),
  return_type = R8::type_integer(),
  description = "The calls of `counted()` so far."
)

filled <- R8::new_function(
  "filled",
  function(
    x = R8::arg(R8::type_vec(R8::type_double()), description = "The values."),
    n = R8::arg(
      R8::type_integer(),
      description = "The length of the vector that R allocates."
    )
  ) {
    R8::rust()
  },
  return_type = R8::type_double(),
  description = "The length of `x`, after R allocates a vector of `n` doubles."
)

wide <- R8::new_function(
  "wide",
  function(
    p01 = R8::arg(R8::type_double(), 0),
    p02 = R8::arg(R8::type_double(), 0),
    p03 = R8::arg(R8::type_double(), 0),
    p04 = R8::arg(R8::type_double(), 0),
    p05 = R8::arg(R8::type_double(), 0),
    p06 = R8::arg(R8::type_double(), 0),
    p07 = R8::arg(R8::type_double(), 0),
    p08 = R8::arg(R8::type_double(), 0),
    p09 = R8::arg(R8::type_double(), 0),
    p10 = R8::arg(R8::type_double(), 0),
    p11 = R8::arg(R8::type_double(), 0),
    p12 = R8::arg(R8::type_double(), 0),
    p13 = R8::arg(R8::type_double(), 0),
    p14 = R8::arg(R8::type_double(), 0),
    p15 = R8::arg(R8::type_double(), 0),
    p16 = R8::arg(R8::type_double(), 0),
    p17 = R8::arg(R8::type_double(), 0),
    p18 = R8::arg(R8::type_double(), 0),
    p19 = R8::arg(R8::type_double(), 0),
    p20 = R8::arg(R8::type_double(), 0),
    p21 = R8::arg(R8::type_double(), 0),
    p22 = R8::arg(R8::type_double(), 0),
    p23 = R8::arg(R8::type_double(), 0),
    p24 = R8::arg(R8::type_double(), 0),
    p25 = R8::arg(R8::type_double(), 0),
    p26 = R8::arg(R8::type_double(), 0),
    p27 = R8::arg(R8::type_double(), 0),
    p28 = R8::arg(R8::type_double(), 0),
    p29 = R8::arg(R8::type_double(), 0),
    p30 = R8::arg(R8::type_double(), 0),
    p31 = R8::arg(R8::type_double(), 0),
    p32 = R8::arg(R8::type_double(), 0),
    p33 = R8::arg(R8::type_double(), description = "The last value."),
    ...
  ) {
    R8::rust()
  },
  return_type = R8::type_double(),
  description = "The sum of the 33 values and the count of the further arguments."
)

reading <- R8::new_function(
  "reading",
  function(
    part = R8::arg(R8::type_double()),
    whole = R8::arg(R8::type_double())
  ) {
    R8::rust()
  },
  return_type = Reading,
  description = "The quotient of `part` and `whole`."
)

readings <- R8::new_function(
  "readings",
  function(
    part = R8::arg(R8::type_double()),
    whole = R8::arg(R8::type_double())
  ) {
    R8::rust()
  },
  return_type = Readings,
  description = "Nine times `part`, and in `j` the quotient of `part` and `whole`."
)

reading_series <- R8::new_function(
  "reading_series",
  function(
    part = R8::arg(R8::type_double()),
    whole = R8::arg(R8::type_double())
  ) {
    R8::rust()
  },
  return_type = Signal,
  description = "A signal of `part` and the quotient of `part` and `whole`."
)

marked <- R8::new_function(
  "marked",
  function(at = R8::arg(R8::type_character())) R8::rust(),
  return_type = Marks,
  description = "Marks with R's missing value in the field `at`."
)

station <- R8::new_function(
  "station",
  function(
    part = R8::arg(R8::type_double()),
    whole = R8::arg(R8::type_double())
  ) {
    R8::rust()
  },
  return_type = Station,
  description = "A station with the quotient of `part` and `whole`."
)

#' A score whose fields have other storage than their types declare
#'
#' @export
score <- R8::new_function(
  "score",
  function() R8::rust(),
  return_type = Score,
  description = "A score of 2 points and the grade `pass`."
)
