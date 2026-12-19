# functions.R
# ::r8benchR::
# 2026- EDG rtemis.org

# A typed function whose body is in Rust (src/rust/src/lib.rs), which the maps
# of the table benchmark (bench/tables/) call beside the same function with its
# body in R.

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
