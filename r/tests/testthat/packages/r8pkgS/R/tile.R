# tile.R
# ::r8pkgS::
# 2026- EDG rtemis.org

# The generics declared in R whose impls for Tile are in Rust, with a parameter
# and a result of a type of r8pkgR; `pair_count()` returns a `pkgr::Count`,
# whose codec refuses an odd number.

gap <- R8::generic("gap", R8::params(x, y = R8::arg(r8pkgR::Interval)))
lower <- R8::generic("lower", R8::params(x), return_type = r8pkgR::Interval)
pair_count <- R8::generic(
  "pair_count",
  R8::params(x),
  return_type = r8pkgR::Count
)
