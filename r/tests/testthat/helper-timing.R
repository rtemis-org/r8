# helper-timing.R
# ::R8::
# 2026- EDG rtemis.org

# Whether the R8 that the tests run is an installed package: an installed
# package's directory holds `Meta/package.rds`, and the source directory that
# `pkgload::load_all()` loads holds none. A test whose outcome depends on
# duration runs against an installed release build, since `load_all()` runs a
# debug build several times slower.
is_installed_build <- function() {
  path <- getNamespaceInfo("R8", "path")
  file.exists(file.path(path, "Meta", "package.rds"))
}

skip_unless_installed_build <- function() {
  skip_if_not(
    is_installed_build(),
    "a test of duration runs against an installed build of R8"
  )
}
