# helper-session.R
# ::R8::
# 2026- EDG rtemis.org

# The options and environment variables of a test, restored when it ends.

# Runs `code` with the options `opts` set.
with_opts <- function(opts, code) {
  op <- options(opts)
  on.exit(options(op))
  code
}

# Runs `code` with the environment variables `vars` set, `""` unsetting one.
# R8 reads the variables of its settings again after it sets them and after it
# restores them, as it reads them when it loads (`r8_read_environment()`).
with_env <- function(vars, code) {
  old <- Sys.getenv(names(vars), unset = NA, names = TRUE)
  on.exit({
    for (n in names(old)) {
      if (is.na(old[[n]])) {
        Sys.unsetenv(n)
      } else {
        do.call(Sys.setenv, as.list(old[n]))
      }
    }
    r8_read_environment()
  })
  for (n in names(vars)) {
    if (nzchar(vars[[n]])) {
      do.call(Sys.setenv, as.list(vars[n]))
    } else {
      Sys.unsetenv(n)
    }
  }
  r8_read_environment()
  code
}
