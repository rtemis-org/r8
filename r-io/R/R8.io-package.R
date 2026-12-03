# R8.io-package.R
# ::R8.io::
# 2026- EDG rtemis.org

#' R8.io: table files and R8 types
#'
#' [r8read_table()] reads a file as a value of a table type, [r8check_file()] reports
#' what in a file does not read as a type, and [r8write_table()] writes a table.
#' `library(R8.io)` attaches R8, whose functions work on the tables that R8.io
#' reads.
#'
#' @keywords internal
#' @importFrom R8 Raven
"_PACKAGE"

# R8 is in Depends, so `library(R8.io)` attaches it. The import above names R8
# in the namespace, which R CMD check asks of a package in Depends; the code
# calls R8 as `R8::name`.
