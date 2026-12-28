# file_value.R
# ::R8::
# 2026- EDG rtemis.org

# A file and a directory as values: the classes `r8_file` and `r8_directory`, each a
# character path whose attribute `r8_record` holds the core's record of the value
# (`r/src/rust/src/file_value.rs`).

# %% r8file ----
#' A file as a value
#'
#' `r8file()` reads the contents of a file once and gives a value that states what they
#' are: the SHA-256 of the contents, the size, and the format that the first bytes state.
#' Two values are equal (`==`) where the contents are equal, and those of the secondary
#' files; no name or path counts. A later change of the file changes no value, and
#' `r8file()` gives a new one. A field of the type [type_file()] holds one.
#'
#' The value is a path to R: a character vector of one element, the absolute path, of class
#' `r8_file`, which `readLines()`, `file()`, and [r8read_table()] take. The path is `NA` for
#' a value that a JSON document gave without one, since [r8to_json()] leaves out paths. `$`
#' gives the members:
#'
#' - `basename`: the name without its folder.
#' - `path`: the absolute path.
#' - `digest`: the SHA-256 of the contents, `"sha256:<hex>"`.
#' - `size`: the size in bytes, a double.
#' - `format`: the format that the first bytes state, such as `"bam"`, or `NULL` where they
#'   state none, as those of a text file.
#' - `secondary_files`: a named list from the ending of each secondary file to a list of its
#'   `basename`, `digest`, and `size`.
#'
#' R8 keeps the hash of each file that it reads in the user's folder of data, or in the
#' folder that the environment variable `R8_DATA_DIR` names, and reads the file again only
#' where it has changed, also in a later session. A read that takes longer than half a
#' second shows its progress in an interactive session. A name that states another format
#' than the contents, such as a text file named `s1.bam`, gives a message.
#'
#' `saveRDS()` keeps a value for the same major and minor version of R8: another one refuses
#' its members. A `.r8d` file ([r8write()]) of a value with such a field is the form to keep.
#'
#' @param path Character: The path of the file, a relative one from the working directory; `~`
#'   at its start is the home directory.
#' @param ... Must be empty. Marks the end of the positional parameters:
#'   every parameter after it is passed by its full name; an entry here is
#'   refused, naming the parameter to use.
#' @param secondary_files Optional Character: The files beside it that belong to it, by the
#'   endings of their names: `".bai"` is `s1.bam.bai` beside `s1.bam`, and `"^.dict"`, with
#'   one `^` for each ending replaced, is `genome.dict` beside `genome.fa`.
#' @param verbosity Integer \[0, Inf): 0 writes no message and shows no progress; 1 and above
#'   write the messages of the read and show its progress.
#'
#' @return An `r8_file`.
#'
#' @seealso [r8directory()]; [type_file()], the type of a field.
#'
#' @examples
#' path <- tempfile(fileext = ".csv")
#' writeLines(c("id,age", "a,61"), path)
#' visits <- r8file(path)
#' visits
#' visits$size
#' readLines(visits)
#' visits == r8file(path)
#'
#' @export
r8file <- function(path, ..., secondary_files = NULL, verbosity = 1L) {
  if (...length() > 0L) {
    .refuse_dots(...)
  }
  check_path(path, "path")
  verbosity <- verbosity_of(verbosity)
  res <- r8_file(
    enc2utf8(path.expand(path)),
    enc2utf8(path),
    secondary_files,
    if (verbosity >= 1L) progress_console()
  )
  file_value(res, verbosity)
} # /R8::r8file


# %% r8directory ----
#' A directory as a value
#'
#' `r8directory()` reads the contents of every file in a directory, at any depth, once and
#' gives a value that states what they are. A link is read as what it points to, and the
#' files that a system adds by itself, such as `.DS_Store`, are left out. Two values are
#' equal (`==`) where they hold the same relative paths and the same contents; the name and
#' the path of the directory do not count. A later change in the directory changes no value.
#' A field of the type [type_directory()] holds one.
#'
#' The value is a path to R: a character vector of one element, the absolute path, of class
#' `r8_directory`, which `list.files()` takes. `$` gives the members `basename`, `path`, and
#' `size` as of a file ([r8file()]), `size` the sum over the files, and:
#'
#' - `digest`: the SHA-256 of the entries, their relative paths and the contents of the files.
#' - `entries`: a named list from the path of each file and directory in it, relative to it
#'   with `/` between the names, to a list of the `basename`, the `digest`, and the `size` of
#'   a file, and to `NULL` for a directory.
#'
#' R8 keeps the hashes of the files, shows the progress, and keeps a value in an RDS file as
#' it does of a file.
#'
#' @param path Character: The path of the directory, a relative one from the working
#'   directory; `~` at its start is the home directory.
#' @param ... Must be empty. Marks the end of the positional parameters:
#'   every parameter after it is passed by its full name; an entry here is
#'   refused, naming the parameter to use.
#' @param verbosity Integer \[0, Inf): 0 writes no message and shows no progress; 1 and above
#'   write the messages of the read and show its progress.
#'
#' @return An `r8_directory`.
#'
#' @seealso [r8file()]; [type_directory()], the type of a field.
#'
#' @examples
#' path <- tempfile()
#' dir.create(path)
#' writeLines("61", file.path(path, "age.txt"))
#' run <- r8directory(path)
#' run
#' names(run$entries)
#'
#' @export
r8directory <- function(path, ..., verbosity = 1L) {
  if (...length() > 0L) {
    .refuse_dots(...)
  }
  check_path(path, "path", "directory")
  verbosity <- verbosity_of(verbosity)
  res <- r8_directory(
    enc2utf8(path.expand(path)),
    enc2utf8(path),
    if (verbosity >= 1L) progress_console()
  )
  file_value(res, verbosity)
} # /R8::r8directory


# %% file_value ----
#' The value that a read gives, with its messages raised
#'
#' @param res List of `value` and `messages`, records that `r8_raise()` raises, or what
#'   refused the read.
#' @param verbosity Integer: The verbosity of the call, whose messages 0 silences.
#'
#' @return `value`.
#'
#' @keywords internal
#' @noRd
file_value <- function(res, verbosity) {
  res <- type_result(res)
  if (verbosity >= 1L) {
    for (record in res[["messages"]]) {
      r8_raise(record)
    }
  }
  res[["value"]]
} # /R8::file_value


# %% format.r8_file ----
#' Methods of files and directories
#'
#' The methods of the classes `r8_file` ([r8file()]) and `r8_directory` ([r8directory()]).
#' `format()` and `as.character()` give the path. `$` gives a member, and refuses another
#' name. `==` and `!=` compare the contents of two files, or of two directories; every other
#' operator is refused.
#'
#' @param x,e1,e2 Files or directories.
#' @param name Character: The name of a member.
#' @param ... Unused.
#'
#' @return `format()` and `as.character()`: Character; `==` and `!=`: Logical; `$`: The
#'   member; `print()`: `x`, invisibly.
#'
#' @name r8_file
#' @aliases r8_directory
#' @keywords internal
NULL

#' @rdname r8_file
#' @export
format.r8_file <- function(x, ...) {
  as.vector(unclass(x))
} # /R8::format.r8_file

#' @rdname r8_file
#' @export
format.r8_directory <- format.r8_file

#' @rdname r8_file
#' @export
as.character.r8_file <- format.r8_file

#' @rdname r8_file
#' @export
as.character.r8_directory <- format.r8_file

#' @rdname r8_file
#' @export
print.r8_file <- function(x, ...) {
  cat(unwrap(r8_file_text(x)), "\n", sep = "")
  invisible(x)
} # /R8::print.r8_file

#' @rdname r8_file
#' @export
print.r8_directory <- print.r8_file

#' @rdname r8_file
#' @export
`$.r8_file` <- function(x, name) {
  unwrap(r8_file_member(x, name))
} # /R8::$.r8_file

#' @rdname r8_file
#' @export
`$.r8_directory` <- `$.r8_file`

#' @rdname r8_file
#' @export
Ops.r8_file <- function(e1, e2) {
  if (nargs() == 1L) {
    e2 <- e1
  }
  class <- if (inherits(e1, "r8_directory") || inherits(e2, "r8_directory")) {
    "r8_directory"
  } else {
    "r8_file"
  }
  type <- if (class == "r8_directory") type_directory() else type_file()
  for (arg in c("e1", "e2")) {
    if (!inherits(get(arg), class)) {
      argument_value(get(arg), arg, type)
    }
  }
  unwrap(r8_files_compared(e1, e2, .Generic))
} # /R8::Ops.r8_file

#' @rdname r8_file
#' @export
Ops.r8_directory <- Ops.r8_file
