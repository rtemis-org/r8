# settings.R
# ::R8::
# 2026- EDG rtemis.org

# R8's settings: the values that R8's functions take where an argument whose
# default the function decides is `NULL`, and the settings of the session that
# no argument takes, such as `string_writes`. The core holds the list of settings
# and R's sources of each, in order (rtemis_r8::settings); the binding reads
# the sources (src/rust/src/settings.rs), the environment variables once, as R8
# loads (`r8_read_environment()`).
# spec: R8/class-system#settings

# %% r8setting ----
#' R8's settings
#'
#' A function of R8 whose argument `n_threads`, `table_style`, `html_style`,
#' `theme`, or `output_type` is `NULL`, as where the call omits it, takes the
#' value of the setting of that name at that call. A function that writes the
#' strings of a new character vector takes the setting `string_writes`,
#' [r8pivot()] the setting `pivot_max_columns`, and [r8pivot()], [r8join()],
#' and [r8unpivot()] the setting `memory_limit`, which the session alone sets:
#' no function takes them as arguments. R8 reads each
#' setting from its sources in order, and the first source that holds a value
#' gives it:
#'
#' - `n_threads`, the threads that the work of a function in Rust uses: the
#'   option `r8.n_threads`; then the built-in count, the performance cores of a
#'   processor that also has efficiency cores, as on macOS and on Intel's
#'   hybrid processors under Linux, otherwise half the logical cores, at least
#'   1, at most 2 where the environment variable `_R_CHECK_LIMIT_CORES_` is
#'   set, as `R CMD check` sets it, and at most `OMP_THREAD_LIMIT`.
#' - `table_style`, the style of a printed table, `"box"`, a box of light lines
#'   around the grid, or `"grid"`, the grid without lines: the option
#'   `r8.table_style`; then `"box"`.
#' - `html_style`, the style of HTML output, `"inline"`, a `style` attribute on
#'   each span, or `"classes"`, a class on each span for the stylesheet of
#'   [r8css()]: the option `r8.html_style`; then `"inline"`.
#' - `theme`, the styles of the roles of text, a theme of [r8theme()]: the
#'   theme of the running `print()`; the option `r8.theme`; then R8's theme.
#' - `output_type`, the output type of printed text, `"plain"`, `"ansi"`,
#'   `"html"`, or `"markdown"`: the output type of the running `print()`, which
#'   a `Print` impl that writes with `cat()` reads; the option `r8.output_type`;
#'   the environment variable `R8_OUTPUT_TYPE`; then the session: `"plain"`
#'   where `NO_COLOR` is set or knitr runs, `"ansi"` in Positron, in RStudio
#'   with console color, and where standard output is a terminal, other than in
#'   R.app and Rgui, and `"plain"` otherwise.
#' - `string_writes`, the form in which R8 writes the strings of a new
#'   character vector, `"api"`, each string through R's `SET_STRING_ELT()`, or
#'   `"direct"`, stores of their pointers into the vector's array: the option
#'   `r8.string_writes`; the environment variable `R8_STRING_WRITES`; then
#'   `"api"`. [r8filter()], [r8sort()], [r8join()], `[`, `rbind()`,
#'   [r8unpivot()], [r8pivot()], and [r8to_data_frame()] with `copy = TRUE`
#'   read it where they write a column of texts.
#' - `pivot_max_columns`, the new columns that a pivot gives at most; a pivot
#'   that gives more is refused, naming the names column: the option
#'   `r8.pivot_max_columns`; then 100,000.
#' - `memory_limit`, the bytes that a call of [r8pivot()], [r8join()], or
#'   [r8unpivot()], or a grouping of rows by key columns of [r8summarize()],
#'   [r8map()], or [r8set()], allocates at most, a number, or `Inf` for the
#'   address space alone: the option `r8.memory_limit`; the environment variable
#'   `R8_MEMORY_LIMIT`; then the memory available at the call, a reading of
#'   the machine's current use: on Linux, `MemAvailable` of `/proc/meminfo`
#'   and the limit of the process's cgroup less the memory it holds, the
#'   smaller; on macOS, the free, inactive, and purgeable pages; on Windows,
#'   the smaller of the physical memory available and the commit charge left.
#'   Where the machine gives no reading, as under webR, the address space alone
#'   bounds a call.
#'
#' A call of [r8pivot()], [r8join()], or [r8unpivot()] computes the bytes that
#' it allocates, by part, before it allocates them. A call whose need is above
#' `memory_limit` is refused, with the need, its parts, the limit, and the
#' setting that admits it (`pivot_memory`, `join_memory`, `unpivot_memory`); its
#' dry run ([r8dry_run()]) and its plan ([r8explain()]) give the same refusal.
#' A grouping of rows by key columns, of [r8summarize()], [r8map()], and
#' [r8set()] with `by` and of [r8pivot()], admits the arrays that the rows
#' bound before it groups, then the index of the groups as it allocates it: a
#' direct index of a key's range once the pass of its bounds gives the width,
#' and a hash of the distinct keys before each growth. A need above the limit,
#' or an allocation that the allocator refuses, is the refusal of the call
#' (`summarize_memory`, `map_memory`, `set_memory`, `pivot_memory`), and its
#' plan ([r8explain()]) gives the same refusal.
#' A call whose need is above half the limit runs, with a message of the class
#' `r8_cost` (`memory_share`) that states the need and its share of the limit;
#' `verbosity = 0L` silences it. Under the built-in limit, a call that needs
#' less than 64 MiB reads nothing and runs; a limit that the option or the
#' environment variable states applies at every size.
#'
#' Direct stores take the strings that the input columns hold into the vectors
#' that the call allocates; a column whose source is an ALTREP vector, such as
#' `as.character(1:3)`, is written through `SET_STRING_ELT()`. Direct stores
#' leave the reference counts of the strings below their references, which
#' `SET_STRING_ELT()` keeps. R8 stores strings directly on R 4.6 and earlier,
#' the versions on which it checked the stores, and through
#' `SET_STRING_ELT()` on a newer R. The startup message of `library(R8)`
#' states the setting where it is `"direct"`, with the risk of direct stores,
#' or, on a newer R, that R8 writes through `SET_STRING_ELT()`; no call
#' signals it, so an option set after `library(R8)` takes effect at the next
#' call without a message.
#'
#' R8 reads an option at each call, and the environment variables
#' `R8_OUTPUT_TYPE`, `R8_STRING_WRITES`, and `R8_MEMORY_LIMIT` once, when it
#' loads: every call,
#' `r8setting()`, and the startup message take the value that each held then,
#' and a value that `Sys.setenv()` sets later applies in the next session. The
#' built-in count of threads is read once in a session, at its first use. A
#' value of an option or of an environment variable that is not of the
#' setting's type is refused at the call that reads it.
#'
#' `r8setting(key = )` returns the value that a call takes at that moment, and
#' says where it comes from in a message of the class `r8_setting`: the value, its
#' source, the sources in order, the calls that read the setting, and, for
#' `string_writes` of `"direct"`, the risk of direct stores, and, for the
#' built-in `memory_limit`, the reading and where it was read. `r8setting()`
#' returns a table of every setting.
#'
#' @param ... Must be empty. Marks the end of the positional parameters:
#'   every parameter after it is passed by its full name; an entry here is
#'   refused, naming the parameter to use.
#' @param key Optional character: The key of a setting, `"n_threads"`,
#'   `"table_style"`, `"html_style"`, `"theme"`, `"output_type"`,
#'   `"string_writes"`, `"pivot_max_columns"`, or `"memory_limit"`; `NULL` for
#'   the table of every setting.
#' @param verbosity Integer [0, Inf): 0 writes no message, and 1 the message of
#'   the value of `key` and its sources.
#'
#' @return With `key`, the setting's value: an integer for `n_threads` and
#'   `pivot_max_columns`, a double for `memory_limit`, `Inf` where the machine
#'   gives no reading, an `r8_theme` object for `theme`, and a string for the
#'   others. Without, a
#'   value of the table type `R8::Settings`, one row for each setting: `key`;
#'   `type`, the notation of the declared type of its value; `value`, the value
#'   as the message writes it; `source`, the source of the value; and `rule`,
#'   the sources in order.
#'
#' @author EDG
#' @export
#'
#' @examples
#' r8setting(key = "n_threads")
#' op <- options(r8.table_style = "grid")
#' r8setting(key = "table_style")
#' options(op)
#' r8setting()
r8setting <- function(..., key = NULL, verbosity = 1L) {
  if (...length() > 0L) {
    .refuse_dots(...)
  }
  verbosity <- verbosity_of(verbosity)
  if (is.null(key)) {
    return(settings_table())
  }
  key <- argument_value(key, "key", "setting")
  res <- setting_of(key)
  if (verbosity >= 1L) {
    text <- r8_setting_text(key, res[["value"]], res[["source"]])
    message(r8_condition(text[["message"]]))
  }
  if (identical(key, "theme")) {
    return(res[["value"]] %||% r8theme())
  }
  res[["value"]]
} # /R8::r8setting


# %% .memory_limit ----
#' The setting `memory_limit` as it is set
#'
#' For packages of R8's runtime that check the memory of their own calls in
#' their own Rust core, such as a reader of files: returns the setting
#' `memory_limit` as [r8setting()] lists its sources, without reading the
#' machine. The option `r8.memory_limit`, then the environment variable
#' `R8_MEMORY_LIMIT` as R8 read it when it loaded, then the built-in limit,
#' the memory available at the call, which the package's core reads where the
#' call's need reaches 64 MiB.
#'
#' @return `NULL` for the built-in limit; a double, the whole bytes that the
#'   option or the environment variable states, rounded down; or `Inf`, the
#'   address space alone. A value of the option or of the environment variable
#'   that is not a number of bytes is refused (`value_problems_option`).
#'
#' @examples
#' .memory_limit()
#' op <- options(r8.memory_limit = 64e9)
#' .memory_limit()
#' options(op)
#'
#' @keywords internal
#' @export
.memory_limit <- function() {
  res <- r8_memory_limit()
  if (inherits(res, "r8_refused")) {
    refuse_source(res)
  }
  res
} # /R8::.memory_limit


# %% setting_of ----
#' The value of one of R8's settings that a call takes at that moment
#'
#' The binding reads R's sources of the setting in the order of the core's list
#' (`r8_setting()`); a source whose value is not of the setting's type is
#' refused (`refuse_source()`).
#'
#' @param key Character: The setting's key.
#'
#' @return List: `value`, the value, `NULL` for R8's theme; and `source`, the
#'   position of its source among R's sources, from 1.
#'
#' @keywords internal
#' @noRd
setting_of <- function(key) {
  facts <- if (identical(key, "output_type")) {
    output_facts()
  } else {
    list(running = .r8_print[[key]])
  }
  refuse_source(r8_setting(key, facts))
} # /R8::setting_of


# %% refuse_source ----
#' Refuse a source of a setting whose value is not of the setting's type
#'
#' @param res List: What the binding gives (`r8_setting()`,
#'   `r8_determine_output()`).
#'
#' @return `res`, where it holds no `refused`; otherwise signals
#'   `value_problems_option`, or, for a theme, the refusal of an object that is
#'   no theme.
#'
#' @keywords internal
#' @noRd
refuse_source <- function(res) {
  refused <- res[["refused"]]
  if (is.null(refused)) {
    return(res)
  }
  if (is.null(refused[["argument"]])) {
    refuse_argument(refused[["name"]], refused[["value"]], "theme")
  }
  option_value(refused[["name"]], refused[["argument"]], refused[["value"]])
} # /R8::refuse_source


# %% settings_table ----
#' The table of R8's settings
#'
#' @return A value of `R8::Settings`, one row for each setting.
#'
#' @keywords internal
#' @noRd
settings_table <- function() {
  keys <- r8_setting_keys()
  rows <- lapply(keys, function(k) {
    res <- setting_of(k)
    r8_setting_text(k, res[["value"]], res[["source"]])
  })
  col <- function(name) vapply(rows, `[[`, "", name)
  settings_type(
    key = keys,
    type = col("type"),
    value = col("value"),
    source = col("source"),
    rule = col("rule")
  )
} # /R8::settings_table


# %% declare_settings ----
#' Declare R8's table type of its settings
#'
#' `R8::Settings`, the type of the value that [r8setting()] gives without a
#' key.
#'
#' @return `NULL`, invisibly.
#'
#' @keywords internal
#' @noRd
declare_settings <- function() {
  assign(
    "settings_type",
    new_table_type(
      "Settings",
      columns = result_columns(list(
        key = column(type_character(), description = "The setting's key."),
        type = column(
          type_character(),
          description = "The notation of the declared type of its value."
        ),
        value = column(
          type_character(),
          description = "The value that a call takes when the table is made."
        ),
        source = column(
          type_character(),
          description = "The source of the value."
        ),
        rule = column(
          type_character(),
          description = "The sources, in the order R8 reads them."
        )
      )),
      description = "R8's settings, one row for each."
    ),
    envir = topenv()
  )
  invisible(NULL)
} # /R8::declare_settings
