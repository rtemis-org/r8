# R8-package.R
# ::R8::
# 2026- EDG rtemis.org

#' @name R8-package
#'
#' @title R8: Structs, Enums, and Traits with a 'Rust' Runtime
#'
#' @description
#' A type system for R whose runtime is the 'rtemis-r8' 'Rust' crate, shared
#' with other host languages.
#'
#' @section Help by task:
#' - Make and read tables: [Raven()], [r8to_raven()], [r8to_data_frame()],
#'   [r8columns()], [r8clean_names()], [r8check()].
#' - Work on tables: [r8filter()], [r8select()], [r8drop()], [r8rename()],
#'   [r8set()], [r8set_levels()], [r8rename_levels()], [r8nan_to_missing()],
#'   [r8omit_missing()], [r8require_nonmissing()], [cells of a table][table_cells], [r8sort()], [r8deduplicate()],
#'   [r8summarize()], [r8pairwise_cor()], [r8map()], [r8pivot()],
#'   [r8unpivot()], [r8join()], [r8join_asof()], [r8join_overlap()].
#' - Expressions over columns: [calc()], [calcs()], [each()], [val()],
#'   [r8dry_run()], [r8explain()].
#' - Table files: [r8read_table()], [r8check_file()], [r8write_table()],
#'   [r8infer()], [r8set_types()], [limits()].
#' - R8 data files, RDS, and JSON: [r8write()], [r8read()], [r8write_rds()],
#'   [r8read_rds()], [r8to_json()], [r8from_json()], [r8to_json_schema()].
#' - Files and directories as values: [r8file()], [r8directory()].
#' - Declare types: [new_struct()], [new_enum()], [new_table_type()],
#'   [field()], [column()], [variant()], [rule()],
#'   \code{\link[=\%??\%]{\%??\%}}.
#' - Types of fields and columns: [type_logical()], [type_integer()],
#'   [type_double()], [type_character()], [type_date()], [type_posixct()],
#'   [type_posixct_open()], [type_civil_datetime()], [type_factor()],
#'   [type_factor_open()], [type_position()], [type_raw()], [type_file()],
#'   [type_directory()], [type_vec()],
#'   [type_matrix()], [type_array()], [type_sparse_matrix()],
#'   [type_btree_map()], [type_index_map()], [type_table()],
#'   [type_semi_structured()], [type_dyn()], [type_subtype()],
#'   [R's own column types][type_r], [host_class()], [optional()].
#' - Values of declared types: [fields of a value][r8_value_fields],
#'   [r8expose()],
#'   [guards of a value][r8_value_guards],
#'   [comparison of values][Ops.r8_value], [r8validate()], [r8hash()],
#'   [r8equal()], [r8_differences], [r8size()], [r8inspect()], [r8is_variant()],
#'   [r8variant_name()], [r8ancestors()], [r8upcast()], [r8resolve()],
#'   [r8rules()], [r8schema()].
#' - Convert values: [r8conform()], [r8convert()], [r8converter()],
#'   [r8update()], [r8as_civil()], [r8as_instant()], [r8with_zone()].
#' - Functions, generics, and traits: [new_function()], [generic()],
#'   [new_trait()], [trait_method()], [implement()], [impl()], [impl_method()],
#'   [params()], [arg()], [the standard traits][standard_traits], [r8method()],
#'   [r8next_impl()], [r8ambiguities()], [r8clear_dispatch()],
#'   [r8call_to_json()], [r8call_from_json()], [r8check_call()],
#'   [new_workflow()], [question()].
#' - Print and format: [format_line()],
#'   [print and format of a value][r8_value_text], [r8text()], [r8span()],
#'   [r8theme()], [r8css()], [print and format of a declaration][r8_format],
#'   [print of a trait][format.r8_trait].
#' - Packages and Rust: [r8register()], [r8rd()], [rust()],
#'   [r8rust_signature()], [r8document_rust()].
#' - Settings, conditions, and the runtime: [r8setting()], [r8diagnostic()],
#'   [r8bench()], [r8runtime_version()], and on this page
#'   [the arguments of R8's functions][r8arguments] and
#'   [names shared with other packages][R8-shared-names].
#'
#' @section Runtime:
#' [r8runtime_version()].
#'
#' @section Types:
#' Each of R8's types describes one value: [type_double()] is one double, a
#' double vector of length 1 in R, and `type_vec(type_double())` declares a
#' vector of doubles ([type_vec()]). A factor, a matrix, a table, and a map are
#' each one value of their type, and a column's type is the type of one cell.
#' `allow_missing = TRUE` in the constructor of an atomic type or a factor type admits R's
#' typed `NA`, such as `NA_real_`: a value is there to record, and is not known.
#' [optional()] of any type admits `NULL`: no value is given.
#'
#' @section Names:
#' A function that a declaration is written with takes no prefix:
#' [new_struct()], [type_double()], [field()], [rule()], [impl()],
#' [generic()], [params()], [arg()], and the standard traits. A function that
#' operates on values, types, tables, or packages begins with `r8` joined to
#' its first word, with underscores between the later words: [r8filter()],
#' [r8hash()], [r8to_json()], [r8register()]. S3 classes, condition classes,
#' and value attributes take the prefix `r8_`; `R8_` prefixes the environment
#' variable `R8_OUTPUT_TYPE`.
#'
#' @section The arguments of R8's functions:
#' Each function of R8 with optional parameters takes an empty `...`
#' after its required parameters, which marks the end of its positional
#' parameters, as Python's bare `*` does: `r8set(x, values, ..., by = NULL,
#' n_threads = NULL, reorder_levels = FALSE, round_to_microsecond = FALSE,
#' convert_zones = FALSE, verbosity = 1L)`.
#'
#' - A parameter before `...` takes its argument by position or by name, and R
#'   matches a prefix of its name: `r8set(r, val = v)` gives `values`.
#' - A parameter after `...` takes its argument by its full name alone:
#'   `r8set(r, v, by = "ward", n_threads = 2L)`.
#' - An argument that matches no parameter is refused before the function
#'   evaluates any argument, with the code `call_arguments_unmatched` and the
#'   parameter to use: the full name of the one parameter whose name a prefix
#'   begins (`n = 2L` gives `n_threads = 2L`), the parameters that an ambiguous
#'   prefix begins, the parameter whose name is nearest, or, for an argument
#'   without a name, the parameter after the positional ones that it takes
#'   (`r8set(r, v, "ward")` gives `by = "ward"`).
#'
#' A generic whose [params()] declare `"*"` takes its arguments by the same
#' rule; R8's generics [r8select()], [r8drop()], and [r8map()] are such
#' generics. In [each()], [calcs()], [Raven()], [params()], [r8theme()],
#' [r8text()], [r8method()], [r8call_to_json()], and
#' `implement(generic, Type) <- fn`, `...` holds the entries of the call, and
#' the parameters after it take their arguments by their full names.
#'
#' @section Names shared with other packages:
#' R8 exports names that other packages also export. Where both packages are
#' attached, the package attached last masks the other, and a call writes the
#' qualified form of the function it means: `R8::column()` in a declaration of a
#' table, `shiny::column()` in a layout. In an argument whose help says so, a bare
#' call is R8's function, whatever the other package. A package that imports R8 resolves each
#' name by its imports. R8 exports no name that base R or a recommended package
#' exports.
#'
#' | Name in R8 | Other packages that export it | Qualified forms |
#' |:--|:--|:--|
#' | [calc()] | 'raster' | `R8::calc()`, `raster::calc()` |
#' | [column()] | 'shiny' | `R8::column()`, `shiny::column()` |
#' | [each()] | 'plyr' | `R8::each()`, `plyr::each()` |
#' | [field()] | 'arrow', 'rtemis.llm', 'seewave', 'vctrs' | `R8::field()`, `arrow::field()`, `vctrs::field()` |
#' | [new_function()] | 'rlang' | `R8::new_function()`, `rlang::new_function()` |
#' | [params()] | 'S4Vectors' | `R8::params()`, `S4Vectors::params()` |
#' | [Print][standard_traits] | 'lava' | `R8::Print`, `lava::Print` |
#' | [rule()] | 'cli' | `R8::rule()`, `cli::rule()` |
#' | [Table][standard_traits] | 'arrow' | `R8::Table`, `arrow::Table` |
#'
#' The other packages are those that export a name of R8 among 504 packages of
#' CRAN and Bioconductor, installed on 2026-12-05.
#'
#' @section Table files:
#' [r8read_table()] reads a CSV, TSV, or Parquet file as a value of a table type,
#' [r8check_file()] reports what in a file does not read as a type,
#' [r8set_types()] reads the texts of a table as the values of their types, and
#' [r8write_table()] writes a table.
#'
#' @section Settings:
#' [r8setting()]: the values that R8's functions take where an argument such as
#' `n_threads` or `output_type` is `NULL`, and the sources of each.
#'
#' @section Conditions:
#' Every error R8 signals is the record of a message of R8's catalog, worded in
#' Rust. Its message is a headline that ends with the message's code in
#' brackets, such as `[unknown_column]`, and, where they apply, the labeled
#' lines `Expected:`, `Received:`, and one `Suggestion:` per action. Its fields
#' are `code`; `headline`; `expected`, a string or `NULL`; `received`, the
#' description of the object that the call got (`kind`, and `class`, `length`,
#' `rows`, `columns`, and `text` where they apply) or `NULL`; `suggestions`, a
#' list whose elements hold `text` and, where the action is a call, `call`, its
#' call document; and `problems`, a data frame of a value's problems or `NULL`.
#' Its classes are `r8_error_<code>`, the classes of its kind, `r8_error`,
#' `error`, and `condition`, so that `tryCatch(f(), r8_error_unknown_column = h)`
#' handles one code. The classes of the kinds are:
#' - `r8_declaration_error`: a declaration of a type, trait, impl, or generic
#'   that does not pass its checks, or a package whose declarations do not
#'   register.
#' - `r8_type_error`: an argument of the wrong kind, such as a type object
#'   where a value is expected; its subclass `r8_result_error` is a method's
#'   result that does not satisfy the return type, or a replacement method or
#'   `From` impl that returns a value of another type.
#' - `r8_value_error`: a value that does not satisfy its type; its subclasses
#'   are `r8_argument_error`, an argument that does not satisfy what the
#'   function takes, such as the arguments of a generic's call that do not
#'   satisfy their types, `r8_codec_missing_error`, a Rust-stored type whose
#'   codec is not registered, and `r8_error_document_types_unregistered`, a
#'   document that names a type no loaded package declares.
#' - `r8_dispatch_error`: a generic or trait method with no impl for the
#'   value's type, a conversion without a `From` impl, or `r8next_impl()`
#'   without a next impl.
#' - `r8_other_declaration_error`, beside `r8_value_error` or
#'   `r8_dispatch_error`: a value made under another declaration of its type
#'   than the registered one, which [r8update()] converts or refuses.
#' - `r8_compiled_error`: an error that a package's compiled code returned, a
#'   compiled method or the body of a function whose body is [rust()], whose
#'   code is the one that the compiled code returned, with the call of the
#'   generic or the function; its subclass `r8_panic` is a panic of the
#'   compiled code, of the code `panic`.
#' - `r8_file_error`: a damaged file ([r8read_rds()]).
#' - `r8_text_error`: text output given invalid arguments.
#'
#' Every refusal of an argument carries `r8_argument_error`. A refusal of an
#' argument of the wrong kind of object, of the code `not_<kind>` such as
#' `not_r8_table`, carries it after the class of its kind where the kind is not
#' an argument error itself: `r8_type_error` (`not_r8_table`), for one,
#' `r8_declaration_error` (`not_trait`), `r8_dispatch_error`, or
#' `r8_text_error`. `tryCatch(f(), r8_argument_error = h)` handles each of
#' them.
#'
#' Every warning R8 signals is a record of the same fields, of the classes
#' `r8_warning_<code>`, the class of its kind, `r8_warning`, `warning`, and
#' `condition`:
#'
#' - `r8_stale_warning`: a declaration that leaves structs stale, whose parent has
#'   changed since they were declared.
#' - `r8_declaration_warning`: a package whose compiled code was compiled against
#'   another declaration of a type of another package, and may not read it
#'   ([r8register()]).
#'
#' @section Types that other packages use:
#' A package does not change a type that other packages use without coordinating
#' the change with them, with a minimum version of the declaring package in their
#' `DESCRIPTION`: see the section "Changing a type that other packages use" of
#' [new_struct()].
#'
#' @examples
#' r <- Raven(ward = c("ICU", "ICU", "Cardiology"), sbp = c(142, 150, 128))
#' r8summarize(r, calcs(n = n()), by = "ward")
#' try(r8summarize(r, calcs(n = n()), "ward"))
#' try(type_double(0, 1))
#' type_double(min = 0, max = 1)
#'
#' @aliases r8arguments R8-shared-names
"_PACKAGE"
