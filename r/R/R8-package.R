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
#' @section Runtime:
#' [r8runtime_version()].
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
#'   codec is not registered, and `r8_unknown_type_error`, a document that
#'   names a type no loaded package declares.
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
#' Every warning R8 signals is a record of the same fields, of the classes
#' `r8_warning_<code>`, the class of its kind, `r8_warning`, `warning`, and
#' `condition`:
#'
#' - `r8_stale_warning`: a declaration that leaves structs stale, which extend an
#'   earlier declaration of their parent.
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
#' @keywords internal
"_PACKAGE"
