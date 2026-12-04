# R8.io 0.7.0

- `r8read_table()` writes one message when it ends: the file, the type of the value, its rows and columns, and the time of a read of 0.2 s or more, followed under `infer_types = "smart"` by what the read decided; `verbosity = 0L` writes none.
- The error of the cells of a file that do not read describes the file on its line `Received:` by its name, rows, and columns.
- `verbosity` of `r8read_table()` and `r8set_types()` is `type_integer(min = 0L, whole_doubles = TRUE)`: `verbosity = 2` is stored as an integer without a message.
- A declared date-time column reads with the zone of its type: its stated zone, or `""` for `type_posixct()` and `type_posixct_open()`; the report states the zone of each date-time column that it reads.
- A column declared `type_factor_open()` reads as a factor of its cells' levels in code-point order, ordered where the type says so.
- Every error of R8.io is a record with a code, such as `format_unknown`, `cells_unread`, or `file_missing`, the lines `Expected:` and `Received:` for an argument or a value, and suggestions; an argument of one value, such as `limit` or `format`, fails as an argument of R8 fails, `value_problems_argument`, and a file that does not read or write is an error of class `r8_file_error` without them.
- The field `function` of every error of R8.io names the function of the user's call, such as `R8io::read_table`.
- An error of R8 that a function of R8.io raises, such as the refusal of a list where a table is taken, is a record of R8's catalog: its headline ends with its code in brackets, and its first class is `r8_error_<code>`.
- The error of the texts that do not read writes each text of `recode_in` in full, and a column name that R does not parse as a name, a reserved word such as `if` among them, in backticks.
- An error of R8.io names the call that the user wrote, such as `r8read_table(f, T)`.
- `r8infer(x)` and `r8set_types(x)` take a value of `type_dyn(R8::Tabular)`, a data frame, an R8 table, or an object of a class that implements `R8::Tabular`; a named list of columns is refused with `do.call(R8::Raven, x)`.
- The error of `r8write_table()` for an object that is no table names `r8to_raven()`.
- R8.io depends on R8 0.7.0: `library(R8.io)` attaches R8, whose `new_table_type()` declares the table types that `r8read_table()` and `r8check_file()` take.
- Without a type, a column of doubles is finite: `Inf`, `-Inf`, and `NaN`, as texts of a CSV file or as stored values of a Parquet file, keep the column one of doubles and do not read, and the error names the declared type that reads them, `type_double(infinite = TRUE, nan = TRUE)`.
- Without a type, a whole number beyond 2^53 without a point, such as `9007199254740993`, is read as text.
- Without a type, a column whose cells are missing but for a quoted `""` or `"NA"` is text, which holds those cells as texts.
- `infer_types = "smart"` gives each column the type that 90% of its sampled cells fit, from 100 rows at each of 100 places through a file; a text without a digit that does not fit is missing and counted, a text with a digit stops the read, and a number with a leading zero, `+`, or beyond 2^53 keeps its column as text.
- `limits` and `limits_in`, with `limits(below, above)`, read a limit such as `<0.3` in a column of numbers as its number times a factor.
- `categorical_text_max_levels` and `categorical_integer_max_levels` read an inferred column of few values, of text or of integer codes, as a factor.
- `r8infer(x)` gives the types of a table in memory, with what they rest on, as an `R8io::InferenceReport`; `r8set_types(x, types)` converts columns to their types, and `r8set_types(x, infer_types = "smart")` infers and converts in one call.
- A read with `infer_types = "smart"` writes a message of the types and the texts it decided, which `verbosity = 0L` silences.
- `keep_text_in` of `r8read_table()` and `r8set_types()` keeps the original text of each cell that did not read as written, such as `<0.3`, in a column `crp.text` of `crp`.
- A missing code makes a quoted cell missing, as `read.csv()` and readr read it, so a quoted `""` and `"NA"` are missing by default; `na_quoted = FALSE` reads them as texts of a column of text, as `data.table::fread()` does.
- A date-time reads without seconds, `2024-03-10 08:15`, and with the offsets `+01` and `+0100`.
- A declared double reads a whole number where a double holds it exactly, from CSV as from Parquet: `9007199254740993` does not read, and 2^60 does.
- The error of the texts that do not read states the forms of a date and of a date-time.
- The report of `r8check_file()` holds `columns`, each column's type and the basis of the type, and `replaced`, the texts read as missing cells or as other values.

# R8.io 0.6.0

- `r8read_table()`, `r8check_file()`, and `r8write_table()` begin with `r8` joined to their first word, as the functions of R8 do.
- `r8read_table()`, `r8check_file()`, and `r8write_table()` read and write Parquet files.
- `time_zone = "UTC"` gives the time zone of date-times without an offset, in CSV and in Parquet; a CSV column of date-times without an offset is read as date-times, where it was read as text.
- `encoding` is `NULL` by default, which is UTF-8, and is an argument of CSV and TSV files alone.

# R8.io 0.5.0

- `r8_read_table()` reads a CSV or TSV file as a value of a table type, or as a raven.
- `r8_check_file()` reports every cell of a file that does not read as its type, and every row that does not satisfy its rules.
- `r8_write_table()` writes a table, which reads back as it was.
