# R8.io 0.7.0

- `limits(below = , above = )` takes `below` from 0 to 1 and `above` finite and 1 or more, so that a limit reads as a value on its side of the limit; a factor outside these bounds is refused (`value_problems`), and `Limits::new()` of the crate `rtemis-r8-io` refuses it as `limits_factor`.
- A limit of a negative number, such as `<-5`, reads under no factor: the read lists it among the texts that do not read, and the error of the read and the reports of `r8check_file()` and `r8infer()` state the reason.
- `r8read_table()` refuses a Parquet file that holds columns that R8 does not read, a nested group, a repeated field, INT96, TIME, or a raw BYTE_ARRAY, naming the first ten with their forms, the number of the others, and the number of the columns that read (`file_unreadable`, class `r8_file_error`), with the suggestion of the code that reads through arrow every column whose Arrow type has an R8 kind and sets their types with `r8set_types()`; the columns of INT96 and FLOAT16 have one.
- A text that a message quotes writes each control character as R8 writes it, `\t` and `\u{1b}` for the escape that starts an ANSI sequence.
- `r8write_table()` with `overwrite = TRUE` forces each new file's data to the drive before it replaces the file, and then the directory's entry.
- `r8write_table(x, file, ..., overwrite = FALSE)` refuses a file that exists, and with `descriptor = TRUE` a `.r8h` file that exists beside a CSV or TSV file, before it converts or describes the table (`file_exists`, class `r8_file_error`), with the suggestion `overwrite = TRUE in the call replaces them`. Each file is written to a new file in its directory, and the new files then take their places, the cells first, so that a write that fails before the places leaves every file as it was; a file that is not written is `file_not_written`, and a descriptor that does not take its place states that the cells file is written without it. The message and every refusal of a write state each file as the call gave it, `data/visits.csv`. The write writes one message when it ends, with the file, the rows and columns, the format, the size, and the descriptor written: `Wrote 150 rows x 5 columns to visits.csv (csv, 7.07 KiB).`; `verbosity = 0L` writes none.
- `r8read_table()`, `r8check_file()`, `r8infer()`, and `r8set_types()` compute the memory that a read needs before they allocate it: the text of a file from its size, the columns from the rows that its line ends bound, the stored cells of a Parquet file from its metadata, and the vectors and strings of the result. A read that needs more than R8's setting `memory_limit` is refused as `read_memory`, stating the need by part, the limit, and the setting that admits the read; a read that needs more than half of it runs with the message `memory_share`, of the class `r8_cost`, which `verbosity = 0L` silences. Each column is reserved once for its rows, and a reservation that the platform refuses is `read_memory`, naming the part.
- `r8check_file()` and `r8infer()` take `verbosity = 1L`.
- Every message and refusal of a read, and the report of `r8check_file()`, names the file as the call gave it, `Read site_a/labs.csv as a raven`; the name of a descriptor that a message states is its file's name, `by its descriptor labs.csv.r8h`.
- Each function of R8.io with optional parameters takes an empty `...` after its required parameters, and each parameter after it takes its argument by its full name: `r8read_table(file, type = T)`, `r8set_types(x, types = types)`; an argument by position or by a prefix of a name after `...` is refused before any argument is evaluated, with the parameter to use (`call_arguments_unmatched`).
- `r8write_table(x, file, descriptor = TRUE)` writes the table's descriptor, with its type, column types, facts, and rules, the levels of each column of `type_factor_open()`, the zone of each column of `type_posixct_open()`, and a digest of each column's cells: under the key `r8` of a Parquet file, and beside a CSV or TSV file as `<file>.r8h`.
- `r8read_table(file, descriptor = TRUE)` takes a file's descriptor where it has one and reads the value written, `identical()`; it refuses cells that differ from those that the descriptor describes, naming each column (`descriptor_cells`, `descriptor_rows`, `descriptor_columns`), an option of a read of the cells (`descriptor_option`), and another type (`descriptor_type`). `descriptor = FALSE` reads the cells alone, and a path reads a `.r8h` file elsewhere.
- `r8write_table()` states a Parquet key `r8` of 1 MB or more in a message, with the columns whose levels make it large and, beyond 100 MB, that arrow refuses it at its default limit, and a `.r8h` file that stays beside a file written without a descriptor; it takes `verbosity = 1L`.
- A missing code of `na_strings` or `na_strings_in` makes a typed cell of a Parquet file missing where the code reads, by the grammar of the cell's type, as the cell's value: `"-99.0"` matches the integer -99, `".5"` the double 0.5, and `"2020-01-31T10:00:00+01:00"` the instant 09:00 UTC.
- The suggestion of `cells_unread` for the limits of a column keeps the factors that the call gives, `limits = limits(below = 0.5, above = )`.
- A message of R8.io lists names as R8 does: each in backticks, the first five, then the number of the others, `` `a`, `b`, `c`, `d`, `e`, and 3 others ``.
- A `time_zone` that the time zone database does not name is refused with R8's code `zone_unknown`, which names the database's version and suggests the nearest zone, `time_zone = "America/New_York" in the call names the zone nearest to it`.
- A header with a column without a name, or with a name given twice, is refused as `header_unnamed` or `header_repeated`, class `r8_file_error`.
- `r8set_types()` refuses a data frame whose row names are other than 1 to n (`rownames_refused`), as `R8::r8to_raven()` does; `R8::r8to_raven(x, rownames_to = "rowname")` keeps them in a column.
- `r8read_table()` writes one message when it ends: the file, the type of the value, its rows and columns, and the time of a read of 0.2 s or more, followed under `infer_types = "smart"` by what the read decided; `verbosity = 0L` writes none.
- A file whose name ends in no format of R8.io is refused with the function that reads or writes it: `r8read()` or `r8write()` for `.r8d`, `r8read_rds()` or `r8write_rds()` for `.rds`, and `format = "csv"` otherwise (`format_unknown`).
- The error of the cells of a file that do not read describes the file on its line `Received:` by its name, rows, and columns.
- `verbosity` of `r8read_table()` and `r8set_types()` is `type_integer(min = 0L, whole_doubles = TRUE)`: `verbosity = 2` is stored as an integer without a message.
- A declared date-time column reads with the zone of its type: its stated zone, or `""` for `type_posixct()` and `type_posixct_open()`; `r8infer()` and `r8set_types()` keep the zone of a date-time of a table in memory, and the report states the zone of each date-time column that it reads.
- `time_zone` is `NULL` by default: a date-time without an offset, a CSV text or a Parquet TIMESTAMP not adjusted to UTC, reads as a civil date-time, `R8::type_civil_datetime()`, and `time_zone = "X"` reads it as the instant in zone X, refusing a reading that X skips or repeats.
- A date-time with an offset or `Z`, and a Parquet TIMESTAMP adjusted to UTC, reads as an instant whose zone is unset; an inferred column that reads a date-time without an offset under `time_zone` has that zone.
- Without a type, a column that mixes date-times with and without an offset reads as text.
- A column declared `type_civil_datetime()` reads the date-times without an offset; `r8write_table()` writes a civil date-time as `2024-01-31 10:00:00` in CSV and TSV and as a TIMESTAMP not adjusted to UTC in Parquet, and `r8infer()` and `r8set_types()` keep a civil date-time column of a table in memory.
- `r8infer()` and `r8set_types()` read a column of text of a table in memory as a file's column of the same texts: under `infer_types = "strict"`, the first type that every text has, and under `"smart"` with fewer than 10 cells, the same; a column whose cells are all missing stays text, and a Parquet STRING column stays text under `"strict"`. `r8set_types()` names the columns it infers, with their types, at `verbosity = 1L`.
- A declared factor reads with the ordered flag of its type, and `r8infer()` and `r8set_types()` keep the levels and the ordered flag of a factor of a table in memory.
- A column declared `type_factor_open()` reads as a factor of its cells' levels in code-point order, ordered where the type says so.
- A column that reads as a factor of no levels, such as a factor of a table in memory without levels or a column of `type_factor_open()` whose cells are all missing, is refused with `factor_no_levels`.
- The types of the report of `r8infer()` and of `r8check_file()` are those that the reader decides for the cells it read: a double that admits `Inf` or `NaN` where a cell holds one, a factor with its levels and its ordered flag, and a date-time with its zone, within `type_option()` where a cell is missing.
- `r8set_types()`, and `r8read_table()` with a `type_table()`, give a raven that stores the type of each declared column and the unit and the description that its `column()` states; `r8set_types()` keeps the unit and the description of each column of `x`.
- Every error of R8.io is a record with a code, such as `format_unknown`, `cells_unread`, or `file_missing`, the lines `Expected:` and `Received:` for an argument or a value, and suggestions; an argument of one value, such as `limit` or `format`, fails as an argument of R8 fails, `value_problems_argument`, and a file that does not read or write is an error of class `r8_file_error` without them.
- The field `function` of every error of R8.io names the function of the user's call, such as `R8io::read_table`.
- An error of R8 that a function of R8.io raises, such as the refusal of a list where a table is taken, is a record of R8's catalog: its headline ends with its code in brackets, and its first class is `r8_error_<code>`.
- The error of the texts that do not read writes each text of `recode_in` in full, and a column name that R does not parse as a name, a reserved word such as `if` among them, in backticks.
- An error of R8.io names the call that the user wrote, such as `r8read_table(f, type = T)`.
- `r8infer(x)` and `r8set_types(x)` take a value of `type_dyn(R8::Tabular)`, a data frame, an R8 table, or an object of a class that implements `R8::Tabular`; a named list of columns is refused with `do.call(R8::Raven, x)`.
- The error of `r8write_table()` for an object that is no table names `r8to_raven()`.
- R8.io depends on R8 0.7.0: `library(R8.io)` attaches R8, whose `new_table_type()` declares the table types that `r8read_table()` and `r8check_file()` take.
- Without a type, a column of doubles reads `NaN`, `Inf`, `-Inf`, `Infinity`, and `-Infinity`, as texts of a CSV file or as stored values of a Parquet file, as values, which the default type of a raven's column of doubles admits.
- Without a type, a whole number beyond 2^53 without a point, such as `9007199254740993`, is read as text.
- Without a type, a column whose cells are missing but for a quoted `""` or `"NA"` is text, which holds those cells as texts.
- `infer_types = "smart"` gives each column the type that 90% of its sampled cells fit, from 100 rows at each of 100 places through a file; a text without a digit that does not fit is missing and counted, a text with a digit stops the read, and a number with a leading zero, `+`, or beyond 2^53 keeps its column as text.
- `limits` and `limits_in`, with `limits(below = , above = )`, read a limit such as `<0.3` in a column of numbers as its number times a factor.
- `categorical_text_max_levels` and `categorical_integer_max_levels` read an inferred column of few values, of text or of integer codes, as a factor.
- `r8infer(x)` gives the types of a table in memory, with what they rest on, as an `R8io::InferenceReport`; `r8set_types(x, types = types)` converts columns to their types, and `r8set_types(x, infer_types = "smart")` infers and converts in one call.
- A read with `infer_types = "smart"` writes a message of the types and the texts it decided, which `verbosity = 0L` silences.
- `keep_text_in` of `r8read_table()` and `r8set_types()` keeps the original text of each cell that did not read as written, such as `<0.3`, in a column `crp.text` of `crp`.
- A missing code makes a quoted cell missing, as `read.csv()` and readr read it, so a quoted `""` and `"NA"` are missing by default; `na_quoted = FALSE` reads them as texts of a column of text, as `data.table::fread()` does.
- A date-time reads without seconds, `2024-03-10 08:15`, and with the offsets `+01` and `+0100`.
- A declared double reads a whole number where a double holds it exactly, from CSV as from Parquet: `9007199254740993` does not read, and 2^60 does.
- The error of the texts that do not read states the forms of a date and of a date-time.
- The report of `r8check_file()` holds `columns`, each column's type and the basis of the type, and `replaced`, the texts read as missing cells or as other values.
- An installation from source requires rustc 1.89 or later.

# R8.io 0.6.0

- `r8read_table()`, `r8check_file()`, and `r8write_table()` begin with `r8` joined to their first word, as the functions of R8 do.
- `r8read_table()`, `r8check_file()`, and `r8write_table()` read and write Parquet files.
- `time_zone = "UTC"` gives the time zone of date-times without an offset, in CSV and in Parquet; a CSV column of date-times without an offset is read as date-times, where it was read as text.
- `encoding` is `NULL` by default, which is UTF-8, and is an argument of CSV and TSV files alone.

# R8.io 0.5.0

- `r8_read_table()` reads a CSV or TSV file as a value of a table type, or as a raven.
- `r8_check_file()` reports every cell of a file that does not read as its type, and every row that does not satisfy its rules.
- `r8_write_table()` writes a table, which reads back as it was.
