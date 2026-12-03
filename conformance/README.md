# Conformance corpus

Language-neutral test cases that every R8 host runs: the R package, `rtemis-r8`'s own tests, and the Python and web bindings. A host passes when it produces exactly the expected result for every case of every operation it implements. Behavior that only one host has, such as the conversion of an R integer for `type_double()` at construction, is tested in that host's own suite.

## Files

- `corpus.schema.json`: the JSON Schema (draft 2020-12) of a suite file. A runner validates each file against it before running the cases.
- `<area>/<suite>.json`: one suite per file, grouped by area (`declare/`, `decode/`, `canonical/`, `hash/`, `dispatch/`, `refine/`, `update/`, `filter/`, `check/`, `call/`, `summarize/`, `message/`, `plan/`, `read/`, `text/`, and `name/`).
- `tools/reference-canonical.mjs`: an independent JavaScript implementation of the canonical form and the content hash, written from the specification in `rust/crates/rtemis-r8/src/canonical.rs`, which writes the expected results of the `canonical` and `hash` cases (`node conformance/tools/reference-canonical.mjs <suite>...`).

A suite's `ir` is in canonical form, as `IrDocument::to_json()` writes it, compared as RFC 8785 text: the declaration hash reads that form. `R8_UPDATE_CORPUS=1 cargo test -p rtemis-r8 --all-features --test conformance`, run in `rust/`, rewrites it.

## Suite

```json
{
  "$corpus": 1,
  "description": "What the suite covers.",
  "ir": { "$ir": 1, "namespace": "ns", "types": [] },
  "cases": [ { "id": "duplicate-field", "op": "declare", "input": {}, "expect": {} } ]
}
```

- `$corpus`: the format version, 1.
- `ir`: an IR document, or an array of IR documents, one per namespace, in which the value operations look up types; a suite of `declare` cases omits it.
- `cases`: each with a unique kebab-case `id`, an optional `description`, an `op`, an `input`, and an `expect`.

## Operations

| `op` | `input` | `type` | `expect` |
|---|---|---|---|
| `declare` | an IR document | none | `{"errors": [...]}`, or `{"parse_error": true}` when the document does not read |
| `decode` | a value's JSON document | the qualified type | `{"valid": true}`, or `{"errors": [...]}` |
| `canonical` | a value's JSON document | the qualified type | `{"json": "<exact text>"}`: the RFC 8785 canonical form, compared byte for byte |
| `hash` | a value's JSON document | the qualified type | `{"hash": "sha256:<hex>"}`; `options.hash_key` selects HMAC |
| `dispatch` | the types of a call's dispatched arguments, in order: a qualified type name, `{"classes": [...]}` for an object of a host class, `{"base": {"storage": ..., "dims": ...}}` for an object without a class, its storage as the host's implicit class names it and the number of elements of its `dim`, or `null` for a value no type names | the qualified trait | `{"impl": [...]}`, the dispatched positions of the providing impl (a qualified type, a class, a base kind such as `vector of double` or `matrix`, or `any`); `{"default": true}` when no impl applies; `{"ambiguous": [[...], [...]]}`, the two most specific applicable impls; `{"stale": "ns::T"}` for a stale argument type |
| `refine` | the IR document of the registered declarations; the suite's `ir` holds the compiled ones | the qualified type | `{"refines": true}`, or `{"differences": [{"code": "...", "type": "ns::T"}]}`, compared as a multiset |
| `update` | the IR document of the registered declarations; the suite's `ir` holds those that a value was made under, which the runner writes as a declaration record (`R8D`) and reads back, checking that the declarations read hash to the declaration hash and that a record of another hash is refused | the qualified type | `{"same": true}`, or `{"changes": [{"code": "...", "type": "ns::T", "effect": "..."}]}`, compared as a multiset; the effect on the value is `none`, `form`, or `meaning` |
| `filter` | a table value's JSON document; `options.rule` holds the condition | the qualified type of a table | `{"rows": [...]}`, the rows where the condition is true, from 0 and in order; `{"errors": [...]}` for a condition that does not fit the columns, with paths into the condition; or `{"row_error": {"row": ..., "count": ...}}`, the first row in which the condition has no value and the number of such rows |
| `check` | a table's JSON document; `options.rules` holds rules, and without them the table is held against the type | the qualified type of a table | `{"rows": n, "lines": [...]}`: for each column of the type, each column that it does not admit, and each rule, the number of rows `checked`, `failed`, `missing`, and `errors`, and its `problems`, each with its `code` and, for one of a row, its `row` from 0 |
| `calc` | a table value's JSON document; `options.columns` maps names to expressions, and `options.by` lists key columns | the qualified type of a table | `{"columns": {...}}`, each column's `kind` (`logical`, `integer`, `double`, `character`, `date`, `posixct`), `unit`, and `cells`, with `null` for a missing cell, and, with keys, `first`, the first row of each group, from 0; an aggregate in an expression is over the row's group; `{"errors": [...]}` with paths into the expression; `{"row_error": {"column": ..., "row": ..., "count": ...}}`; or `{"key_error": "..."}` |
| `summarize` | as `calc` | the qualified type of a table | as `calc`, with one cell for each group, in the order of the keys, or one without keys |
| `map` | as `calc`, with `options.f` an expression that reads `col()` and `options.columns` the columns it maps | the qualified type of a table | as `summarize`, with a column for each column mapped |
| `message` | a message of a long map: `phase` (`start` or `end`), the `label` of its function, the `host`'s language, the `timestamp` and `caller` of its line, `size` (`columns`, `groups`, `items`, `calls`), `place` (`path`, `rust` for a table's map or `host` for a list's, and the `bodies` of its functions, each `in_rust` or not), and, for `end`, `wall`, `cpu`, and `threads` | none | `{"text": "...", "line": "...", "engine": "..."}`: the message's text and line, compared exactly, and the engine, `rust`, `r`, or `rust+r` |
| `plan` | a table value's JSON document, with `options` as for `summarize`, or `options.f` and `options.columns` as for `map`, and `summary` (default `true`), `function` (default `R8::map`), `label`, `threads` (default 1), and `in_rust`, the functions whose bodies a package registered in compiled code; or, with `options.typed`, the items of a list, mapped by that typed function | the qualified type of a table, or none for a list | `{"plan": {...}, "headline": "...", "mermaid": "..."}`: the plan record, its headline, and its Mermaid flowchart, compared exactly; or `{"key_error": "..."}`, or `{"errors": [...]}` with paths into an expression |
| `read` | `{"text": "..."}`, a delimited text whose first line is the header; `options` holds `infer_types` (`strict`, `smart`, or `none`, default `strict`), `columns` (declared kinds by name: `logical`, `integer`, `double`, `character`, `date`, `posixct`, or `{"factor": [levels]}`), `na_strings` (default `["", "NA"]`), `na_strings_in`, `recode_in` (by column, values by their texts), `limits` and `limits_in` (`{"below": ..., "above": ...}`), `categorical_text_max_levels`, `categorical_integer_max_levels`, `time_zone` (default `UTC`), `delimiter` (default `,`), `na_quoted` (default `true`: a missing code makes a quoted cell missing), and `keep_text_in` (the columns whose original texts are kept) | none | `{"columns": {...}}`, each column's `kind` (as for `calc`, or `factor` with its `levels`) and `cells`: numbers, texts, booleans, dates as `2026-01-31`, date-times as RFC 3339 in UTC with `Z`, the labels of a factor, and `null` for a missing cell; with `unread`, the texts that do not read (column, text, cells, first row from 0), `replaced`, the texts read as missing cells or as values (column, text, value as its text or `null`, cells, first row, and why: `missing code`, `missing by smart`, `limit`, or `recoded`), `decided`, the kinds of `smart` (column, kind, and `again`), each compared as a multiset where given, and `texts`, by column, the original text of each cell that did not read as written and `null` for one that did, compared exactly where given; `{"malformed": {"line": n}}`; or `{"refused": "..."}`, the message of an argument that does not apply, without its final period, compared exactly |
| `text` | an expression of a rule or a computed column, as the IR holds it | none | `{"text": "..."}`: its text in the syntax of rules, compared exactly; binary operators between spaces, numbers in their shortest exact form without an integer suffix, vectors as `c(...)`, and a name of a field or a column that is not an identifier in backticks, with a backslash before each backtick and backslash inside them; a host that reads the syntax of rules reads the text back to the same expression |
| `clean_names` | `{"names": [...]}`, the names of a table's columns, and `like`, the columns of another table whose names the cleaning takes, each `{"name": ..., "source_name": ...}`; `options.style` is `snake`, `camel`, `pascal`, `upper_snake`, `sentence`, or `title` | none | `{"names": [...]}`: the clean names, in column order, compared exactly |

An error is `{"code": "...", "path": "...", "rule": "..."}`: the stable code, a JSON Pointer into `input`, and, for a rule violation, the rule ID, or `"rule_index"`, the rule's 0-based position among its scope's rules, for a rule without an ID. Messages are not compared. A host reports every error, and a runner compares the reported and expected lists as multisets, after sorting both by path, then code, then rule; an empty list means the input passes.

A host that does not implement an operation yet skips its cases and reports the number skipped. Operations are added to the table only; a new `op` does not change the meaning of an existing case.
