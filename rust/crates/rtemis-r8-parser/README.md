# rtemis-r8-parser

The parser of R8's rule text, below the runtime, [`rtemis-r8`](https://crates.io/crates/rtemis-r8), and its procedural macros, [`rtemis-r8-macros`](https://crates.io/crates/rtemis-r8-macros), so that both read one notation of rules. It holds `Operator`, the operators of the rule dialect, which `rtemis-r8` re-exports as `rtemis_r8::ir::Operator`; the bounds of a rule's expression, `MAX_EXPRESSION_DEPTH` and `INTEGER_MIN`; and the rules of names, `is_identifier` for a name that rule text writes bare and `is_column_name` for a column's name.

The crate depends on the standard library alone.

## License

BSD-3-Clause.
