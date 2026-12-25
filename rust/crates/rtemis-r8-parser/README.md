# rtemis-r8-parser

The parser of R8's rule text, below the runtime, [`rtemis-r8`](https://crates.io/crates/rtemis-r8), and its procedural macros, [`rtemis-r8-macros`](https://crates.io/crates/rtemis-r8-macros), so that both read one notation of rules.

- `parse()` reads a rule text, such as `lo <= hi`, into a `ParsedExpr`, each node with its place in the text (`SourceSpan`), or gives the first refusal, a `ParseError`: a typed kind, its place, and, for an unexpected token, what the grammar takes. `rtemis-r8` words the refusal.
- `Tokens` is a cursor over the tokens of a text, from which a grammar of statements and declarations reads its own tokens and each expression, by `Tokens::expression()`.
- `Operator` is the operators of the rule dialect, which `rtemis-r8` re-exports as `rtemis_r8::ir::Operator`; `r8_spelling()` gives the spelling of each in the text, and `is_r8_parentheses_required()` the parentheses that an operand takes.
- `MAX_EXPRESSION_DEPTH` and `INTEGER_MIN` are the bounds of an expression.
- `check_name()`, `is_identifier()`, and `is_column_name()` are the rules of names: a declared name, a name that rule text writes bare, and a column's name.

The crate depends on the standard library alone.

## License

BSD-3-Clause.
