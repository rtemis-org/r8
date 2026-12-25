# rtemis-r8-lang

The grammar of r8's statements, over the parser of R8's expressions, `rtemis-r8-parser`.

- `parse()` reads a text of statements into a `Script`, a tree of the text with the place of each node, or gives the first refusal, a `SyntaxError`: a typed kind and its place.
- A statement is a binding, `cutoff = 10.0`, or a value: an expression, a call, or a pipeline, `labs |> filter(crp >= @cutoff)`. The tree resolves no name.
- `SyntaxError::is_incomplete()` tells a prompt that more text can complete the statement.

## License

BSD-3-Clause.
