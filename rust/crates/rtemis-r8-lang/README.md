# rtemis-r8-lang

The grammar of r8's statements, over the parser of R8's expressions, `rtemis-r8-parser`.

- `parse()` reads a text of statements into a `Script`, a tree of the text with the place of each node, or gives the first refusal, a `SyntaxError`: a typed kind and its place.
- `SyntaxError::record()` words a refusal for a host: the sentence, the line with a mark under the place, and the corrected line where one edit corrects it.
- A statement is a binding, `cutoff = 10.0`, a value, or, first in a text, `namespace trial`. A value is an expression, a call, a list, a record, `{n: n()}`, a rule, `rule { age >= 18 }`, `nothing`, or a pipeline, `labs |> filter(crp >= @cutoff)`. In an argument of a call, an entry of a record can be a calculation without a name, `summarize({n(), mean(crp)})`. A pipeline is also an argument of a call, by position or by name, `join(sites |> filter(beds > 100), by = "site")`; an item of a list and an entry of a record are none. The tree resolves no name.
- `SyntaxError::is_incomplete()` tells a prompt that more text can complete the statement.
- `statements()` gives an editor the place of each statement of a text, with the refusal of each, so that an error in one leaves the others whole; `sections()` gives the parts that a heading, `# Read the data ----`, or a cell, `# %% high`, begins.

## License

BSD-3-Clause.
