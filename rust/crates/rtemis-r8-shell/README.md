# rtemis-r8-shell

The r8 shell: a session that runs r8's statements, and the binary `r8`, its prompt.

- `Session::run()` runs a text of statements. The session holds each value that a statement binds, and gives a `Sink` the values, the lines of the bindings, and the messages of the text, typed and each with the place of its statement, so that a terminal, a test, and a kernel run the same session.
- `r8` reads statements at a prompt, `r8 session.r8` runs a file, and `r8 < session.r8` runs its standard input. Values go to standard output and messages to standard error. The prompt prints a line for each name that a statement binds, and the other two print none.
- A file is read whole before its first statement runs, and the first statement that fails ends it, with the exit status 1.

## License

BSD-3-Clause.
