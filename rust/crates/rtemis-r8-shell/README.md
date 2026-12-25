# rtemis-r8-shell

The r8 shell: a session that runs r8's statements, and the binary `r8`, its prompt.

- `Session::run()` runs a text of statements. The session holds each value that a statement binds, and gives a `Sink` the values and the messages of the text, typed, so that a terminal, a test, and a kernel run the same session.
- `r8` reads statements at a prompt, `r8 session.r8` runs a file, and `r8 < session.r8` runs its standard input. Values go to standard output and messages to standard error.
- A file is read whole before its first statement runs, and the first statement that fails ends it, with the exit status 1.

## License

BSD-3-Clause.
