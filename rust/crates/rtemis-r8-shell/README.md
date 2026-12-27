# rtemis-r8-shell

The r8 shell: a session that runs r8's statements, and the binary `r8`, its prompt.

- `Session::run()` runs a text of statements. The session holds each value that a statement binds, and gives a `Sink` the values, the lines of the bindings, and the messages of the text. Each is typed and has the place of its statement, so that a terminal, a test, and a kernel run the same session.
- `r8` reads statements at a prompt, `r8 session.r8` runs a file, and `r8 < session.r8` runs its standard input. Values go to standard output and messages to standard error. The prompt prints a line for each name that a statement binds, and the other two print none.
- A file is read whole before its first statement runs, and the first statement that fails ends it, with the exit status 1.
- At the prompt, the arrow keys edit the line and recall the earlier ones, Ctrl-R searches them, a statement left open goes on to the next line, and Ctrl-C clears the line or stops the statement that runs. The lines are kept in memory alone. The text takes its colors as it is typed: strings, numbers, comments, functions, `@name`, a name that the session lacks, and the place of a syntax error. `NO_COLOR` leaves the colors out.
- `:help` lists the functions and the commands of the prompt, and `:help filter` explains one function: its arguments, as the core declares them, and two examples that a test runs. `:help mean` explains a function of a calculation.
- `remove(labs, high)` takes names out of the session and frees the memory of their values, at the prompt, in a script, and in a notebook. Where one of the names holds no value, it removes nothing. A later read of a removed name is an error, which an editor shows before the run.
- `:hash clean.r8` records a script: its text and the SHA-256 of its bytes, in `~/.local/share/r8/scripts`, in `%LOCALAPPDATA%\r8\scripts` on Windows, or in `scripts` of the folder that `R8_DATA_DIR` names. A run of the whole file, by `:run clean.r8` or `r8 clean.r8`, then lists each statement that differs from the record, and asks before it runs: `yes` records the file as it is, `draft` removes its record, and `no` runs nothing. Comments and layout are no difference. A notebook, and a run without a terminal, refuse such a file, the latter with the exit status 2, and `r8 --allow-changed clean.r8` runs it without a question.
- `;` at an empty line goes to the system's shell, whose commands have the terminal, and Backspace at an empty line goes back. `cd` there changes r8's own directory. A file and a pipe take no such line.
- The prompt begins with r8's logo, the versions, and the system, on a terminal of at least 72 characters, and with the text alone on a narrower one. `r8 --quiet` leaves both out.
- A chart, such as `labs |> draw_scatter(age, crp)`, `labs |> draw_histogram(crp, group = site)`, `labs |> draw_density(crp, group = site)`, `labs |> draw_line(visit, crp, group = site)`, `labs |> draw_bar(site)`, `labs |> draw_boxplot(crp, category = site)`, `labs |> draw_violin(crp, category = site)`, `labs |> draw_heatmap(site, visit, crp)`, or `trial |> draw_survival(months, died, group = arm)`, is drawn by VS Code beside the script, and at the prompt of another terminal by the browser that the variable `BROWSER` names, or else the system's own. `chart |> write("crp.html")` writes it as a page, which holds its values and the script that draws them, and requests nothing.
- `r8 kernel install` lets JupyterLab, VS Code, and Quarto start r8 as the kernel of a notebook. The feature `kernel`, on by default, holds it. A table is HTML there, and a chart is drawn under its cell. One output of a notebook holds the script that draws, about 600 KB.
- `Session::highlight()` gives these parts of a text to any host.
- The feature `program`, on by default, holds the binary and its editor, which needs Rust 1.95. The library builds without it, also for WebAssembly.
- `tests/sessions` holds sessions as text, what is typed and what the prompt prints, and a test replays each in a directory with the files of `tests/sessions/files`. `R8_UPDATE_SESSIONS=1 cargo test -p rtemis-r8-shell sessions` writes the new output into them.

## License

BSD-3-Clause.
