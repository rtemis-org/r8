# r8 for VS Code

Errors with their fixes, completion, help, colors, and the outline for r8's scripts, `.r8` files, commands that run their statements in a terminal, and a pane for their charts.

The extension needs the program `r8` on the `PATH`, or its full path in the setting `r8.path`.

| Command | Key | What it does |
|---|---|---|
| Run Statement or Selection | Cmd+Enter, Ctrl+Enter | runs the selection, or the statement at the cursor or after it |
| Run Cell | Shift+Enter | runs the cell at the cursor, or the whole script where it has no marks |
| Run File | the play button | runs the saved file, by `r8 <file>` |
| Start REPL | | opens r8's terminal, or shows the one that is open |
| Show Charts | | opens the pane of charts |
| Previous Chart, Next Chart | the arrows of the pane | shows the chart before or after the shown one |
| Save Chart | the save button of the pane | writes the shown chart as an SVG or a PNG image |

After a statement or a cell runs, the cursor goes to the next one. After the last one it goes to an empty line at the end of the script, which is added where there is none.

A cell begins at a comment `# %%`, or `# %% Read the data`, and a section at `# Read the data ----`. Both end at the next mark.

Statements run in a terminal named "r8", where their names stay for the statements after them. A line that is half typed there is cleared. While another program runs in that terminal, such as `less` after `;`, it reads what is sent.

The type of what each statement gives stands beside it before it runs, `table, 5 columns` or `double`, and in a pipeline of several lines beside each line. The pointer on it shows the columns with their types. VS Code's setting `editor.inlayHints.enabled` turns the types off.

A script that reads a table, `labs = read_table("labs.csv")`, is checked against the file's columns: `labs |> filter(crpp > 1)` is an error with a fix where the column is `crp`. r8 reads the names of the columns and their types, from the first 64 KB of a CSV or TSV file, and shows no value of a cell. A file whose content is only online, or that is on another computer (`\\server\labs.csv`), is not read. A network disk that is mounted as a folder is read like any other: where it does not answer, r8 gives up after 10 seconds, and the script is checked without the columns. The setting `r8.readColumns` turns this off.

In a workspace without trust, r8 does not start, and its scripts have no colors.

Charts appear in a pane at the right of the window, in the colors of the editor. An editor that keeps that place for itself, such as Cursor, shows them in a tab beside the script. The pane keeps the last 30 charts of the window, or fewer where their data exceed 200 MB. A saved chart has a white background.

## Build

`just install` builds `target/vscode/r8.vsix` and installs it. It needs Node 23.6 or later and VS Code's command `code`.

`icons/` holds the hexagon of `r/man/figures/logo.svg` as the extension's icon, and the mark of `macos/Icons/r8.svg` in a square as the icon of `.r8` files, in the colors of a light and a dark theme.

## Trial by hand

After a change, in a trusted folder with a file `labs.csv` and this script, `trial.r8`:

```
# %% Read
labs = read_table("labs.csv")

# %% Fit
b = [
  1, 2
]
c = $
```

1. `$` is underlined, and its message names it. The outline shows "Read" with `labs`, and "Fit" with `b`.
2. Shift+Enter in "Read" opens the terminal and prints the line of `labs`; the cursor goes to "Fit".
3. Cmd+Enter in the list prints the line of `b`; the cursor goes to `c`.
4. In the terminal, type `;`. Cmd+Enter on `labs` prints its line at `r8>`, not at `shell>`.
5. A selected line `:quit` is refused, and the terminal stays.
6. Run File prints the error of `c` and keeps its output.
7. Cmd+Enter on `c = 1` in the last line, without a line after it, adds an empty line and puts the cursor there. A second Cmd+Enter adds none, and one Undo removes it.
8. Start REPL shows the open terminal with the cursor in it, and opens a new one after `:quit`.
9. After `c = 1`, `lab` offers `labs`, the pointer on `filter` in `labs |> filter(a > 1)` shows its help, and `lab |> filter(a > 1)` is underlined with a fix.
10. After `labs = read_table("labs.csv")`, `labs |> filter(` offers the file's columns with their types, and a column that the file does not have is underlined. A column added to the file is offered after the next edit. With `r8.readColumns` off, neither happens. `read_table("` offers the files of the folder.
11. The explorer shows r8's mark beside `trial.r8`, in a light and in a dark theme, where the theme of file icons has none of its own for `.r8`.
12. `table, 2 columns` stands after `labs = read_table("labs.csv")`, and after each line of a pipeline over `labs`; the pointer on it lists the columns. After `cutoff = 10 # a cutoff`, `integer` stands before the comment.
13. In a folder that is not trusted, no terminal opens and nothing is underlined.
14. Show Charts opens the pane at the right, which says that no chart is shown yet.
