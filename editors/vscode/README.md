# r8 language support for VS Code

[r8](https://r8.rtemis.org) is a type system for scientific computing, written in Rust. A type states what a value must be: the columns of a table, their units, their limits, and the rules between them. r8 checks data against it, and says exactly what is wrong and what to do.

The r8 language reads, checks, changes, and summarizes tables, at a prompt or in scripts, `.r8` files. This extension brings the language to VS Code:

![A script of r8 as it is typed: the type of each statement appears beside its line, and its result takes the place of the type once the statement runs.](images/types.gif)

The type of each statement stands in light letters beside it before anything runs, and the result takes its place after the run.

- **Errors while a script is written**, with their fixes, for the language and for the columns of the files that a script reads.
- **Warnings** for code that runs and is a mistake, such as `age > age`.
- **The type of each statement**, beside its line, before it runs.
- **The result of each statement**, beside its line, once it has run.
- **Completion and help** for functions, arguments, saved values, columns, and files.
- **One layout** for every script, by the command Format Document.
- **Statements, cells, and files** that run in r8's terminal.
- **The values of the session**, and the columns of its tables, in a tab of their own.
- **Colors in Markdown**, for a block of code after ` ```r8 `, or ` ```{r8} ` as Quarto writes it.
- **CSV, TSV, Parquet, and `.r8d` files as tables**, with a filter and a sort, and a new script that reads them.

## An example

`labs.csv` holds one row for each patient, with the columns `id`, `site`, `crp`, and `age`. This script counts the patients of each site whose CRP is above 10, and gives their mean age:

```
# %% Read
labs = read_table("labs.csv")
cutoff = 10

# %% Summarize
labs |>
  filter(crp > @cutoff) |>
  summarize(
    {
      patients: n(),
      mean_age: mean(age),
    },
    by = site,
  )
```

`# %%` begins a cell, a part of the script that Shift+Enter runs. `@cutoff` is the saved value `cutoff`, and `crp` a column of the table. The second cell prints a raven table, which is r8's table:

```
<raven table> 2 rows × 3 columns
┌───┬───────────┬──────────┬──────────┐
│   │ site      │ patients │ mean_age │
│   │ character │  integer │   double │
├───┼───────────┼──────────┼──────────┤
│ 1 │ east      │        2 │       64 │
│ 2 │ north     │        1 │       61 │
└───┴───────────┴──────────┴──────────┘
```

## Requirements

The extension needs the program `r8`, version 0.8.0 or later, on the `PATH`, or its full path in the setting `r8.path`.

r8 starts in a trusted workspace alone. In any other one, its scripts have no colors.

## Commands

| Command | Key | What it does |
|---|---|---|
| Run Statement or Selection | Cmd+Enter, Ctrl+Enter | runs the selection, or the statement at the cursor or after it |
| Run Cell | Shift+Enter | runs the cell at the cursor, or the whole script where it has no marks |
| Run File | the play button | runs the saved file, by `r8 <file>`, in a terminal that takes the keys |
| Insert Section | Cmd+Option+2, Ctrl+Alt+2 | writes `# ----` with the cursor before the line |
| Insert Cell | Cmd+Option+3, Ctrl+Alt+3 | writes `# %%` for a new cell |
| Insert Pipe | Cmd+Option+M, Ctrl+Alt+M | writes `\|>` |
| Insert Missing-Value Operator | Cmd+Option+Shift+/, Ctrl+Alt+Shift+/ | writes `??`, and `%??%` in an R file, which takes the value after it where the one before is missing |
| Start REPL | | opens r8's terminal, or shows the one that is open |
| Start Language Server, Restart Language Server, Stop Language Server | the buttons of the view | starts or ends the server of this window |
| Show Language Server Log | the log button of the view | opens what the server and the extension wrote |
| Clear Results | | removes the results beside the lines |
| Open Help | Shift+F1 | opens the help of the function at the cursor |
| View Table | | shows the table whose name is at the cursor in a tab |
| Show Charts | | opens the view of charts |
| Previous Chart, Next Chart | the arrows of the view | shows the chart before or after the shown one in the active pane |
| Split Charts Below, Split Charts Right | the split buttons of the view | adds an empty pane and makes it active |
| Move Chart to New Pane Below, Move Chart to New Pane at Right | the arrows of a pane | moves the shown chart to a new pane beside its own |
| Delete Chart | the bin of a pane | takes the shown chart out of its pane, and changes no value and no script |
| Lock Chart, Unlock Chart | the lock of a pane | keeps the pane's chart when another statement draws |
| Close Chart Pane | the cross of a pane | closes the pane with its charts |
| Save Chart | the save button of the view | writes the chart of the active pane as an SVG or a PNG image |

On Windows, a keyboard layout with the key AltGr can type a character by AltGr with 2, 3, or M, such as `²`, `³`, and `µ` of a German one. Where the extension takes that key, remove the binding of `r8.insertSection`, `r8.insertCell`, or `r8.insertPipe` in VS Code's Keyboard Shortcuts.

## Run a script

Statements run in a terminal named "r8", where their names stay for the statements after them. A line that is half typed there is cleared. While another program runs in that terminal, such as `less` after `;`, it reads what is sent.

`:title Cleaning of the labs` in the terminal names it "r8: Cleaning of the labs", and `:save clean.r8` writes the title into the block `metadata` at the top of the file. A block that is sent from the script gives the session its title too, and `:save` writes all of its fields. `:reset` removes every value and starts the session over, without its title.

After a statement or a cell runs, the cursor goes to the next one. After the last one it goes to an empty line at the end of the script, which is added where there is none.

A cell begins at a comment `# %%`, or `# %% Read the data`, and a section at `# Read the data ----`. Both end at the next mark. Over the line of a cell stand the buttons Run Cell, and Run Above, which runs everything before the cell; VS Code's setting `editor.codeLens` hides them.

## A script that must not change unseen

`:hash clean.r8`, typed in r8's terminal, records the file as it is and prints its SHA-256, the number that `shasum -a 256 clean.r8` gives. Run File, `:run clean.r8`, and `r8 clean.r8` then compare the file with its record. Where a statement or a field of `metadata` differs, r8 lists each one, as recorded and as it is, and asks:

- `yes` runs the file and records it as it is.
- `draft` runs the file and removes its record, so that later runs ask nothing.
- `no` runs nothing.

Comments and layout are no difference. Run Statement and Run Cell ask nothing. A notebook, which has no place for the answer, refuses `:run clean.r8` and lists the differences, and `:hash clean.r8` in a cell then records the file. The records are on this computer alone, in a folder that only its user reads.

## The layout of a script

VS Code's commands Format Document and Format Selection lay a script out in r8's one style, which has no settings: each step after `|>` and each entry of braces, `{n: n()}`, has its own line. A call or a list that fits in 80 characters stands on one line, and a longer one takes a line for each part. Values, names, and the text of comments stay as they are. A selection formats the statements that it touches. A script with an error keeps its layout until the error is corrected. In a terminal, `r8 format clean.r8` does the same to a file, and `r8 format --check clean.r8` says whether it would change.

Enter gives the next line the indentation of that layout, after `|>` and within brackets, and a closing bracket that begins its line goes back to the line of the opening one. The setting `editor.formatOnType`, on for r8 alone, turns this off.

## Errors and warnings

An error, underlined in red, stops a script. A warning, in yellow, marks code that runs and is a mistake: a column that is compared with itself, `filter(age > age)`; a value that a list holds more than once, `site in ["A", "A"]`; a condition that no row can match, `filter(age > 65 && age < 18)`; and a branch of an `if` that no row reaches, since an earlier one takes each row that matches it. A statement within a passage of prose has a warning too, since r8 does not run it. Where one edit corrects it, the light bulb offers the edit. In a terminal, `r8 lint clean.r8` prints both, and runs nothing.

## The language server

The language server, `r8 lsp`, reads the scripts as they are written, and gives the colors, the errors, the types, the completions, and the help. The view Language Server in r8's sidebar shows its state: Starting, Running with the version of r8, Stopped, or Failed with the reason. A click on a failed one opens the log.

A server that the user stopped stays so in this window until the user starts it. Without it, Run File, Start REPL, and a run of selected code still work. A server that ends by itself starts again, up to four times in three minutes.

## The types beside the lines

The type of what each statement gives stands beside it before it runs, `table, ? rows × 5 columns` or `double`, in light letters after its last line. The pointer on it shows the columns with their types. The setting `r8.showTypes` turns the types off.

## The results beside the lines

Once a statement has run in r8's terminal, its result stands beside its last line, in place of the type: `table, 3 rows × 6 columns`, `double, 10`, or `failed:` with the error. Messages are counted there, and the pointer on the count shows them.

A result is out of date, and says so, where its statement was edited, or where it read another value than the script gives: one whose statement was edited or ran again, one that was typed in the terminal in place of the script's, or one that a statement further down gave. The pointer on it shows which. An Undo of the edit makes it current again. The results stay in memory alone, and go when the terminal closes.

## The columns of files

A script that reads a table, `labs = read_table("labs.csv")`, is checked against the file's columns: `labs |> filter(crpp > 1)` is an error with a fix where the column is `crp`. r8 reads the names of the columns and their types, from the first 64 KB of a CSV or TSV file, and shows no value of a cell. A file whose content is only online, or that is on another computer (`\\server\labs.csv`), is not read. A network disk that is mounted as a folder is read like any other: where it does not answer, r8 gives up after 10 seconds, and the script is checked without the columns. The setting `r8.readColumns` turns this off.

In a notebook, a cell has the names of the cells above it, with their types and columns, and an error is underlined as in a script. r8 reads the cells from the first to the last, as Run All runs them, so a name that only a cell below binds is an error. After a cell with `:run clean.r8`, a name that no cell binds can come from that file, and is no error.

## The values of the session

The tab r8 in the bar at the left lists the names of the session that runs in r8's terminal, each with its type and its size, or its value where it is a single one. A table opens to its columns with their types, 500 at a time, and the pointer on a column shows its unit and its description where the table states them. The tab shows no cell of a table. The trash icon at a name, and Remove from Session in its menu, remove the name and free the memory of its value, by the statement `remove(labs)` in the terminal, without a question; both are off while a statement runs; an open tab of the table keeps its copy until it is closed. Where several terminals of r8 are open, it follows the one that was in front last.

## The help of the functions

The pointer on the name of a function shows what it does, examples, and its arguments: what each one means, what it takes, and its default. The pointer on the name of an argument in a call shows that argument alone. The pointer on a name of the script shows what the lines of `///` above its statement say of it. The tab r8 lists the functions under "Functions". A click there, a click on the name in the pointer's text, or the command Open Help at the cursor opens the whole help in the view Help at the right of the window, which also states what the function returns and stays open beside the script. `?filter` in r8's terminal opens the same page, and so does a click on the name in the line that `filter` alone prints there. Index, at the foot of a page, lists the forms of a statement and every function, those of a calculation such as `mean()` too.

## Tables

`:view labs` in r8's terminal shows the table `labs` in a tab of the editor, and `:view labs |> filter(age >= 18)` shows what the statement gives without a name for it. A click on a table under Values does the same, and so does the command View Table with the cursor on a name in a script. The tab scrolls through every row and column, and each column's header states its type, its unit, and its missing cells. The arrow keys, Page Up, Page Down, Home, and End move the chosen cell, with Cmd on macOS or Ctrl elsewhere to the end of the table, and Copy copies the cell's whole value. When the name gets another table, the tab shows it. The cells of a sensitive column stay in r8. With the setting `r8.showDistributions`, each header also holds a small plot of the column's distribution, over the whole table also while a filter is on.

The field Filter takes a condition as `filter()` does, such as `age >= 18 && site == "Boston"`, and Enter applies it. The field has the colors of r8's prompt. A list of columns, functions, and names of the session opens under a word: Tab takes the first one, the arrow keys choose another, and Down or Ctrl+Space opens the list without a word. A click on a column's header sorts the rows by it, first ascending, then descending, then in the table's own order, and Shift with the click sorts by several columns. Enter and Shift+Enter on a chosen cell do the same for its column. Each row keeps its number in the table. The table of the session stays as it is: Write into Script writes the statement that gives the rows shown, `labs |> filter(…) |> sort(…)`, after the statement at the cursor of the script, and runs nothing.

## Data files

The editor "r8 Table" shows a data file as such a table, without a script or a terminal. A Parquet or `.r8d` file opens in it. A CSV or TSV file opens as text, and Reopen Editor With… in the menu of its tab, or Open With… in the menu of the explorer, offers r8 Table. This line of `settings.json` lets every CSV file open as a table: `"workbench.editorAssociations": { "*.csv": "r8.table" }`.

The tab shows the types that `read_table()` gives the columns, and it filters and sorts as the tab of a session's table does. New Script opens a script that reads the file, such as `labs = read_table("data/labs.csv")`, followed by the filter and the order of the tab. The script is not saved, and nothing runs. The tab changes no file.

When the file changes on the disk, the tab reads it again and keeps the filter and the order. A sort by a column that the changed file lacks is turned off, and so is a filter that does not fit the file, and the tab says so. A file that r8 cannot read, such as one that another program still writes, leaves the last rows with a note until its next change. The tab shows the saved file, without the changes that another tab holds. r8 reads the whole file into memory, and lets it go when the tab closes.

## Charts

Charts appear in the view Charts at the right of the window, below Help, in the colors of the editor. The two views share the height at first. Each collapses at its title and takes the height that its edge is dragged to, and one opens without closing the other. An editor that keeps that place for itself, such as Cursor, shows them in a tab beside the script. A view that is moved elsewhere in the window stays there, and the command View: Reset View Locations puts it back. The button `</>` of a pane shows the code of its chart, the statement that drew it after those that its values come from, and copies it. The code draws the same chart in a new session, from any folder: it writes the path of each file whole, from `~` for the home folder. The bin of a pane deletes its chart: the pane shows the one before it, or else the next, and the statement draws the deleted one again. A saved chart has a white background.

The view holds several charts at once: the split buttons divide the active pane, down to 200 × 150 pixels for each part, and the border between two panes moves by the pointer or by the arrow keys. A click makes a pane active, and among several panes the active one shows the buttons of its header. The others show theirs under the pointer and at the keyboard's focus, and a closed lock always. A new chart goes to the active pane, or, where that pane is locked, to the unlocked one that was active last. Where every pane is locked, the active one is split. The arrows of a pane move its chart, with its lock, to a new pane: the pane shows the chart before it, and takes the next one, so that the two stand beside each other. A statement of a script that runs again draws in the pane that shows its chart, also in a locked one. So does a statement of a file that `:run` reads, as long as its text and its lines are the same. The charts of a statement typed in the terminal go to the active pane each time.

Each pane keeps its last 30 charts, and all panes together fewer where the data exceed 200 MB. After a reload of the window, the view has one empty pane.

## Notebooks

`r8 kernel install` in a terminal lets VS Code, JupyterLab, and Quarto run notebooks of r8. In VS Code a notebook also needs the extension Jupyter, and "r8" is then in the list of its kernels. The cells of a notebook run in one session of their own, apart from r8's terminal, and Shift+Enter and Ctrl+Enter run a cell. A name that an earlier cell gives has its completions, its help, and its checks in the cells below.

A chart stands under its cell, and so does a table, with a plot of each column in its header after `:distributions on`. The saved notebook holds what its outputs show: the first 20 rows and 20 columns of a table, and the values of the columns that a chart draws. The first chart of a notebook adds about 600 KB, the script that draws the charts in JupyterLab and Quarto. The cells of a sensitive column are in neither. A chart that JupyterLab does not draw, since the notebook is not trusted, says so in its place, and a new run draws it.

**Open viewer** under the cell of a table opens the table in a tab beside the notebook, where it scrolls over all of its rows and is filtered and sorted as in the tab of a script. `:view labs |> filter(age > 60)` in a cell opens a tab too. **New Cell** writes the filter and the order into a new cell. The first tab asks whether r8 can use the notebook's kernel. While a cell runs, the tab waits, and says so. JupyterLab and Notebook 7 have the same viewer after `r8 kernel install`, with the button over the table, and their tabs also answer while a cell runs. In a notebook of Python, `labs.view()` of the package `rtemis.r8` opens the same tab, whose filter is written as `labs.filter()` takes it, without colors and completions; the package installs the viewer of JupyterLab and Notebook with it.

## Settings

| Setting | Default | What it does |
|---|---|---|
| `r8.path` | empty | the full path of the program `r8`; where it is empty, the first `r8` on the `PATH` runs |
| `r8.readColumns` | on | reads the names and the types of the columns of the files that a script names |
| `r8.showTypes` | on | shows the type of what each statement gives beside it before it runs |
| `r8.showResults` | on | shows the result of each statement beside it once it has run |
| `r8.showDistributions` | off | shows a small plot of each column's distribution in the header of a table's tab |
