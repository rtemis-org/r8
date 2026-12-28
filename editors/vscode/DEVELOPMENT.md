# Development of the extension of r8 for VS Code

## Build

`just install` builds `target/vscode/r8.vsix` and installs it. It needs Node 23.6 or later and VS Code's command `code`.

`icons/r8.svg` is the extension's icon, r8's mark in a circle, from which `rsvg-convert -w 256 -h 256 icons/r8.svg -o icons/r8.png` writes the PNG that VS Code shows. `icons/r8-light.svg` and `icons/r8-dark.svg` are the icon of `.r8` files, the mark of `macos/Icons/r8.svg` in a square, in the colors of a light and a dark theme.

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
12. `table, ? rows × 2 columns` stands after `labs = read_table("labs.csv")`, and after the last line of a pipeline over `labs`; the pointer on it lists the columns. After `cutoff = 10 # a cutoff`, `integer` stands after the comment.
13. In a folder that is not trusted, no terminal opens and nothing is underlined.
14. Show Charts opens the pane at the right, which says that no chart is shown yet.
15. Run Cell in "Read" shows the counts of `labs` after its type beside its line. An edit in that line puts "out of date:" before them, and Undo removes it. With the cursor at the end of a line that `)` ends, the box of that bracket and a selection of the line end before the type. `b = 9` typed in the terminal marks nothing. A statement that fails shows `failed:` in the color of errors, and one that Ctrl-C stops shows `stopped`. Clear Results, and the setting `r8.showResults`, take the results away, and the types come back. After "Developer: Reload Window", Run Cell runs in the terminal that is still open.
16. The tab r8 offers Start REPL where no r8 runs. After "Read" ran, it lists `labs`, which opens to its columns; a statement that adds a column to `labs` adds it there, and the table stays open. The pointer on `b` shows a trash icon at its right, which runs `remove(b)` in the terminal and takes `b` off the list; while a statement of some seconds runs, the icon is gray and Remove from Session in the menu is off. A column has neither. After Developer: Reload Window the names are there again, and after `:quit` the button.
17. The pointer on `read_table` shows its help in the colors of the theme, and "All 14 arguments" opens the whole of it in the pane Help. The pointer on `na_strings` in a call shows that argument alone. The tab r8 lists 14 functions, and a click on one opens its help. Shift+F1 inside the parentheses of a call opens the help of its function. `?read_table` in r8's terminal opens it too, prints nothing, and leaves the cursor in the terminal, and `?fitler` prints its correction there. The foot of the page links the list of all functions, whose links open their pages, and the website.
18. Format Document on `trial.r8` with the error in its last line changes nothing. With `c = 1` there it writes `b = [1, 2]` on one line, and one Undo restores the list. Format Selection on `labs|>filter(a>1)` changes that statement alone.
19. `labs |> filter(age > 65 && age < 18)` is underlined as a warning. After `cutoff = 1`, `labs |> filter(cutoff > cutoff)` is too, and its light bulb writes `cutoff > @cutoff`.
20. In an empty script, Enter after `labs |>` gives two spaces, after the step `filter(a > 1) |>` the same two, and after a last step `sort(a)` none. Enter after `summarize(` indents, and the closing bracket stands under `summarize`.
21. "Run Cell" stands over each line `# %%`, and "Run Above" over all of them but the first, and neither over a section `# Filter ----`. Run Above over "Fit" prints the lines of "Read" alone. The setting `editor.codeLens` hides them, and a folder that is not trusted has none.
22. Without an open terminal, Cmd+Enter three times in a row prints the banner first, then each statement after its own prompt. The same three times while a statement of some seconds runs prints no other character on the screen; Ctrl-C then stops the statement, and the status bar says that the others were not run. After 60 seconds of one statement, the texts that wait go to the terminal, which shows them under the statement as unformatted characters; r8 runs them in order once the statement ends.
23. `:view labs` opens a tab and leaves the cursor in the terminal. Cmd+1 gives the tab the keys: the arrows, Page Down, and Cmd+Down move the chosen cell, and Cmd+C copies it whole. `labs = labs |> filter(a > 1)` puts the new table into the tab, which says so, and `labs = 1` leaves the last one with a note. A click on a table under Values, and View Table in the script's menu, open the same tab. A table of 2,000,000 rows and one of 5,000 columns scroll to their last cell. After Developer: Reload Window the tab is gone, and `:view labs` opens it again.
24. In the tab of `labs`, Shift+Tab goes to the filter, `crp > 30` and Enter leave the rows of the condition with their numbers in the table, and Escape goes back to the cells. Enter on a cell of `crp` sorts by it, and Shift+Enter on one of `site` adds that column. `crpp > 1` shows r8's refusal under the field, whose border is red, and the rows stay. Write into Script writes the statement after the one at the cursor, also where the script is hidden behind the tab, and into a new script where none is open; Cmd+Enter then runs it. A new table of `labs` takes the filter and the order.
25. In a notebook with the kernel r8 and the extension Jupyter, Shift+Enter and Ctrl+Enter with the cursor in a cell run it in the kernel. Cmd+Enter on macOS adds a line, as VS Code does in every notebook, and none of the keys opens a terminal of r8. A cell that reads a name of an earlier cell, and `?filter`, are not underlined, and `labs |> filter(crpp > 1)` in a cell below the one that reads `labs` is. A cell moved above the one that binds its name is underlined, without a run, and moved back it is not. **Open viewer** under a cell that prints `labs` opens its tab beside the notebook, after a question of the extension Jupyter the first time, and `:view labs` in a cell opens it too. New Cell writes the filter and the order below the selected cell. While a cell of some seconds runs, a scroll to rows that the tab does not have shows that it waits, and the rows come after it. In a notebook of Python whose environment holds `rtemis.r8`, `labs.view()` opens the same tab without a filter, a click on a header sorts it, New Cell writes `labs.sort(by="age")`, and no message on the program r8 appears where the computer lacks it.
26. Reopen Editor With… on `labs.csv` offers r8 Table, which shows the file. `crp > 30` in the filter and Enter on a cell of `crp`, then New Script, open a script with `labs = read_table("labs.csv")` and the pipeline, which runs by Shift+Enter. A row added to the file appears in the tab within a second, with the filter and the order. A line with a cell too many leaves the rows with a note, and its correction takes the note away. A file without `crp` turns the filter and the sort off, and says so. A damaged file, when it is opened, shows r8's message and Open as Text. A `.parquet` and a `.r8d` file open as tables. In a folder that is not trusted, the tab asks for trust, and shows the table once it is given. After the tabs are closed, `pgrep -fl table-server` finds nothing.
27. With a chart shown, the split buttons of the view Charts add a pane below and beside it, and are off where a part would be too small. A click makes a pane active, and `labs |> draw_histogram(crp)` draws there. With that pane locked, a chart of another line goes to the other pane, and Cmd+Enter on an edited line draws in the pane that shows its chart, also in a locked one. With every pane locked and no room, the view says that the chart is not drawn. The border moves by the pointer and by the arrow keys, and stops at the least size. The bin deletes the shown chart, after which the pane shows the one before it, and the last one leaves the text of an empty pane without the buttons of a chart. The button `</>` shows `labs = read_table("…")` with the whole path above the statement of the chart, its copy button copies both lines, and they run in a new terminal of r8 in another folder. The two arrows of a pane with several charts move the shown one to a new pane, the pane shows the one before it, and the next chart appears there. Previous, next, and save act on the active pane, and the cross gives its space to its neighbor.
28. In a Markdown file, a block after ` ```r8 ` has the colors of a script, and so has one after ` ```{r8} ` in a `.qmd` file with the extension Quarto. The text after the block has those of Markdown. The preview shows the block without colors.
