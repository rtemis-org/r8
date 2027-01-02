//! The C functions of the module of WebAssembly that a page loads.
//!
//! A text enters as its bytes of UTF-8 and their count, and every answer leaves as a
//! document of JSON through the page's `send()`: `r8_run()` sends one for each output as
//! it comes, and the other functions one each. The module runs on one thread, which no
//! message reaches while a function runs.

fn main() {}

#[cfg(target_os = "emscripten")]
mod exports {
    use std::cell::RefCell;

    use rtemis_r8_web::{
        Host, banner_json, describe, files_of_open, files_of_text, restarted, role_styles_json,
        with_host,
    };

    unsafe extern "C" {
        /// Gives the page a document. The page keeps it and calls no function of the module
        /// before `r8_web_send()` returns: such a call gets an error message for an answer.
        fn r8_web_send(text: *const u8, length: usize);

        /// Gives the page `length` bytes of the arrays of a call, which stand at `at` among
        /// the `total` bytes of all, and which the page copies before the function returns.
        fn r8_web_take(bytes: *const u8, length: usize, at: usize, total: usize);

        /// Fills `length` bytes with those from `at` on of the arrays that the page gives a
        /// call, which the page copies before the function returns.
        fn r8_web_give(bytes: *mut u8, length: usize, at: usize);
    }

    thread_local! {
        static HOST: RefCell<Host> = RefCell::default();
    }

    fn send(document: &str) {
        // SAFETY: the pointer and the length are those of a text that lives through the call.
        unsafe { r8_web_send(document.as_ptr(), document.len()) }
    }

    fn take(at: usize, bytes: &[u8], total: usize) {
        // SAFETY: the pointer and the length are those of bytes that live through the call.
        unsafe { r8_web_take(bytes.as_ptr(), bytes.len(), at, total) }
    }

    fn give(at: usize, bytes: &mut [u8]) {
        // SAFETY: the pointer and the length are those of bytes that live through the call,
        // and that nothing else reads.
        unsafe { r8_web_give(bytes.as_mut_ptr(), bytes.len(), at) }
    }

    /// Calls `call` with the host and what takes its documents.
    fn with(call: impl FnOnce(&mut Host, &mut dyn FnMut(String))) {
        HOST.with(|host| with_host(host, &mut |d| send(&d), call));
    }

    /// The text of `length` bytes at `text`, with U+FFFD in place of each byte that is no
    /// UTF-8.
    ///
    /// # Safety
    ///
    /// `text` points to `length` bytes, which nothing changes while the function runs.
    unsafe fn read(text: *const u8, length: usize) -> String {
        let bytes = match length {
            0 => &[],
            // SAFETY: the caller states it.
            _ => unsafe { std::slice::from_raw_parts(text, length) },
        };
        String::from_utf8_lossy(bytes).into_owned()
    }

    /// Runs the statements of the text, and sends what each gives.
    ///
    /// # Safety
    ///
    /// `text` points to `length` bytes.
    #[unsafe(no_mangle)]
    pub unsafe extern "C" fn r8_run(text: *const u8, length: usize) {
        // SAFETY: the caller states it.
        let text = unsafe { read(text, length) };
        with(|h, send| h.run(&text, send));
    }

    /// Runs the statements of a script with values for its arguments, and sends what each gives.
    /// The text holds the script, and then the name and the text of each value, with a NUL
    /// before each of them.
    ///
    /// # Safety
    ///
    /// `text` points to `length` bytes.
    #[unsafe(no_mangle)]
    pub unsafe extern "C" fn r8_run_with_arguments(text: *const u8, length: usize) {
        // SAFETY: the caller states it.
        let text = unsafe { read(text, length) };
        with(|h, send| h.run_with_arguments(&text, send));
    }

    /// Sends the names of the files that a text of statements reads whole, or that the
    /// asked read of `r8_open()` does (`is_open` 1), with a NUL after each.
    ///
    /// # Safety
    ///
    /// `text` points to `length` bytes.
    #[unsafe(no_mangle)]
    pub unsafe extern "C" fn r8_whole_files(text: *const u8, length: usize, is_open: i32) {
        // SAFETY: the caller states it.
        let text = unsafe { read(text, length) };
        let files = match is_open {
            0 => files_of_text(&text),
            _ => files_of_open(&text),
        };
        let ended = files.iter().flat_map(|file| file.chars().chain(['\0']));
        send(&ended.collect::<String>());
    }

    /// Sends `rows` rows from `first_row` and `columns` columns from `first_column` of the
    /// table of the output `output`.
    #[unsafe(no_mangle)]
    pub extern "C" fn r8_page(
        output: usize,
        first_row: usize,
        rows: usize,
        first_column: usize,
        columns: usize,
    ) {
        let rows = first_row..first_row.saturating_add(rows);
        let columns = first_column..first_column.saturating_add(columns);
        with(|h, send| send(h.page(output, rows, columns)));
    }

    /// Sends the lines that r8's prompt prints for the table of the output `output`, in
    /// `width` characters.
    #[unsafe(no_mangle)]
    pub extern "C" fn r8_layout(output: usize, width: usize) {
        with(|h, send| send(h.layout(output, width)));
    }

    /// Sends the answer to a question of the page of a viewer, `{"method": ..., "params": ...}`.
    ///
    /// # Safety
    ///
    /// `question` points to `length` bytes.
    #[unsafe(no_mangle)]
    pub unsafe extern "C" fn r8_viewer(question: *const u8, length: usize) {
        // SAFETY: the caller states it.
        let question = unsafe { read(question, length) };
        with(|h, send| send(h.viewer(&question)));
    }

    /// Lets the table of the output `output` go, whose place on the page is cleared.
    #[unsafe(no_mangle)]
    pub extern "C" fn r8_release(output: usize) {
        with(|h, _| h.release(output));
    }

    /// Removes a name of the session, whose latest value the page could not restore.
    ///
    /// # Safety
    ///
    /// `name` points to `length` bytes.
    #[unsafe(no_mangle)]
    pub unsafe extern "C" fn r8_remove(name: *const u8, length: usize) {
        // SAFETY: the caller states it.
        let name = unsafe { read(name, length) };
        with(|h, _| h.remove(&name));
    }

    /// Sends the end of the statement `statement` of a text, from 0, with which the worker
    /// before this one ended: the user stopped it (`is_stopped` 1), or it ended r8 (0). The
    /// text holds the names, each on a line, whose values the page could not restore.
    ///
    /// # Safety
    ///
    /// `lost` points to `length` bytes.
    #[unsafe(no_mangle)]
    pub unsafe extern "C" fn r8_restarted(
        lost: *const u8,
        length: usize,
        statement: usize,
        is_stopped: i32,
    ) {
        // SAFETY: the caller states it.
        let lost = unsafe { read(lost, length) };
        send(&restarted(&lost, statement, is_stopped != 0));
    }

    /// Sends what r8's prompt shows as it starts.
    #[unsafe(no_mangle)]
    pub extern "C" fn r8_banner() {
        send(&banner_json());
    }

    /// Sends the help of a topic, or of r8 for an empty text.
    ///
    /// # Safety
    ///
    /// `topic` points to `length` bytes.
    #[unsafe(no_mangle)]
    pub unsafe extern "C" fn r8_help(topic: *const u8, length: usize) {
        // SAFETY: the caller states it.
        let topic = unsafe { read(topic, length) };
        with(|h, send| send(h.help(&topic)));
    }

    /// Takes a message of an editor on the page, one of the Language Server Protocol, and
    /// sends each message that answers it.
    ///
    /// # Safety
    ///
    /// `message` points to `length` bytes.
    #[unsafe(no_mangle)]
    pub unsafe extern "C" fn r8_editor(message: *const u8, length: usize) {
        // SAFETY: the caller states it.
        let message = unsafe { read(message, length) };
        with(|h, send| h.editor(&message, send));
    }

    /// Sends the completions of the text at a place, a line from 0 and the UTF-16 units
    /// before it there.
    ///
    /// # Safety
    ///
    /// `text` points to `length` bytes.
    #[unsafe(no_mangle)]
    pub unsafe extern "C" fn r8_complete(
        text: *const u8,
        length: usize,
        line: usize,
        character: usize,
    ) {
        // SAFETY: the caller states it.
        let text = unsafe { read(text, length) };
        with(|h, send| send(h.complete(&text, line, character)));
    }

    /// Sends the function in whose parentheses a place of the text stands, a line from 0
    /// and the UTF-16 units before it there, and its arguments.
    ///
    /// # Safety
    ///
    /// `text` points to `length` bytes.
    #[unsafe(no_mangle)]
    pub unsafe extern "C" fn r8_call_help(
        text: *const u8,
        length: usize,
        line: usize,
        character: usize,
    ) {
        // SAFETY: the caller states it.
        let text = unsafe { read(text, length) };
        with(|h, send| send(h.call_help(&text, line, character)));
    }

    /// Sends whether the text runs as it stands, or goes on in a further line.
    ///
    /// # Safety
    ///
    /// `text` points to `length` bytes.
    #[unsafe(no_mangle)]
    pub unsafe extern "C" fn r8_is_complete(text: *const u8, length: usize) {
        // SAFETY: the caller states it.
        let text = unsafe { read(text, length) };
        with(|h, send| send(h.is_complete(&text)));
    }

    /// Sends the style of each role on a light and on a dark page.
    #[unsafe(no_mangle)]
    pub extern "C" fn r8_role_styles() {
        send(&role_styles_json());
    }

    /// Sends the names of the session, each with its value in a line.
    #[unsafe(no_mangle)]
    pub extern "C" fn r8_values() {
        with(|h, send| send(h.values()));
    }

    /// Sends the levels of each factor of the table that a name holds.
    ///
    /// # Safety
    ///
    /// `name` points to `length` bytes.
    #[unsafe(no_mangle)]
    pub unsafe extern "C" fn r8_levels(name: *const u8, length: usize) {
        // SAFETY: the caller states it.
        let name = unsafe { read(name, length) };
        with(|h, send| send(h.levels(&name)));
    }

    /// Writes the descriptor of a Parquet file, and sends a message where it refuses. The
    /// text holds the path of the file, its name in messages, and the fields of its levels,
    /// each with U+0000 after it.
    ///
    /// # Safety
    ///
    /// `given` points to `length` bytes.
    #[unsafe(no_mangle)]
    pub unsafe extern "C" fn r8_describe(given: *const u8, length: usize) {
        // SAFETY: the caller states it.
        let given = unsafe { read(given, length) };
        let mut parts = given.splitn(3, '\0');
        let mut part = || parts.next().unwrap_or_default();
        let (path, name, fields) = (part(), part(), part());
        if let Some(told) = describe(path, name, fields) {
            send(&told);
        }
    }

    /// Sends `count` columns from `from` of the table that a name holds, without a cell.
    ///
    /// # Safety
    ///
    /// `name` points to `length` bytes.
    #[unsafe(no_mangle)]
    pub unsafe extern "C" fn r8_columns(name: *const u8, length: usize, from: usize, count: usize) {
        // SAFETY: the caller states it.
        let name = unsafe { read(name, length) };
        with(|h, send| send(h.columns(&name, from, count)));
    }
    /// Sends the columns of a file that no read takes, each with the reason.
    ///
    /// # Safety
    ///
    /// `file` points to `length` bytes.
    #[unsafe(no_mangle)]
    pub unsafe extern "C" fn r8_unread_columns(file: *const u8, length: usize) {
        // SAFETY: the caller states it.
        let file = unsafe { read(file, length) };
        with(|h, send| send(h.unread_columns(&file)));
    }

    /// Keeps the table of a file, and sends its number.
    ///
    /// # Safety
    ///
    /// `asked` points to `length` bytes.
    #[unsafe(no_mangle)]
    pub unsafe extern "C" fn r8_open(asked: *const u8, length: usize) {
        // SAFETY: the caller states it.
        let asked = unsafe { read(asked, length) };
        with(|h, send| send(h.open(&asked)));
    }

    /// Keeps the table that a name of the session holds, and sends its number.
    ///
    /// # Safety
    ///
    /// `asked` points to `length` bytes.
    #[unsafe(no_mangle)]
    pub unsafe extern "C" fn r8_table(asked: *const u8, length: usize) {
        // SAFETY: the caller states it.
        let asked = unsafe { read(asked, length) };
        with(|h, send| send(h.table(&asked)));
    }

    /// Sends `count` columns from `from` of the table `table`, without a cell.
    #[unsafe(no_mangle)]
    pub extern "C" fn r8_table_columns(table: usize, from: usize, count: usize) {
        with(|h, send| send(h.table_columns(table, from, count)));
    }

    /// Keeps the rows of the table `table` where a condition is true, and sends their number.
    ///
    /// # Safety
    ///
    /// `asked` points to `length` bytes.
    #[unsafe(no_mangle)]
    pub unsafe extern "C" fn r8_filter(asked: *const u8, length: usize, table: usize) {
        // SAFETY: the caller states it.
        let asked = unsafe { read(asked, length) };
        with(|h, send| send(h.filter(&asked, table)));
    }

    /// Keeps the rows of the table `table` in the order of columns, and sends their number.
    ///
    /// # Safety
    ///
    /// `asked` points to `length` bytes.
    #[unsafe(no_mangle)]
    pub unsafe extern "C" fn r8_sort(asked: *const u8, length: usize, table: usize) {
        // SAFETY: the caller states it.
        let asked = unsafe { read(asked, length) };
        with(|h, send| send(h.sort(&asked, table)));
    }

    /// Sends what each entry of the recipe of a view reads.
    ///
    /// # Safety
    ///
    /// `asked` points to `length` bytes.
    #[unsafe(no_mangle)]
    pub unsafe extern "C" fn r8_recipe_calls(asked: *const u8, length: usize) {
        // SAFETY: the caller states it.
        let asked = unsafe { read(asked, length) };
        with(|h, send| send(h.recipe_calls(&asked)));
    }

    /// Sends a recipe with new names of columns.
    ///
    /// # Safety
    ///
    /// `asked` points to `length` bytes.
    #[unsafe(no_mangle)]
    pub unsafe extern "C" fn r8_rename_recipe(asked: *const u8, length: usize) {
        // SAFETY: the caller states it.
        let asked = unsafe { read(asked, length) };
        with(|h, send| send(h.rename_recipe(&asked)));
    }

    /// Keeps the table `table` after the entries of a recipe, and sends its number.
    ///
    /// # Safety
    ///
    /// `asked` points to `length` bytes.
    #[unsafe(no_mangle)]
    pub unsafe extern "C" fn r8_apply_recipe(asked: *const u8, length: usize, table: usize) {
        // SAFETY: the caller states it.
        let asked = unsafe { read(asked, length) };
        with(|h, send| send(h.apply_recipe(&asked, table)));
    }

    /// Sends the text of a condition in r8.
    ///
    /// # Safety
    ///
    /// `asked` points to `length` bytes.
    #[unsafe(no_mangle)]
    pub unsafe extern "C" fn r8_condition_text(asked: *const u8, length: usize) {
        // SAFETY: the caller states it.
        let asked = unsafe { read(asked, length) };
        with(|h, send| send(h.condition_text(&asked)));
    }

    /// Keeps the table `table` with columns computed from expressions, or of the arrays that
    /// the page gives, and sends its number.
    ///
    /// # Safety
    ///
    /// `asked` points to `length` bytes.
    #[unsafe(no_mangle)]
    pub unsafe extern "C" fn r8_set(asked: *const u8, length: usize, table: usize) {
        // SAFETY: the caller states it.
        let asked = unsafe { read(asked, length) };
        with(|h, send| send(h.set(&asked, table, &mut give)));
    }

    /// Keeps a table of the arrays that the page gives, and sends its number.
    ///
    /// # Safety
    ///
    /// `asked` points to `length` bytes.
    #[unsafe(no_mangle)]
    pub unsafe extern "C" fn r8_table_from_arrays(asked: *const u8, length: usize) {
        // SAFETY: the caller states it.
        let asked = unsafe { read(asked, length) };
        with(|h, send| send(h.table_from_arrays(&asked, &mut give)));
    }

    /// Keeps the table `table` with the columns named alone, and sends its number.
    ///
    /// # Safety
    ///
    /// `asked` points to `length` bytes.
    #[unsafe(no_mangle)]
    pub unsafe extern "C" fn r8_select(asked: *const u8, length: usize, table: usize) {
        // SAFETY: the caller states it.
        let asked = unsafe { read(asked, length) };
        with(|h, send| send(h.select(&asked, table)));
    }

    /// Keeps the table `table` without the columns named, and sends its number.
    ///
    /// # Safety
    ///
    /// `asked` points to `length` bytes.
    #[unsafe(no_mangle)]
    pub unsafe extern "C" fn r8_drop(asked: *const u8, length: usize, table: usize) {
        // SAFETY: the caller states it.
        let asked = unsafe { read(asked, length) };
        with(|h, send| send(h.drop(&asked, table)));
    }

    /// Keeps the table `table` with columns under new names, and sends its number.
    ///
    /// # Safety
    ///
    /// `asked` points to `length` bytes.
    #[unsafe(no_mangle)]
    pub unsafe extern "C" fn r8_rename(asked: *const u8, length: usize, table: usize) {
        // SAFETY: the caller states it.
        let asked = unsafe { read(asked, length) };
        with(|h, send| send(h.rename(&asked, table)));
    }

    /// Keeps the table `table` with other levels of a column, or levels under new names, and
    /// sends its number.
    ///
    /// # Safety
    ///
    /// `asked` points to `length` bytes.
    #[unsafe(no_mangle)]
    pub unsafe extern "C" fn r8_relevel(asked: *const u8, length: usize, table: usize) {
        // SAFETY: the caller states it.
        let asked = unsafe { read(asked, length) };
        with(|h, send| send(h.relevel(&asked, table)));
    }

    /// Keeps the table `table` with cells of the arrays that the page gives, and sends its number.
    ///
    /// # Safety
    ///
    /// `asked` points to `length` bytes.
    #[unsafe(no_mangle)]
    pub unsafe extern "C" fn r8_write_cells(asked: *const u8, length: usize, table: usize) {
        // SAFETY: the caller states it.
        let asked = unsafe { read(asked, length) };
        with(|h, send| send(h.write_cells(&asked, table, &mut give)));
    }

    /// Writes the table `table` with its type to an `.r8d` file, and sends the end of the write.
    ///
    /// # Safety
    ///
    /// `asked` points to `length` bytes.
    #[unsafe(no_mangle)]
    pub unsafe extern "C" fn r8_write(asked: *const u8, length: usize, table: usize) {
        // SAFETY: the caller states it.
        let asked = unsafe { read(asked, length) };
        with(|h, send| send(h.write(&asked, table)));
    }

    /// Writes the cells of the table `table` to a table file, and sends the end of the write.
    ///
    /// # Safety
    ///
    /// `asked` points to `length` bytes.
    #[unsafe(no_mangle)]
    pub unsafe extern "C" fn r8_write_table(asked: *const u8, length: usize, table: usize) {
        // SAFETY: the caller states it.
        let asked = unsafe { read(asked, length) };
        with(|h, send| send(h.write_table(&asked, table)));
    }

    /// Gives a name of the session the table `table`, and sends the line that states it.
    ///
    /// # Safety
    ///
    /// `asked` points to `length` bytes.
    #[unsafe(no_mangle)]
    pub unsafe extern "C" fn r8_bind(asked: *const u8, length: usize, table: usize) {
        // SAFETY: the caller states it.
        let asked = unsafe { read(asked, length) };
        with(|h, send| send(h.bind(&asked, table)));
    }

    /// Keeps the table of an `.r8d` file, and sends its number.
    ///
    /// # Safety
    ///
    /// `asked` points to `length` bytes.
    #[unsafe(no_mangle)]
    pub unsafe extern "C" fn r8_read(asked: *const u8, length: usize) {
        // SAFETY: the caller states it.
        let asked = unsafe { read(asked, length) };
        with(|h, send| send(h.read(&asked)));
    }

    /// Keeps the long form of the table `table`, and sends its number.
    ///
    /// # Safety
    ///
    /// `asked` points to `length` bytes.
    #[unsafe(no_mangle)]
    pub unsafe extern "C" fn r8_unpivot(asked: *const u8, length: usize, table: usize) {
        // SAFETY: the caller states it.
        let asked = unsafe { read(asked, length) };
        with(|h, send| send(h.unpivot(&asked, table)));
    }

    /// Keeps `count` rows from `first` of the table `table`, and sends their number.
    #[unsafe(no_mangle)]
    pub extern "C" fn r8_slice(table: usize, first: usize, count: usize) {
        with(|h, send| send(h.slice(table, first..first.saturating_add(count))));
    }

    /// Keeps the rows of the table `table` and below them those of the table `below`, and sends
    /// their number.
    #[unsafe(no_mangle)]
    pub extern "C" fn r8_bind_rows(table: usize, below: usize) {
        with(|h, send| send(h.bind_rows(table, below)));
    }

    /// Sends the hash of the content of the table `table`, that of its sensitive columns
    /// included where `include` is 1.
    #[unsafe(no_mangle)]
    pub extern "C" fn r8_hash(table: usize, include: usize) {
        with(|h, send| send(h.hash(table, include == 1)));
    }

    /// Keeps the summary of the table `table`, and sends its number.
    ///
    /// # Safety
    ///
    /// `asked` points to `length` bytes.
    #[unsafe(no_mangle)]
    pub unsafe extern "C" fn r8_summarize(asked: *const u8, length: usize, table: usize) {
        // SAFETY: the caller states it.
        let asked = unsafe { read(asked, length) };
        with(|h, send| send(h.summarize(&asked, table)));
    }

    /// Keeps the first of the equal rows of the table `table`, and sends its number.
    ///
    /// # Safety
    ///
    /// `asked` points to `length` bytes.
    #[unsafe(no_mangle)]
    pub unsafe extern "C" fn r8_deduplicate(asked: *const u8, length: usize, table: usize) {
        // SAFETY: the caller states it.
        let asked = unsafe { read(asked, length) };
        with(|h, send| send(h.deduplicate(&asked, table)));
    }

    /// Keeps the rows of the table `table` without a missing cell, and sends its number.
    ///
    /// # Safety
    ///
    /// `asked` points to `length` bytes.
    #[unsafe(no_mangle)]
    pub unsafe extern "C" fn r8_omit_missing(asked: *const u8, length: usize, table: usize) {
        // SAFETY: the caller states it.
        let asked = unsafe { read(asked, length) };
        with(|h, send| send(h.omit_missing(&asked, table)));
    }

    /// Keeps the table `table`, whose columns must have no missing cell, and sends its number.
    ///
    /// # Safety
    ///
    /// `asked` points to `length` bytes.
    #[unsafe(no_mangle)]
    pub unsafe extern "C" fn r8_require_nonmissing(asked: *const u8, length: usize, table: usize) {
        // SAFETY: the caller states it.
        let asked = unsafe { read(asked, length) };
        with(|h, send| send(h.require_nonmissing(&asked, table)));
    }

    /// Keeps the table of the correlations of columns of the table `table`, and sends its number.
    ///
    /// # Safety
    ///
    /// `asked` points to `length` bytes.
    #[unsafe(no_mangle)]
    pub unsafe extern "C" fn r8_pairwise_cor(asked: *const u8, length: usize, table: usize) {
        // SAFETY: the caller states it.
        let asked = unsafe { read(asked, length) };
        with(|h, send| send(h.pairwise_cor(&asked, table)));
    }

    /// Keeps a sample of the rows of the table `table`, and sends its number.
    ///
    /// # Safety
    ///
    /// `asked` points to `length` bytes.
    #[unsafe(no_mangle)]
    pub unsafe extern "C" fn r8_sample(asked: *const u8, length: usize, table: usize) {
        // SAFETY: the caller states it.
        let asked = unsafe { read(asked, length) };
        with(|h, send| send(h.sample(&asked, table)));
    }

    /// Keeps the rows of the table `table` with a lowest or a highest cell, and sends its number.
    ///
    /// # Safety
    ///
    /// `asked` points to `length` bytes.
    #[unsafe(no_mangle)]
    pub unsafe extern "C" fn r8_rows_at_extremes(asked: *const u8, length: usize, table: usize) {
        // SAFETY: the caller states it.
        let asked = unsafe { read(asked, length) };
        with(|h, send| send(h.rows_at_extremes(&asked, table)));
    }

    /// Sends the counts of the cells of columns of the table `table` by bin or level.
    ///
    /// # Safety
    ///
    /// `asked` points to `length` bytes.
    #[unsafe(no_mangle)]
    pub unsafe extern "C" fn r8_distributions(asked: *const u8, length: usize, table: usize) {
        // SAFETY: the caller states it.
        let asked = unsafe { read(asked, length) };
        with(|h, send| send(h.distributions(&asked, table)));
    }

    /// Gives the page the bytes of columns of the table `table`, and sends their places.
    ///
    /// # Safety
    ///
    /// `asked` points to `length` bytes.
    #[unsafe(no_mangle)]
    pub unsafe extern "C" fn r8_arrays(asked: *const u8, length: usize, table: usize) {
        // SAFETY: the caller states it.
        let asked = unsafe { read(asked, length) };
        with(|h, send| send(h.arrays(&asked, table, &mut take)));
    }
}
