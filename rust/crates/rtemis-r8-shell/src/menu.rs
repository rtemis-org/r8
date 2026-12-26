//! The menu of completions, which gives a bracket and a quote that a completion opens its
//! closing half, as the editor gives it to a typed one.

use reedline::{
    ColumnarMenu, Completer, Editor, LineBuffer, Menu, MenuEvent, MenuSettings, Painter,
    Suggestion, UndoBehavior,
};
use rtemis_r8_shell::editing;

/// The columns of the editor's own menu. Its completions end at the cursor, where the
/// editor places the cursor after them, so a closing quote after the cursor is left for
/// [`Menu::replace_in_buffer()`] to remove.
pub struct Completions(pub ColumnarMenu);

impl Menu for Completions {
    fn settings(&self) -> &MenuSettings {
        self.0.settings()
    }

    fn is_active(&self) -> bool {
        self.0.is_active()
    }

    fn set_active(&mut self, active: bool) {
        self.0.set_active(active);
    }

    fn clear_input(&mut self) {
        self.0.clear_input();
    }

    fn on_activate(&mut self) {
        self.0.on_activate();
    }

    fn menu_event(&mut self, event: MenuEvent) {
        self.0.menu_event(event);
    }

    fn can_quick_complete(&self) -> bool {
        self.0.can_quick_complete()
    }

    fn can_partially_complete(
        &mut self,
        values_updated: bool,
        editor: &mut Editor,
        completer: &mut dyn Completer,
    ) -> bool {
        self.0
            .can_partially_complete(values_updated, editor, completer)
    }

    fn update_values(&mut self, editor: &mut Editor, completer: &mut dyn Completer) {
        self.0.update_values(editor, completer);
    }

    fn reset_position(&mut self) {
        self.0.reset_position();
    }

    fn update_working_details(
        &mut self,
        editor: &mut Editor,
        completer: &mut dyn Completer,
        painter: &Painter,
    ) {
        self.0.update_working_details(editor, completer, painter);
    }

    /// Puts the chosen completion in the line. One that ends its string takes the place
    /// of the closing quote after the cursor, and a directory, whose path goes on, keeps
    /// that quote after it. The bracket of a function, and the quote that a directory opens,
    /// take their closing half along where a typed one would, and a bracket that follows
    /// the cursor is the one of the function.
    fn replace_in_buffer(&self, editor: &mut Editor) {
        let is_closed = |editor: &Editor| {
            let line = editor.line_buffer();
            editing::is_closed(line.get_buffer(), line.insertion_point())
        };
        let was_closed = is_closed(editor);
        let line = editor.line_buffer();
        let takes_half = editing::takes_closing_half(line.get_buffer(), line.insertion_point());
        let old = line.get_buffer().to_string();
        self.0.replace_in_buffer(editor);
        let line = editor.line_buffer();
        if line.get_buffer() == old {
            return;
        }
        let (before, after) = line.get_buffer().split_at(line.insertion_point());
        let is_function = before.ends_with('(');
        let is_extra = was_closed && !is_closed(editor) || is_function && after.starts_with('(');
        // The completion opened the string that the cursor stands in.
        let is_in_string = !editing::takes_closing_half(before, before.len());
        let half = match (is_function, is_in_string) {
            _ if !takes_half || is_extra => None,
            (true, _) => Some(')'),
            (false, true) => Some('"'),
            (false, false) => None,
        };
        // Undo goes back to the line before the completion.
        if is_extra {
            editor.edit_buffer(|line| line.delete_right_grapheme(), UndoBehavior::NoOp);
        }
        if let Some(half) = half {
            let add = |line: &mut LineBuffer| {
                line.insert_char(half);
                line.move_left();
            };
            editor.edit_buffer(add, UndoBehavior::NoOp);
        }
    }

    fn menu_required_lines(&self, terminal_columns: u16) -> u16 {
        self.0.menu_required_lines(terminal_columns)
    }

    fn menu_string(&self, available_lines: u16, use_ansi_coloring: bool) -> String {
        self.0.menu_string(available_lines, use_ansi_coloring)
    }

    fn min_rows(&self) -> u16 {
        self.0.min_rows()
    }

    fn get_values(&self) -> &[Suggestion] {
        self.0.get_values()
    }

    fn results_are_provisional(&self) -> bool {
        self.0.results_are_provisional()
    }

    fn is_awaiting_first_answer(&self) -> bool {
        self.0.is_awaiting_first_answer()
    }
}
