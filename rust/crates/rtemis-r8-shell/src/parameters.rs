//! The names of the functions in a text that is still being written: `v` in
//! `|v| v > limit`, and `.x`. They are read from the tokens, since only a whole text has
//! a tree.

use rtemis_r8_parser::Token;

/// The functions open at a token, by the tokens read so far.
#[derive(Default)]
pub(crate) struct Parameters {
    /// Each name, and the number of open brackets around its function.
    open: Vec<(String, usize)>,
    brackets: usize,
    /// Whether the last token read was the bar that begins a function, and whether it was
    /// the name after that bar.
    after_bar: bool,
    after_name: bool,
}

impl Parameters {
    /// Reads `token`, which stands after `before`, and gives whether it is the name of a
    /// function's parameter, where the function begins or in its body.
    pub(crate) fn read(&mut self, before: &Token, token: &Token) -> bool {
        let begins = std::mem::take(&mut self.after_bar);
        let is_closing_bar = std::mem::take(&mut self.after_name) && token.is("|");
        match token {
            Token::Name(n) | Token::QuotedName(n) if begins => {
                self.open.push((n.clone(), self.brackets));
                self.after_name = true;
                return true;
            }
            // A name after a dot is a member, and one after `@` a value of the session.
            Token::Name(n) | Token::QuotedName(n) if !before.is(".") && !before.is("@") => {
                return self.names().any(|open| open == n);
            }
            t if ["(", "[", "{"].iter().any(|p| t.is(p)) => self.brackets += 1,
            t if [")", "]", "}"].iter().any(|p| t.is(p)) => {
                self.brackets = self.brackets.saturating_sub(1);
                self.open.retain(|(_, at)| *at <= self.brackets);
            }
            // The body of a function ends with its argument, its line, or its step.
            t if t.is(",") || t.is("|>") || matches!(t, Token::LineEnd) => {
                self.open.retain(|(_, at)| *at < self.brackets);
            }
            t if t.is("|") && !is_closing_bar => self.after_bar = !ends_value(before),
            _ => {}
        }
        false
    }

    /// The names of the functions around the last token read, from the outermost.
    pub(crate) fn names(&self) -> impl DoubleEndedIterator<Item = &str> {
        self.open.iter().map(|(n, _)| &**n)
    }

    /// Whether the next token is the name of a parameter, or the bar after it.
    pub(crate) fn is_naming(&self) -> bool {
        self.after_bar || self.after_name
    }
}

/// Whether a value can end with `token`, after which an operator follows.
pub(crate) fn ends_value(token: &Token) -> bool {
    match token {
        Token::Name(_) | Token::Number(..) | Token::String(_) | Token::QuotedName(_) => true,
        t => [")", "]", "}", ".", "::"].iter().any(|p| t.is(p)),
    }
}
