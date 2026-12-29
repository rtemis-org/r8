//! The colors of a text, as the semantic tokens of the protocol.

use crate::{Highlight, highlight_tokens};
use gen_lsp_types::{
    SemanticToken, SemanticTokenModifiers, SemanticTokenTypes, SemanticTokensLegend,
};

use super::document::Document;

/// The kinds of the tokens, by their place in the legend, which the editor's theme colors.
const KINDS: [SemanticTokenTypes; 8] = [
    SemanticTokenTypes::Comment,
    SemanticTokenTypes::Function,
    SemanticTokenTypes::Keyword,
    SemanticTokenTypes::Number,
    SemanticTokenTypes::String,
    SemanticTokenTypes::Variable,
    SemanticTokenTypes::Parameter,
    SemanticTokenTypes::Type,
];

/// The kind of `part`, and whether it is read-only, the one modifier; `None` for a part
/// that takes no color, such as an operator or a name, and for prose, whose Markdown the
/// grammar of the editor colors.
fn kind(part: Highlight) -> Option<(SemanticTokenTypes, bool)> {
    use SemanticTokenTypes as T;
    match part {
        Highlight::Comment => Some((T::Comment, false)),
        Highlight::Function => Some((T::Function, false)),
        Highlight::Word => Some((T::Keyword, false)),
        Highlight::Number => Some((T::Number, false)),
        Highlight::String => Some((T::String, false)),
        Highlight::SessionValue => Some((T::Variable, false)),
        Highlight::Parameter | Highlight::Argument => Some((T::Parameter, false)),
        Highlight::Type => Some((T::Type, false)),
        Highlight::Constant => Some((T::Variable, true)),
        _ => None,
    }
}

/// What the numbers of a token name.
pub fn legend() -> SemanticTokensLegend {
    SemanticTokensLegend {
        token_types: KINDS.iter().map(ToString::to_string).collect(),
        token_modifiers: vec![SemanticTokenModifiers::Readonly.to_string()],
    }
}

/// The tokens of `document`, in order, each on one line and placed after the one
/// before. Each statement is read alone, so that an error in one leaves the colors of
/// the others.
pub fn colors(document: &Document) -> Vec<SemanticToken> {
    let mut found = Vec::new();
    let mut last = (0, 0);
    let mut start = 0;
    for text in document.pieces() {
        for (part, text) in highlight_tokens(text) {
            let place = start;
            start += text.len();
            let Some((kind, is_constant)) = kind(part) else {
                continue;
            };
            let mut at = place;
            // A run of comments has several lines.
            for line in text.split_inclusive('\n') {
                let (from, shown) = (at, line.trim_end());
                at += line.len();
                if shown.is_empty() {
                    continue;
                }
                let from = document.position(from);
                let is_same_line = from.line == last.0;
                found.push(SemanticToken {
                    delta_line: from.line - last.0,
                    delta_start: from.character - if is_same_line { last.1 } else { 0 },
                    length: shown.encode_utf16().count() as u32,
                    token_type: KINDS.iter().position(|k| *k == kind).unwrap_or(0) as u32,
                    token_modifiers_bitset: u32::from(is_constant),
                });
                last = (from.line, from.character);
            }
        }
    }
    found
}
