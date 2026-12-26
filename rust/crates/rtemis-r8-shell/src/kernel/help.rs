//! What a front end asks while the user writes a cell: how a text goes on, what a name is,
//! and whether the cell is whole. No statement runs for it.
//!
//! A place counts characters from the start of the cell, from 0, as the protocol's version
//! 5.3 does.

use std::ops::Range;

use rtemis_r8_lang::SourceSpan;
use rtemis_r8_shell::{Command, Session};
use serde_json::{Value as Json, json};

/// The columns of a table that its description lists.
const LISTED: usize = 30;

/// `(session, kind, content) -> reply`: the reply to a request that asks about a text;
/// `None` for every other kind.
pub fn answer(session: &Session, kind: &str, content: &Json) -> Option<Json> {
    let code = content["code"].as_str().unwrap_or_default();
    let place = content["cursor_pos"].as_u64().map(|p| p as usize);
    let at = code.char_indices().nth(place.unwrap_or(usize::MAX));
    let at = at.map_or(code.len(), |(at, _)| at);
    Some(match kind {
        "complete_request" => {
            let found = session.completions(code, at);
            let part = |at: SourceSpan| at.start as usize..at.end as usize;
            // The front end puts the cursor after a completion, and closes the bracket that
            // the user types there.
            let texts = found.iter().map(|c| {
                let text = c.text.strip_suffix('(').unwrap_or(&c.text);
                (part(c.at), text)
            });
            let texts: Vec<_> = texts.collect();
            completed(code, at, &texts)
        }
        "inspect_request" => {
            let found = described(session, code, at);
            let data = found.as_ref().map(|text| json!({"text/plain": text}));
            json!({
                "status": "ok",
                "found": found.is_some(),
                "data": data.unwrap_or(json!({})),
                "metadata": {},
            })
        }
        "is_complete_request" => match rtemis_r8_lang::parse(code) {
            _ if Command::of(code).is_some() => json!({"status": "complete"}),
            Ok(_) => json!({"status": "complete"}),
            Err(e) if e.is_incomplete() => json!({"status": "incomplete", "indent": "  "}),
            // The kernel's message says what is wrong once the cell runs.
            Err(_) => json!({"status": "invalid"}),
        },
        _ => return None,
    })
}

/// The reply with `texts`, each with the bytes of `code` that it replaces. All of them
/// replace one part of the cell: one that replaces less starts, or ends, with the text that
/// it leaves.
fn completed(code: &str, at: usize, texts: &[(Range<usize>, &str)]) -> Json {
    let start = texts.iter().map(|(r, _)| r.start).min().unwrap_or(at);
    let end = texts.iter().map(|(r, _)| r.end).max().unwrap_or(at);
    let whole = |(r, text): &(Range<usize>, &str)| {
        [&code[start..r.start], text, &code[r.end..end]].concat()
    };
    let place = |byte: usize| code[..byte].chars().count();
    json!({
        "status": "ok",
        "matches": texts.iter().map(whole).collect::<Vec<_>>(),
        "cursor_start": place(start),
        "cursor_end": place(end),
        "metadata": {},
    })
}

/// What stands at the byte `at` of `code`: the help of a function, the type and the
/// columns of a name's value, or the help of the function whose arguments stand there.
fn described(session: &Session, code: &str, at: usize) -> Option<String> {
    let of_name = |c: char| !(c.is_alphanumeric() || c == '_');
    let start = code[..at].rfind(of_name);
    let start = start.map_or(0, |i| {
        i + code[i..].chars().next().map_or(1, char::len_utf8)
    });
    let end = code[at..].find(of_name).map_or(code.len(), |i| at + i);
    let word = &code[start..end];
    if let Some(value) = session.get(word) {
        let columns = value.columns_text(LISTED).map(|c| format!("\n{c}"));
        return Some(format!(
            "{word}: {}{}",
            value.line(),
            columns.unwrap_or_default()
        ));
    }
    let help = |topic: &str| Some(session.help(topic).ok()?.to_string());
    let of_word = (!word.is_empty()).then(|| help(word)).flatten();
    of_word.or_else(|| help(&session.call_help(code, at)?.function))
}

#[cfg(test)]
mod tests {
    use rtemis_r8_shell::Transcript;

    use super::*;

    fn session() -> Session {
        let mut session = Session::new();
        let place = concat!(env!("CARGO_MANIFEST_DIR"), "/tests/sessions/files/labs.csv");
        let place = place.replace('\\', "/");
        let text = format!("labs = read_table(\"{place}\")\ncutoff = 9");
        let ran = session.run(&text, &mut Transcript::default());
        ran.unwrap_or_else(|f| panic!("{}", f.error.headline));
        session
    }

    fn asked(kind: &str, code: &str, place: usize) -> Json {
        let content = json!({"code": code, "cursor_pos": place});
        answer(&session(), kind, &content).expect("a reply")
    }

    /// The part that a completion replaces is counted in characters, and every match
    /// replaces the same part.
    #[test]
    fn completions_replace_one_part_of_the_cell() {
        let code = "note = \"é日😀\"\nlabs |> filt";
        let place = code.chars().count();
        let reply = asked("complete_request", code, place);
        assert_eq!(reply["matches"][0], "filter");
        let ends = (&reply["cursor_start"], &reply["cursor_end"]);
        assert_eq!(ends, (&json!(place - 4), &json!(place)));
        let reply = asked("complete_request", "cut", 3);
        assert_eq!(reply["matches"], json!(["cutoff"]));
        // A place beyond the text is its end, and a text without completions has none.
        let reply = asked("complete_request", "1 + 1 ", 99);
        assert_eq!(
            (&reply["status"], &reply["cursor_end"]),
            (&json!("ok"), &json!(6))
        );
        let reply = completed("(ab", 3, &[(1..3, "abc"), (2..3, "\"é")]);
        assert_eq!(reply["matches"], json!(["abc", "a\"é"]));
        assert_eq!(
            (&reply["cursor_start"], &reply["cursor_end"]),
            (&json!(1), &json!(3))
        );
    }

    #[test]
    fn a_name_is_described_where_the_cursor_touches_it() {
        let text = |code: &str, place| {
            let reply = asked("inspect_request", code, place);
            assert_eq!(reply["found"], reply["data"]["text/plain"].is_string());
            reply["data"]["text/plain"]
                .as_str()
                .unwrap_or_default()
                .to_string()
        };
        let labs = text("labs |> filter(crp > 1)", 2);
        assert!(
            labs.starts_with("labs: table, 8 rows × 5 columns\n"),
            "{labs}"
        );
        assert!(text("labs |> filter(crp > 1)", 14).contains("filter("));
        // Within the parentheses, the help is that of the function.
        assert!(text("labs |> filter(crp > 1)", 22).contains("filter("));
        assert_eq!(text("1 + 1", 2), "");
        assert_eq!(text("é", 1), "");
    }

    #[test]
    fn a_cell_is_whole_open_or_wrong() {
        for (code, state) in [
            ("a = 1", "complete"),
            (":values", "complete"),
            ("?filter", "complete"),
            ("", "complete"),
            ("labs |> filter(", "incomplete"),
            ("a = )", "invalid"),
        ] {
            assert_eq!(
                asked("is_complete_request", code, 0)["status"],
                state,
                "{code}"
            );
        }
        assert!(answer(&session(), "comm_open", &json!({})).is_none());
    }
}
