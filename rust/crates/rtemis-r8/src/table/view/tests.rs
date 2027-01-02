//! Tests of the viewers, whose host in place of a language finds rows by a word.

use std::sync::mpsc::{Receiver, Sender, channel};
use std::time::Duration;

use super::*;
use crate::metadata::TableMetadata;
use crate::problem::PythonSyntax;
use crate::table::owned::{ArcSlice, OwnedColumn};

/// A host that reverses the rows, refuses them, fails, or looks for them until nobody waits,
/// by the word in place of a condition. Its end tells the end of its thread.
struct Words(Option<Sender<&'static str>>);

impl Drop for Words {
    fn drop(&mut self) {
        if let Some(ended) = &self.0 {
            let _ = ended.send("ended");
        }
    }
}

impl Rows for Words {
    fn find(
        &self,
        table: &Table,
        name: &str,
        arrangement: &mut Arrangement,
        is_new: bool,
    ) -> Result<(Vec<u32>, String), String> {
        match &*arrangement.condition {
            "reverse" => Ok((
                (0..table.rows() as u32).rev().collect(),
                "reversed\n".into(),
            )),
            "half" => {
                arrangement.undecided = 20;
                Ok(((0..150).collect(), String::new()))
            }
            "gone" if is_new => {
                arrangement.condition.clear();
                Ok(((0..table.rows() as u32).collect(), "turned off".into()))
            }
            "fail" => panic!("a fault of the test"),
            "forever" => {
                if let Some(begun) = &self.0 {
                    begun.send("begun").expect("a test that listens");
                }
                loop {
                    progress::tick();
                }
            }
            _ => Err(format!("`{name}` has no such rows")),
        }
    }

    fn statement(&self, text: &str, arrangement: &Arrangement) -> Option<String> {
        Some(format!("{text} |> {}()", arrangement.decided()))
    }

    fn fault(&self) -> String {
        "a fault".into()
    }
}

/// Viewers of a table of 300 rows, and what they are told.
fn viewers() -> (Viewers, usize, Receiver<Json>) {
    let cells: Vec<f64> = (0..300).map(f64::from).collect();
    let names = Arc::new(["a"].into_iter().collect());
    let columns = vec![OwnedColumn::Double(ArcSlice::from(cells))];
    let table = Table::new(300, names, columns, Arc::new(TableMetadata::empty(1)));
    let viewers = Viewers::default();
    let output = viewers.keep("labs", "labs", table.expect("a table"));
    let (sender, told) = channel();
    let sender = Mutex::new(sender);
    viewers.tell_by(Some(Arc::new(move |of| {
        let _ = locked(&sender).send(of);
    })));
    (viewers, output, told)
}

fn locked<T>(x: &Mutex<T>) -> MutexGuard<'_, T> {
    x.lock().unwrap_or_else(PoisonError::into_inner)
}

const WAIT: Duration = Duration::from_secs(20);

fn cells(viewers: &Viewers, output: usize) -> Json {
    let of = json!({"rows": [0, 2], "columns": [0, 5]});
    let page = viewers.page(output, &of).expect("a page");
    json!([page["columns"][0]["cells"], page["numbers"]])
}

#[test]
fn a_page_holds_the_rows_that_the_host_found() {
    let (viewers, output, told) = viewers();
    let page = viewers.page(output, &json!({"rows": [0, 900], "columns": [0, 900]}));
    let page = page.expect("a page");
    assert_eq!(page["line"], "table, 300 rows × 1 column");
    assert_eq!(
        page["columns"][0]["cells"].as_array().map(Vec::len),
        Some(200)
    );
    let ask = |of: Json| {
        viewers.arrange(output, &of, Words(None))?;
        Some(told.recv_timeout(WAIT).expect("an answer"))
    };
    let of = ask(json!({"request": 1, "condition": "reverse"})).expect("a question");
    let expected = json!({
        "output": output, "request": 1, "rows": 300, "total": 300, "undecided": 0,
        "condition": "reverse", "by": [], "message": "reversed", "statement": "labs |> reverse()",
    });
    assert_eq!(of, expected);
    let reversed = json!([["299", "298"], [300, 299]]);
    assert_eq!(cells(&viewers, output), reversed);
    // A refusal and a fault leave the rows as they are.
    for (request, word, message) in [
        (2, "none", "`labs` has no such rows"),
        (3, "fail", "a fault"),
    ] {
        let of = ask(json!({"request": request, "condition": word})).expect("a question");
        assert_eq!((&of["rows"], &of["statement"]), (&Json::Null, &Json::Null));
        assert_eq!(of["message"], message);
        assert_eq!(cells(&viewers, output), reversed);
    }
    // The rows where the condition is missing stand beside those found, and `??` decides them
    // in the statement.
    let of = ask(json!({"request": 4, "condition": "half"})).expect("a question");
    assert_eq!((&of["rows"], &of["undecided"]), (&json!(150), &json!(20)));
    assert_eq!(of["statement"], "labs |> half ?? false()");
    let of = ask(json!({"request": 5, "condition": "gone", "is_new": true}));
    assert_eq!(of.expect("a question")["condition"], Json::Null);
    assert_eq!(cells(&viewers, output), json!([["0", "1"], null]));
    assert!(ask(json!({"condition": "reverse"})).is_none());
    assert!(ask(json!({"request": 5, "by": [{}]})).is_none());
}

/// A host without threads gets the same answer within the call. A walk that its own hook ends
/// leaves the pages as they are.
#[test]
fn the_rows_are_found_within_the_call_of_a_host_without_threads() {
    let (viewers, output, told) = viewers();
    let of = json!({"request": 1, "condition": "reverse"});
    let here = viewers.arrange_here(output, &of, &Words(None));
    let reversed = cells(&viewers, output);
    assert_eq!(told.try_recv().ok(), None);
    assert!(viewers.arrange(output, &of, Words(None)).is_some());
    assert_eq!(here, told.recv_timeout(WAIT).ok());
    let next = json!({"request": 2, "condition": "forever"});
    let earlier = progress::set_hook(Some(|| resume_unwind(Box::new("stopped"))));
    let walk = || viewers.arrange_here(output, &next, &Words(None));
    let ended = catch_unwind(AssertUnwindSafe(walk));
    progress::set_hook(earlier);
    assert_eq!(ended.unwrap_err().downcast_ref(), Some(&"stopped"));
    assert_eq!(cells(&viewers, output), reversed);
    viewers.close(output);
    assert!(viewers.arrange_here(output, &of, &Words(None)).is_none());
}

/// The thread of an arrangement ends once nobody waits for its rows, and tells nothing.
#[test]
fn a_thread_ends_with_its_question_its_table_or_its_viewers() {
    let ends: [fn(Viewers, usize) -> Option<Viewers>; 4] = [
        |viewers, output| {
            let next = json!({"request": 2, "condition": "none"});
            let asked = viewers.arrange(output, &next, Words(None));
            asked.expect("a question");
            Some(viewers)
        },
        |viewers, output| {
            viewers.close(output);
            Some(viewers)
        },
        |viewers, _| {
            viewers.close_all();
            Some(viewers)
        },
        |_, _| None,
    ];
    for (i, end) in ends.into_iter().enumerate() {
        let (viewers, output, told) = viewers();
        let (sender, ended) = channel();
        let of = json!({"request": 1, "condition": "forever"});
        let asked = viewers.arrange(output, &of, Words(Some(sender)));
        asked.expect("a question");
        assert_eq!(ended.recv_timeout(WAIT), Ok("begun"), "{i}");
        let left = end(viewers, output);
        assert_eq!(ended.recv_timeout(WAIT), Ok("ended"), "{i}");
        // The later question has its answer, and the first one none.
        if i == 0 {
            let told = told.recv_timeout(WAIT).expect("an answer");
            assert_eq!(told["request"], 2);
        }
        drop(left);
        assert_eq!(told.iter().next(), None, "{i}");
    }
}

#[test]
fn a_table_that_is_let_go_has_no_page_and_no_rows() {
    let (viewers, output, _told) = viewers();
    let table = viewers.table(output).expect("a table").0;
    assert_eq!(viewers.clone().keep("b", "table", table), output + 1);
    viewers.close(output);
    assert_eq!(viewers.count(), 1);
    assert!(viewers.table(output).is_none());
    assert!(viewers.page(output, &json!({})).is_none());
    let of = json!({"request": 1, "condition": "reverse"});
    assert!(viewers.arrange(output, &of, Words(None)).is_none());
}

/// A host's syntax writes the missing value, and counts the rows.
#[test]
fn a_page_counts_the_rows_as_its_host_does() {
    let (of_r8, output, _told) = viewers();
    let (table, _) = of_r8.table(output).expect("a table");
    let viewers = Viewers::new(&PythonSyntax);
    let output = viewers.keep("labs", "labs", table);
    let (sender, told) = channel();
    let sender = Mutex::new(sender);
    viewers.tell_by(Some(Arc::new(move |of| {
        let _ = locked(&sender).send(of);
    })));
    let of = json!({"rows": [0, 2], "columns": [0, 5]});
    let page = viewers.page(output, &of).expect("a page");
    assert_eq!(page["first_row_number"], 0);
    assert_eq!(page["missing_word"], PythonSyntax.missing_word());
    let reverse = json!({"request": 1, "condition": "reverse"});
    viewers
        .arrange(output, &reverse, Words(None))
        .expect("a question");
    told.recv_timeout(WAIT).expect("an answer");
    assert_eq!(cells(&viewers, output), json!([["299", "298"], [299, 298]]));
}

#[test]
fn a_suggestion_of_the_field_is_bare_text() {
    for (gloss, text) in [
        ("write `t\"is_nan(crp)\"` here", "write `is_nan(crp)` here"),
        (
            "`t\"if a == \\\"b\\\" {{ c }} else {{ d }}\"`, or `t\"e\"`",
            "`if a == \"b\" { c } else { d }`, or `e`",
        ),
        ("write `age`", "write `age`"),
    ] {
        assert_eq!(super::bare(gloss), text);
    }
}
