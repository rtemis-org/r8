//! The server's messages, from an editor in memory. Each is compared as the text
//! that the editor reads.

use std::thread::JoinHandle;
use std::time::Duration;

use gen_lsp_types::{
    InitializeParams, InitializeRequest, LanguageKind, Request as Requested,
    TextDocumentContentChangeWholeDocument, TextDocumentIdentifier, TextDocumentItem,
    VersionedTextDocumentIdentifier,
};
use lsp_server::RequestId;

use super::*;

/// An editor of the document `a.r8`.
struct Editor {
    connection: Connection,
    server: JoinHandle<bool>,
}

fn uri() -> Uri {
    Uri("file:///a.r8".into())
}

impl Editor {
    /// An editor whose server has sent nothing.
    fn silent() -> Editor {
        let (connection, other) = Connection::memory();
        let server = std::thread::spawn(|| Server::new(other).run());
        Editor { connection, server }
    }

    fn new() -> Editor {
        let editor = Editor::silent();
        let told = editor.ask::<InitializeRequest>(InitializeParams::default());
        assert!(
            told.contains(r#""serverInfo":{"name":"r8","version":""#),
            "{told}"
        );
        editor
    }

    fn send(&self, message: impl Into<Message>) {
        let sent = self.connection.sender.send(message.into());
        sent.expect("the server");
    }

    fn receive(&self) -> Message {
        let received = self
            .connection
            .receiver
            .recv_timeout(Duration::from_secs(20));
        received.expect("a message of the server")
    }

    /// The answer to `request`, or the code and the words of its refusal.
    fn answer(&self, request: Request) -> String {
        let (id, method) = (request.id.clone(), request.method.clone());
        self.send(request);
        let Message::Response(r) = self.receive() else {
            panic!("no answer to `{method}`");
        };
        assert_eq!(r.id, id);
        match r.response_result {
            Ok(answer) => answer.to_string(),
            Err(e) => format!("{}: {}", e.code, e.message),
        }
    }

    fn ask<R: Requested>(&self, params: R::Params) -> String {
        let method = R::METHOD.as_str().to_string();
        self.answer(Request::new(RequestId::from(1), method, params))
    }

    /// The answer to the request `method` without parameters.
    fn ask_by_name(&self, method: &str) -> String {
        self.answer(Request::new(RequestId::from(2), method.into(), ()))
    }

    fn tell<N: gen_lsp_types::Notification>(&self, params: N::Params) {
        self.send(Notification::new(N::METHOD.as_str().to_string(), params));
    }

    /// The errors that the server sends.
    fn errors(&self) -> String {
        let Message::Notification(n) = self.receive() else {
            panic!("no notification");
        };
        assert_eq!(n.method, "textDocument/publishDiagnostics");
        n.params.to_string()
    }

    fn open(&self, text: &str) -> String {
        self.tell::<DidOpenTextDocumentNotification>(DidOpenTextDocumentParams {
            text_document: TextDocumentItem {
                uri: uri(),
                language_id: LanguageKind::from("r8"),
                version: 1,
                text: text.into(),
            },
        });
        self.errors()
    }

    fn change(&self, version: i32, text: &str) -> String {
        let whole = TextDocumentContentChangeWholeDocument { text: text.into() };
        self.tell::<DidChangeTextDocumentNotification>(DidChangeTextDocumentParams {
            text_document: VersionedTextDocumentIdentifier {
                version,
                text_document_identifier: TextDocumentIdentifier { uri: uri() },
            },
            content_changes: vec![Change::TextDocumentContentChangeWholeDocument(whole)],
        });
        self.errors()
    }

    /// Ends the server, which gives whether it ended as the protocol states.
    fn end(self) -> bool {
        assert_eq!(self.ask_by_name("shutdown"), "null");
        self.send(Notification::new("exit".into(), ()));
        self.server.join().expect("the server")
    }
}

const NO_ERRORS: &str = r#"{"uri":"file:///a.r8","version":2,"diagnostics":[]}"#;

#[test]
fn each_statement_has_its_error_until_it_is_corrected() {
    let editor = Editor::new();
    let told = editor.open("é = 1\nb = \"日\" & c\nd = 2\nlabs |> head\n");
    for part in [
        r#""uri":"file:///a.r8","version":1"#,
        r#""range":{"start":{"line":0,"character":0},"end":{"line":0,"character":1}},"severity":1"#,
        r#"{"start":{"line":1,"character":8},"end":{"line":1,"character":9}}"#,
        r#""code":"rule_syntax","source":"r8","message":"`&` must be written `&&`.\n  Suggestion: b = \"日\" && c""#,
        r#"{"start":{"line":3,"character":8},"end":{"line":3,"character":12}}"#,
        r#"Suggestion: labs |> head()""#,
    ] {
        assert!(told.contains(part), "{part}\n{told}");
    }
    assert_eq!(told.matches(r#""severity""#).count(), 3, "{told}");
    assert_eq!(editor.change(2, "b = 1\n"), NO_ERRORS);
    // A document that is closed has no errors to show.
    editor.change(3, "b = $\n");
    editor.tell::<DidCloseTextDocumentNotification>(DidCloseTextDocumentParams {
        text_document: TextDocumentIdentifier { uri: uri() },
    });
    assert_eq!(
        editor.errors(),
        r#"{"uri":"file:///a.r8","diagnostics":[]}"#
    );
    assert!(editor.end());
}

#[test]
fn a_message_that_the_server_does_not_know_ends_nothing() {
    let editor = Editor::silent();
    let refused = editor.ask_by_name("textDocument/hover");
    assert_eq!(refused, "-32002: The first request must be `initialize`.");
    editor.ask::<InitializeRequest>(InitializeParams::default());
    let refused = editor.ask_by_name("r8/none");
    assert_eq!(refused, "-32601: r8 answers no request `r8/none`.");
    editor.send(Notification::new("r8/none".into(), ()));
    // A message of another form than the protocol's.
    editor.send(Notification::new("textDocument/didOpen".into(), 1));
    editor.open("a = 1");
    assert_eq!(editor.change(2, ""), NO_ERRORS);
    assert!(editor.end());
}

#[test]
fn an_editor_that_goes_without_a_word_ends_the_server() {
    let editor = Editor::new();
    editor.send(Notification::new("exit".into(), ()));
    assert!(!editor.server.join().expect("the server"));
    let Editor { connection, server } = Editor::new();
    drop(connection);
    assert!(!server.join().expect("the server"));
}
