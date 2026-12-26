//! The language server of r8, `r8 lsp`: an editor starts it, and the two speak the
//! Language Server Protocol over the standard input and output.
//!
//! The server knows the text of each open document. It runs no statement, reads and
//! writes no file, and opens no connection. One thread answers in the order of the
//! messages.

mod colors;
mod document;
mod fixes;
mod outline;
#[cfg(test)]
mod tests;

use std::collections::HashMap;
use std::io::{self, IsTerminal};

use gen_lsp_types::{
    CodeActionKind, CodeActionOptions, CodeActionParams, CodeActionRequest, Diagnostic,
    DiagnosticSeverity, DidChangeTextDocumentNotification, DidChangeTextDocumentParams,
    DidCloseTextDocumentNotification, DidCloseTextDocumentParams, DidOpenTextDocumentNotification,
    DidOpenTextDocumentParams, DocumentSymbolParams, DocumentSymbolRequest, InitializeResult,
    Notification as _, PublishDiagnosticsNotification, PublishDiagnosticsParams, Request as _,
    SelectionRangeParams, SelectionRangeRequest, SemanticTokens, SemanticTokensOptions,
    SemanticTokensParams, SemanticTokensRequest, ServerCapabilities, ServerInfo,
    TextDocumentContentChangeEvent as Change, TextDocumentIdentifier, TextDocumentSyncKind, Uri,
};
use lsp_server::{Connection, ErrorCode, Message, Notification, Request, RequestId, Response};
use rtemis_r8::name::is_identifier;
use rtemis_r8_shell::{Failure, Session, message_text};

use self::document::Document;
use crate::fault_text;
use crate::interrupt::{Ended, guarded};

/// Serves the editor at the standard input and output, until it ends the server or
/// closes them, and gives whether it ended the server as the protocol states.
pub fn serve() -> Result<bool, String> {
    if io::stdin().is_terminal() {
        return Err(
            "`r8 lsp` serves code editors and must be started by one, not at a terminal.\n  \
                    Suggestion: start r8's prompt with `r8`"
                .into(),
        );
    }
    let (connection, threads) = Connection::stdio();
    let ended = Server::new(connection).run();
    // An editor that has gone leaves its thread at the input, which ends with r8.
    if ended {
        threads.join().map_err(|e| e.to_string())?;
    }
    Ok(ended)
}

/// The open documents of one editor.
struct Server {
    connection: Connection,
    documents: HashMap<Uri, Document>,
    /// The session in which a text is read. No statement runs in it.
    session: Session,
}

impl Server {
    fn new(connection: Connection) -> Server {
        Server {
            connection,
            documents: HashMap::new(),
            session: Session::new(),
        }
    }

    /// Answers the messages until the editor ends the server, `true`, or closes the
    /// connection before, `false`.
    fn run(mut self) -> bool {
        let mut is_ready = false;
        while let Ok(message) = self.connection.receiver.recv() {
            match message {
                Message::Request(r) if r.method == "initialize" => {
                    is_ready = true;
                    self.send(Response::new_ok(r.id, initialized()));
                }
                Message::Request(r) if !is_ready => {
                    let told = "The first request must be `initialize`.".to_string();
                    self.send(refused(r.id, ErrorCode::ServerNotInitialized, told));
                }
                Message::Request(r) if r.method == "shutdown" => {
                    return self.connection.handle_shutdown(&r).is_ok();
                }
                Message::Request(r) => {
                    let id = r.id.clone();
                    let answer = match guarded(|| self.answer(r)) {
                        Ended::Whole(answer) => answer,
                        ended => refused(id, ErrorCode::InternalError, fault(ended)),
                    };
                    self.send(answer);
                }
                Message::Notification(n) if n.method == "exit" => return false,
                Message::Notification(n) => match guarded(|| self.take(n)) {
                    Ended::Whole(()) => {}
                    ended => eprintln!("{}", fault(ended)),
                },
                // The server sends no request.
                Message::Response(_) => {}
            }
        }
        false
    }

    /// The answer to a request, `null` where it is about a document that is not open.
    fn answer(&self, r: Request) -> Response {
        const COLORS: &str = SemanticTokensRequest::METHOD.as_str();
        const OUTLINE: &str = DocumentSymbolRequest::METHOD.as_str();
        const AROUND: &str = SelectionRangeRequest::METHOD.as_str();
        const FIXES: &str = CodeActionRequest::METHOD.as_str();
        let id = r.id.clone();
        let open = |d: TextDocumentIdentifier| self.documents.get(&d.uri);
        let answer = match r.method.as_str() {
            COLORS => r.extract(COLORS).map(|(id, p): (_, SemanticTokensParams)| {
                let colors = open(p.text_document).map(|d| SemanticTokens {
                    result_id: None,
                    data: colors::colors(d),
                });
                Response::new_ok(id, colors)
            }),
            OUTLINE => r
                .extract(OUTLINE)
                .map(|(id, p): (_, DocumentSymbolParams)| {
                    Response::new_ok(id, open(p.text_document).map(outline::outline))
                }),
            AROUND => r.extract(AROUND).map(|(id, p): (_, SelectionRangeParams)| {
                let around = |d| -> Vec<_> {
                    let places = p.positions.iter();
                    places.map(|at| outline::around(d, *at)).collect()
                };
                Response::new_ok(id, open(p.text_document).map(around))
            }),
            FIXES => r.extract(FIXES).map(|(id, p): (_, CodeActionParams)| {
                let uri = &p.text_document.uri;
                let document = self.documents.get(uri);
                let fixes = document.map(|d| fixes::fixes(d, self.failures(d), &p));
                Response::new_ok(id, fixes)
            }),
            other => {
                let told = format!("r8 answers no request `{other}`.");
                return refused(id, ErrorCode::MethodNotFound, told);
            }
        };
        answer.unwrap_or_else(|e| refused(id, ErrorCode::InvalidParams, e.to_string()))
    }

    /// Takes the text of a document that the editor opens, changes, or closes, and
    /// sends its errors. The server states that it takes the whole text at a change.
    fn take(&mut self, n: Notification) {
        const OPEN: &str = DidOpenTextDocumentNotification::METHOD.as_str();
        const CHANGE: &str = DidChangeTextDocumentNotification::METHOD.as_str();
        const CLOSE: &str = DidCloseTextDocumentNotification::METHOD.as_str();
        let taken = match n.method.as_str() {
            OPEN => n.extract(OPEN).map(|p: DidOpenTextDocumentParams| {
                let d = p.text_document;
                self.read(d.uri, d.version, d.text);
            }),
            CHANGE => n.extract(CHANGE).map(|p: DidChangeTextDocumentParams| {
                let d = p.text_document;
                if let Some(Change::TextDocumentContentChangeWholeDocument(c)) =
                    p.content_changes.into_iter().next_back()
                {
                    self.read(d.text_document_identifier.uri, d.version, c.text);
                }
            }),
            CLOSE => n.extract(CLOSE).map(|p: DidCloseTextDocumentParams| {
                let uri = p.text_document.uri;
                self.documents.remove(&uri);
                self.publish(uri, None, Vec::new());
            }),
            _ => return,
        };
        if let Err(e) = taken {
            eprintln!("r8 could not read a message of the editor: {e}");
        }
    }

    /// Keeps `text` as that of the document `uri`, and sends its errors.
    fn read(&mut self, uri: Uri, version: i32, text: String) {
        let document = Document::new(text);
        let errors = self.failures(&document);
        let errors = errors.map(|f| diagnostic(&document, f)).collect();
        self.documents.insert(uri.clone(), document);
        self.publish(uri, Some(version), errors);
    }

    fn publish(&self, uri: Uri, version: Option<i32>, diagnostics: Vec<Diagnostic>) {
        let method = PublishDiagnosticsNotification::METHOD.as_str().to_string();
        let params = PublishDiagnosticsParams {
            uri,
            version,
            diagnostics,
        };
        self.send(Notification::new(method, params));
    }

    /// The error of each statement that r8 does not read, with its places in the
    /// document. A statement can use the names that those before it bind, refused ones
    /// among them.
    fn failures<'a>(&'a self, document: &'a Document) -> impl Iterator<Item = Failure> + 'a {
        let mut session = self.session.clone();
        // A session looks through its names at each, so it takes them at an error alone.
        let mut bound = Vec::new();
        document.statements().iter().filter_map(move |s| {
            let start = s.span().start;
            let own = document.part(s.span());
            let failure = s.error().map(|e| {
                bound.drain(..).for_each(|n| session.bind_unknown(n));
                session.syntax_failure(e, own)
            });
            if let Some((name, value)) = own.split_once('=')
                && is_identifier(name.trim())
                && !value.starts_with('=')
            {
                bound.push(name.trim());
            }
            let mut failure = failure?;
            let corrects = failure.correction.as_mut().map(|c| &mut c.at);
            for at in [Some(&mut failure.at), corrects].into_iter().flatten() {
                (at.start, at.end) = (start + at.start, start + at.end);
            }
            Some(failure)
        })
    }

    fn send(&self, message: impl Into<Message>) {
        // An editor that has gone takes no message.
        let _ = self.connection.sender.send(message.into());
    }
}

/// The refusal of the request `id`.
fn refused(id: RequestId, code: ErrorCode, told: String) -> Response {
    Response::new_err(id, code as i32, told)
}

/// What the server does, as the editor asks at the start.
fn initialized() -> InitializeResult {
    InitializeResult {
        capabilities: ServerCapabilities {
            text_document_sync: Some(TextDocumentSyncKind::Full.into()),
            semantic_tokens_provider: Some(
                SemanticTokensOptions {
                    legend: colors::legend(),
                    full: Some(true.into()),
                    ..SemanticTokensOptions::default()
                }
                .into(),
            ),
            code_action_provider: Some(
                CodeActionOptions {
                    code_action_kinds: Some(vec![CodeActionKind::QuickFix]),
                    ..CodeActionOptions::default()
                }
                .into(),
            ),
            document_symbol_provider: Some(true.into()),
            selection_range_provider: Some(true.into()),
            ..ServerCapabilities::default()
        },
        server_info: Some(ServerInfo {
            name: "r8".into(),
            version: Some(env!("CARGO_PKG_VERSION").into()),
        }),
    }
}

/// `failure` of `document` as the editor shows it.
fn diagnostic(document: &Document, failure: Failure) -> Diagnostic {
    Diagnostic {
        range: document.range(failure.at),
        severity: Some(DiagnosticSeverity::Error),
        code: Some(failure.error.code.as_str().into()),
        source: Some("r8".into()),
        message: told(failure).into(),
        ..Diagnostic::default()
    }
}

/// The message of `failure` beside its place: the sentence and the suggestions. The
/// editor shows the line, the mark, and the code itself.
fn told(failure: Failure) -> String {
    let mut error = failure.error;
    error.detail = None;
    message_text(&error).replacen(&format!(" [{}]", error.code), "", 1)
}

/// The words of a call that a fault of r8 ended.
fn fault<T>(ended: Ended<T>) -> String {
    let place = match ended {
        Ended::Fault(place) => place,
        _ => String::new(),
    };
    fault_text(&place, false)
}
