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
mod writing;

use std::collections::HashMap;
use std::io::{self, IsTerminal};

use gen_lsp_types::{
    CodeActionKind, CodeActionOptions, CodeActionParams, CodeActionRequest, CompletionOptions,
    CompletionParams, CompletionRequest, Diagnostic, DiagnosticSeverity,
    DidChangeTextDocumentNotification, DidChangeTextDocumentParams,
    DidCloseTextDocumentNotification, DidCloseTextDocumentParams, DidOpenTextDocumentNotification,
    DidOpenTextDocumentParams, DocumentSymbolParams, DocumentSymbolRequest, HoverParams,
    HoverRequest, InitializeParams, InitializeResult, Notification as _,
    PublishDiagnosticsNotification, PublishDiagnosticsParams, Request as _, SelectionRangeParams,
    SelectionRangeRequest, SemanticTokens, SemanticTokensOptions, SemanticTokensParams,
    SemanticTokensRequest, ServerCapabilities, ServerInfo, SignatureHelpOptions,
    SignatureHelpParams, SignatureHelpRequest, TextDocumentContentChangeEvent as Change,
    TextDocumentIdentifier, TextDocumentSyncKind, Uri,
};
use lsp_server::{Connection, ErrorCode, Message, Notification, Request, RequestId, Response};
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
    /// The session that follows each text, without values. No statement runs in it.
    session: Session,
    /// Whether the editor takes a completion that states where the cursor goes.
    takes_snippets: bool,
}

impl Server {
    fn new(connection: Connection) -> Server {
        Server {
            connection,
            documents: HashMap::new(),
            session: Session::following(),
            takes_snippets: false,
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
                    self.takes_snippets = takes_snippets(&r);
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
        const COMPLETIONS: &str = CompletionRequest::METHOD.as_str();
        const HOVER: &str = HoverRequest::METHOD.as_str();
        const CALL: &str = SignatureHelpRequest::METHOD.as_str();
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
            COMPLETIONS => r
                .extract(COMPLETIONS)
                .map(|(id, p): (_, CompletionParams)| {
                    let p = p.text_document_position_params;
                    let found = open(p.text_document)
                        .map(|d| writing::completions(d, p.position, self.takes_snippets));
                    Response::new_ok(id, found)
                }),
            HOVER => r.extract(HOVER).map(|(id, p): (_, HoverParams)| {
                let p = p.text_document_position_params;
                let help = open(p.text_document).and_then(|d| writing::hover(d, p.position));
                Response::new_ok(id, help)
            }),
            CALL => r.extract(CALL).map(|(id, p): (_, SignatureHelpParams)| {
                let p = p.text_document_position_params;
                let help = open(p.text_document).and_then(|d| writing::call_help(d, p.position));
                Response::new_ok(id, help)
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

    /// The error of each statement of `document`, as far as the document tells: it is
    /// that of a run of its file, which holds no name of the prompt.
    fn failures<'a>(&'a self, document: &'a Document) -> impl Iterator<Item = Failure> + 'a {
        let mut session = self.session.clone();
        let statements = document.statements().iter();
        statements.filter_map(move |s| session.follow(s, document.text()))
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

/// Whether the editor that sends the first request `r` takes snippets.
fn takes_snippets(r: &Request) -> bool {
    let read = r.clone().extract::<InitializeParams>("initialize").ok();
    let documents = read.and_then(|(_, p)| p.capabilities.text_document);
    let item = documents.and_then(|d| d.completion?.completion_item);
    item.and_then(|i| i.snippet_support).unwrap_or(false)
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
            completion_provider: Some(CompletionOptions {
                trigger_characters: Some(["\"", "`", "@"].map(String::from).into()),
                ..CompletionOptions::default()
            }),
            hover_provider: Some(true.into()),
            signature_help_provider: Some(SignatureHelpOptions {
                trigger_characters: Some(["(", ","].map(String::from).into()),
                ..SignatureHelpOptions::default()
            }),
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
