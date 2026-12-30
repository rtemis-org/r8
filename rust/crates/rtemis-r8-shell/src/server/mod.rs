//! The language server of r8, `r8 lsp`: an editor starts it, and the two speak the
//! Language Server Protocol over the standard input and output.
//!
//! The server knows the text of each open document, and reads the cells of a notebook as one
//! script, in their order there. It runs no statement, writes no
//! file, and opens no connection. One thread answers in the order of the messages. Where
//! the editor's option `readColumns` is true, the start of each table file that a script
//! names is read in a thread beside it ([`files`]).

mod analysis;
mod colors;
mod document;
pub mod files;
mod fixes;
mod format;
pub mod help;
mod hints;
mod outline;
mod parts;
#[cfg(test)]
mod tests;
mod writing;

use std::collections::HashMap;
use std::io::{self, IsTerminal};
use std::path::PathBuf;
use std::time::Duration;

use gen_lsp_types::{
    CodeActionKind, CodeActionOptions, CodeActionParams, CodeActionRequest, CompletionOptions,
    CompletionParams, CompletionRequest, Diagnostic, DiagnosticSeverity,
    DidChangeNotebookDocumentNotification, DidChangeNotebookDocumentParams,
    DidChangeTextDocumentNotification, DidChangeTextDocumentParams,
    DidCloseNotebookDocumentNotification, DidCloseNotebookDocumentParams,
    DidCloseTextDocumentNotification, DidCloseTextDocumentParams,
    DidOpenNotebookDocumentNotification, DidOpenNotebookDocumentParams,
    DidOpenTextDocumentNotification, DidOpenTextDocumentParams, DocumentFormattingParams,
    DocumentFormattingRequest, DocumentOnTypeFormattingOptions, DocumentOnTypeFormattingParams,
    DocumentOnTypeFormattingRequest, DocumentRangeFormattingParams, DocumentRangeFormattingRequest,
    DocumentSymbolParams, DocumentSymbolRequest, HoverParams, HoverRequest, InitializeParams,
    InitializeResult, InlayHintParams, InlayHintRefreshRequest, InlayHintRequest,
    NotebookCellLanguage, NotebookDocumentCellChanges, NotebookDocumentFilterWithCells,
    NotebookDocumentSyncOptions, Notification as _, PublishDiagnosticsNotification,
    PublishDiagnosticsParams, Request as _, SelectionRangeParams, SelectionRangeRequest,
    SemanticTokens, SemanticTokensOptions, SemanticTokensParams, SemanticTokensRequest,
    ServerCapabilities, ServerInfo, SignatureHelpOptions, SignatureHelpParams,
    SignatureHelpRequest, TextDocumentContentChangeEvent as Change, TextDocumentIdentifier,
    TextDocumentItem, TextDocumentPositionParams, TextDocumentSyncKind, Uri, WorkspaceFolders,
};
use lsp_server::{Connection, ErrorCode, Message, Notification, Request, RequestId, Response};
use rtemis_r8::diagnostic::Severity;
use serde_json::json;

use self::document::{CellsBefore, Document};
use self::files::{Reads, path_of};
use crate::{Failure, Session, fault_text, message_text};

/// `run -> the place of its fault`: runs a part of r8, and gives the place of the panic that
/// ended it, or nothing where none did.
pub type Guard = fn(run: &mut dyn FnMut()) -> Option<String>;

/// Serves the editor at the standard input and output, until it ends the server or
/// closes them, and gives whether it ended the server as the protocol states.
pub fn serve(guard: Guard) -> Result<bool, String> {
    if io::stdin().is_terminal() {
        return Err(
            "`r8 lsp` serves code editors and must be started by one, not at a terminal.\n  \
                    Suggestion: start r8's prompt with `r8`"
                .into(),
        );
    }
    let (connection, threads) = Connection::stdio();
    let ended = Server::new(connection, guard).run();
    // An editor that has gone leaves its thread at the input, which ends with r8.
    if ended {
        threads.join().map_err(|e| e.to_string())?;
    }
    Ok(ended)
}

/// The server of an editor in the same program, such as the page that holds r8: it takes one
/// message at a time, and its answers are there when the call returns.
pub struct Local {
    server: Server,
    editor: Connection,
}

impl Local {
    pub fn new(guard: Guard) -> Local {
        let (editor, connection) = Connection::memory();
        let server = Server::new(connection, guard);
        Local { server, editor }
    }

    /// The names that the open scripts bind, each with the line, from 1, that binds it first.
    pub fn script_bindings(&self) -> Vec<(Box<str>, usize)> {
        let mut names: Vec<(Box<str>, usize)> = Vec::new();
        for (name, line) in self.server.documents.values().flat_map(Document::names) {
            if !names.iter().any(|(n, _)| *n == name) {
                names.push((name, line));
            }
        }
        names
    }

    /// Takes `message`, a message of the protocol as JSON, and gives `send` each message that
    /// answers it. A text that is no message is refused with the reason.
    pub fn take(&mut self, message: &str, send: &mut dyn FnMut(String)) -> Result<(), String> {
        let message = serde_json::from_str(message).map_err(|e| e.to_string())?;
        match message {
            // The answer over a connection waits for the notification `exit`, which cannot
            // come before this call returns.
            Message::Request(r) if r.method == "shutdown" => {
                self.server.send(Response::new_ok(r.id, ()));
            }
            message => {
                self.server.step(message);
                self.server.follow_files();
            }
        }
        for answer in self.editor.receiver.try_iter() {
            send(serde_json::to_string(&answer).map_err(|e| e.to_string())?);
        }
        Ok(())
    }
}

/// The open documents of one editor.
struct Server {
    connection: Connection,
    guard: Guard,
    /// Whether the editor has sent the request `initialize`.
    is_ready: bool,
    /// The scripts, and the cells of the notebooks.
    documents: HashMap<Uri, Document>,
    /// The cells of each notebook, in its order.
    notebooks: HashMap<Uri, Vec<Uri>>,
    /// The session that follows each text, without values. No statement runs in it.
    session: Session,
    /// The columns of the files that the scripts name; `None` where the editor reads none.
    reads: Option<Reads>,
    /// The folders that the editor has open.
    folders: Vec<PathBuf>,
    /// Whether the editor takes a completion that states where the cursor goes.
    takes_snippets: bool,
    /// Whether the editor shows a help in HTML, with links to its commands.
    takes_html: bool,
    /// Whether the editor asks for the types beside the lines again when it is told to.
    asks_again: bool,
}

impl Server {
    fn new(connection: Connection, guard: Guard) -> Server {
        Server {
            connection,
            guard,
            is_ready: false,
            documents: HashMap::new(),
            notebooks: HashMap::new(),
            session: Session::following(),
            reads: None,
            folders: Vec::new(),
            takes_snippets: false,
            takes_html: false,
            asks_again: false,
        }
    }

    /// Answers the messages until the editor ends the server, `true`, or closes the
    /// connection before, `false`.
    fn run(mut self) -> bool {
        while let Some(message) = self.next() {
            if let Some(ended) = self.step(message) {
                return ended;
            }
        }
        false
    }

    /// Answers one message, and gives how the editor ended the server where it did.
    fn step(&mut self, message: Message) -> Option<bool> {
        match message {
            Message::Request(r) if r.method == "initialize" => {
                self.is_ready = true;
                self.take_options(&r);
                self.send(Response::new_ok(r.id, initialized()));
            }
            Message::Request(r) if !self.is_ready => {
                let told = "The first request must be `initialize`.".to_string();
                self.send(refused(r.id, ErrorCode::ServerNotInitialized, told));
            }
            Message::Request(r) if r.method == "shutdown" => {
                return Some(self.connection.handle_shutdown(&r).is_ok());
            }
            Message::Request(r) => {
                let id = r.id.clone();
                let (mut request, mut answer) = (Some(r), None);
                let fault = (self.guard)(&mut || answer = request.take().map(|r| self.answer(r)));
                let failed = || {
                    let told = fault_text(&fault.unwrap_or_default(), false);
                    refused(id, ErrorCode::InternalError, told)
                };
                let answer = answer.unwrap_or_else(failed);
                self.send(answer);
            }
            Message::Notification(n) if n.method == "exit" => return Some(false),
            Message::Notification(n) => {
                let (guard, mut told) = (self.guard, Some(n));
                if let Some(place) =
                    guard(&mut || told.take().into_iter().for_each(|n| self.take(n)))
                {
                    eprintln!("{}", fault_text(&place, false));
                }
            }
            // The answer to the one request that the server sends, without content.
            Message::Response(_) => {}
        }
        None
    }

    /// The next message of the editor, `None` once it has gone. The errors of each
    /// document are sent again where the columns of a file have changed before it.
    fn next(&mut self) -> Option<Message> {
        loop {
            if !self.reads.as_ref().is_some_and(Reads::is_busy) {
                return self.connection.receiver.recv().ok();
            }
            match self.connection.receiver.recv_timeout(BUSY) {
                Ok(message) => return Some(message),
                Err(e) if !e.is_timeout() => return None,
                Err(_) => {}
            }
            self.follow_files();
        }
    }

    /// Follows each document again where the columns of a file have changed.
    fn follow_files(&mut self) {
        if self.reads.as_ref().is_some_and(Reads::take_change) {
            self.follow_again();
        }
    }

    /// Follows each document again, with the columns that files have at the call, and
    /// sends its errors. An editor that shows the types asks for them again.
    fn follow_again(&mut self) {
        let mut documents = std::mem::take(&mut self.documents);
        let is_cell = |uri: &Uri| self.notebooks.values().any(|cells| cells.contains(uri));
        for (uri, d) in documents.iter_mut().filter(|(uri, _)| !is_cell(uri)) {
            d.follow(self.session_of(uri));
            self.publish_errors(uri, d);
        }
        self.documents = documents;
        for notebook in self.notebooks.keys().cloned().collect::<Vec<_>>() {
            self.follow_cells(&notebook);
        }
        self.ask_for_types();
    }

    /// Follows the cells of `notebook` from the first to the last, so that each has the names
    /// of the cells before it, and sends their errors.
    fn follow_cells(&mut self, notebook: &Uri) {
        let mut before = CellsBefore {
            session: self.session_beside(notebook),
            runs_file: false,
            has_statement: false,
        };
        for uri in self.notebooks.get(notebook).into_iter().flatten() {
            if let Some(cell) = self.documents.get_mut(uri) {
                before = cell.follow_cell(before);
            }
            if let Some(cell) = self.documents.get(uri) {
                self.publish_errors(uri, cell);
            }
        }
    }

    /// Tells an editor that shows the types to ask for them again.
    fn ask_for_types(&self) {
        if self.asks_again {
            let method = InlayHintRefreshRequest::METHOD.as_str().to_string();
            self.send(Request::new("types".to_string().into(), method, ()));
        }
    }

    /// Takes what the editor states in the first request `r`: whether it takes snippets
    /// and asks for types again,
    /// whether the columns of files are read, and its folders.
    fn take_options(&mut self, r: &Request) {
        let Ok((_, p)) = r.clone().extract::<InitializeParams>("initialize") else {
            return;
        };
        let documents = p.capabilities.text_document;
        let item = documents.and_then(|d| d.completion?.completion_item);
        self.takes_snippets = item.and_then(|i| i.snippet_support).unwrap_or(false);
        let hints = p.capabilities.workspace.and_then(|w| w.inlay_hint);
        self.asks_again = hints.and_then(|h| h.refresh_support).unwrap_or(false);
        let options = p.initialization_options;
        let is_on = |name| {
            let option = options.as_ref().and_then(|o| o.get(name)?.as_bool());
            option.unwrap_or(false)
        };
        self.reads = is_on("readColumns").then(Reads::default);
        self.takes_html = is_on("takesHtml");
        let folders = p.workspace_folders_initialize_params.workspace_folders;
        let folders = match folders {
            Some(WorkspaceFolders::WorkspaceFolderList(folders)) => folders,
            _ => Vec::new(),
        };
        self.folders = folders.iter().filter_map(|f| path_of(&f.uri)).collect();
    }

    /// The session that follows the document `uri`: its paths begin where the extension
    /// opens a terminal, in the folder of the editor that holds it, or else in the first
    /// one, or else beside it.
    fn session_of(&self, uri: &Uri) -> Session {
        let session = self.session.clone();
        let own = path_of(uri);
        let holds = |f: &&PathBuf| own.as_ref().is_some_and(|p| p.starts_with(f));
        let folder = self
            .folders
            .iter()
            .filter(holds)
            .max_by_key(|f| f.as_os_str().len());
        let folder = folder.or(self.folders.first()).cloned();
        let folder = folder.or_else(|| Some(own.as_ref()?.parent()?.to_path_buf()));
        self.session_in(session, folder)
    }

    /// The session that follows the cells of `notebook`: its paths begin beside the notebook,
    /// where Jupyter starts the kernel.
    fn session_beside(&self, notebook: &Uri) -> Session {
        let own = path_of(notebook).and_then(|p| Some(p.parent()?.to_path_buf()));
        self.session_in(self.session.clone(), own.or(self.folders.first().cloned()))
    }

    fn session_in(&self, session: Session, folder: Option<PathBuf>) -> Session {
        match (&self.reads, folder) {
            (Some(reads), Some(folder)) => session.with_files(reads.in_folder(folder)),
            _ => session,
        }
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
        const FORMAT: &str = DocumentFormattingRequest::METHOD.as_str();
        const FORMAT_RANGE: &str = DocumentRangeFormattingRequest::METHOD.as_str();
        const FORMAT_TYPED: &str = DocumentOnTypeFormattingRequest::METHOD.as_str();
        const TYPES: &str = InlayHintRequest::METHOD.as_str();
        // A request of r8's own: the names of the functions, or the page of the help of
        // the one that `function` names or that stands at `position` in `textDocument`.
        const HELP: &str = "r8/help";
        // A request of r8's own: what the text of `textDocument` gives in the place of the open
        // document, which stays as it is. It takes the parameters of the notification that opens
        // a document. With `hidden_values`, an array of texts, the answer hides the values of the
        // text, and `hidden_values` are those that the marks before stand for.
        const ANALYZE: &str = "r8/analyze";
        // A request of r8's own: `text` with the `hidden_values` in the place of their marks.
        const RESTORE: &str = "r8/restore";
        // Requests of r8's own about the script `textDocument`: its blocks `metadata` and `args`;
        // the edits that give `metadata` the `fields`; and those that write the date `today` for
        // a save in place of `saved_text`.
        const PARTS: &str = "r8/scriptParts";
        const EDIT_METADATA: &str = "r8/editMetadata";
        const DATE_UPDATED: &str = "r8/dateUpdated";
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
                let help = open(p.text_document)
                    .and_then(|d| writing::hover(d, p.position, self.takes_html));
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
                let fixes = document.map(|d| fixes::fixes(d, d.failures(), &p));
                Response::new_ok(id, fixes)
            }),
            FORMAT => r
                .extract(FORMAT)
                .map(|(id, p): (_, DocumentFormattingParams)| {
                    Response::new_ok(id, open(p.text_document).and_then(format::whole))
                }),
            FORMAT_RANGE => {
                r.extract(FORMAT_RANGE)
                    .map(|(id, p): (_, DocumentRangeFormattingParams)| {
                        let edits = open(p.text_document).and_then(|d| format::part(d, p.range));
                        Response::new_ok(id, edits)
                    })
            }
            FORMAT_TYPED => {
                r.extract(FORMAT_TYPED)
                    .map(|(id, p): (_, DocumentOnTypeFormattingParams)| {
                        let edits =
                            open(p.text_document).and_then(|d| format::typed(d, p.position, &p.ch));
                        Response::new_ok(id, edits)
                    })
            }
            TYPES => r.extract(TYPES).map(|(id, p): (_, InlayHintParams)| {
                Response::new_ok(id, open(p.text_document).map(|d| hints::hints(d, p.range)))
            }),
            HELP => {
                let of = |name| r.params.get(name);
                let help = match (of("function"), of("position")) {
                    (None, None) => {
                        let session = &self.session;
                        let functions = session.function_helps().chain(session.topic_helps());
                        let functions =
                            functions.map(|h| json!({"name": h.function, "about": h.about}));
                        let functions: Vec<_> = functions.collect();
                        return Response::new_ok(id, json!({"functions": functions}));
                    }
                    (Some(name), _) if name == "" => {
                        let html = help::list(
                            self.session
                                .function_helps()
                                .chain(self.session.topic_helps()),
                        );
                        return Response::new_ok(id, json!({"html": html}));
                    }
                    (Some(name), _) => {
                        let name = name.as_str().unwrap_or_default();
                        if let Some((name, html)) = help::topic(name) {
                            return Response::new_ok(id, json!({"name": name, "html": html}));
                        }
                        self.session.function_help(name)
                    }
                    _ => match r.extract(HELP) {
                        Ok((_, p)) => {
                            let p: TextDocumentPositionParams = p;
                            open(p.text_document).and_then(|d| writing::function_at(d, p.position))
                        }
                        Err(e) => return refused(id, ErrorCode::InvalidParams, e.to_string()),
                    },
                };
                let help = help.map(|h| json!({"name": h.function, "html": help::page(&h)}));
                return Response::new_ok(id, help);
            }
            PARTS | EDIT_METADATA | DATE_UPDATED => {
                let uri = r.params["textDocument"]["uri"].as_str().unwrap_or_default();
                let text = |name: &str| r.params[name].as_str().unwrap_or_default();
                let answer = self
                    .documents
                    .get(&Uri(uri.into()))
                    .map(|d| match &*r.method {
                        PARTS => parts::parts(d),
                        EDIT_METADATA => parts::edited_metadata(d, &r.params["fields"]),
                        _ => parts::updated_date(d, text("saved_text"), text("today")),
                    });
                return Response::new_ok(id, answer);
            }
            RESTORE => {
                let text = r.params["text"].as_str().unwrap_or_default();
                let values = analysis::texts(&r.params["hidden_values"]);
                return Response::new_ok(id, analysis::restored(text, &values));
            }
            ANALYZE => {
                let values = r.params.get("hidden_values").map(analysis::texts);
                r.extract(ANALYZE)
                    .map(|(id, p): (_, DidOpenTextDocumentParams)| {
                        let d = p.text_document;
                        let session = || self.session_of(&d.uri);
                        let mut document = Document::new(d.text, d.version, session());
                        // The first pass has a browser read the files that the text names.
                        if self.reads.is_some() {
                            document.follow(session());
                        }
                        let answer = match values {
                            Some(values) => {
                                analysis::analyze_with_hidden_values(&document, &session(), values)
                            }
                            None => analysis::analyze(&document),
                        };
                        Response::new_ok(id, answer)
                    })
            }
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
        const OPEN_CELLS: &str = DidOpenNotebookDocumentNotification::METHOD.as_str();
        const CHANGE_CELLS: &str = DidChangeNotebookDocumentNotification::METHOD.as_str();
        const CLOSE_CELLS: &str = DidCloseNotebookDocumentNotification::METHOD.as_str();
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
                self.close(uri);
            }),
            OPEN_CELLS => n
                .extract(OPEN_CELLS)
                .map(|p: DidOpenNotebookDocumentParams| {
                    let d = p.notebook_document;
                    let cells = d.cells.into_iter().map(|c| c.document).collect();
                    self.notebooks.insert(d.uri.clone(), cells);
                    self.open_cells(p.cell_text_documents);
                    self.follow_cells(&d.uri);
                    self.ask_for_types();
                }),
            CHANGE_CELLS => n
                .extract(CHANGE_CELLS)
                .map(|p: DidChangeNotebookDocumentParams| {
                    if let Some(changes) = p.change.cells {
                        self.change_cells(&p.notebook_document.uri, changes);
                    }
                }),
            CLOSE_CELLS => n
                .extract(CLOSE_CELLS)
                .map(|p: DidCloseNotebookDocumentParams| {
                    self.notebooks.remove(&p.notebook_document.uri);
                    for cell in p.cell_text_documents {
                        self.close(cell.uri);
                    }
                }),
            _ => return,
        };
        if let Err(e) = taken {
            eprintln!("r8 could not read a message of the editor: {e}");
        }
    }

    /// Forgets the document `uri`, and takes its errors away.
    fn close(&mut self, uri: Uri) {
        self.documents.remove(&uri);
        self.publish(uri, None, Vec::new());
    }

    fn open_cells(&mut self, cells: Vec<TextDocumentItem>) {
        let cells = cells.into_iter();
        let cells = cells.map(|c| (c.uri, Document::cell(c.text, c.version)));
        self.documents.extend(cells);
    }

    /// Takes the changes of the cells of `notebook`: those added, removed, or moved, and the
    /// changes of their texts.
    fn change_cells(&mut self, notebook: &Uri, changes: NotebookDocumentCellChanges) {
        if changes.structure.is_none() && changes.text_content.is_none() {
            return;
        }
        if let Some(s) = changes.structure {
            if let Some(cells) = self.notebooks.get_mut(notebook) {
                let from = (s.array.start as usize).min(cells.len());
                let to = (from + s.array.delete_count as usize).min(cells.len());
                let added = s.array.cells.unwrap_or_default();
                cells.splice(from..to, added.into_iter().map(|c| c.document));
            }
            self.open_cells(s.did_open.unwrap_or_default());
            for cell in s.did_close.unwrap_or_default() {
                self.close(cell.uri);
            }
        }
        for c in changes.text_content.unwrap_or_default() {
            if let Some(cell) = (self.documents).get_mut(&c.document.text_document_identifier.uri) {
                *cell = cell.changed(c.document.version, c.changes);
            }
        }
        self.follow_cells(notebook);
        // The types of the cells after the one that changed can be others.
        self.ask_for_types();
    }

    /// Keeps `text` as that of the document `uri`, and sends its errors.
    fn read(&mut self, uri: Uri, version: i32, text: String) {
        let document = Document::new(text, version, self.session_of(&uri));
        self.publish_errors(&uri, &document);
        self.documents.insert(uri, document);
    }

    fn publish_errors(&self, uri: &Uri, document: &Document) {
        let errors = document.failures();
        let errors = errors.map(|f| diagnostic(document, f)).collect();
        self.publish(uri.clone(), Some(document.version()), errors);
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

    fn send(&self, message: impl Into<Message>) {
        // An editor that has gone takes no message.
        let _ = self.connection.sender.send(message.into());
    }
}

/// The time between two looks at the reads that run.
const BUSY: Duration = Duration::from_millis(25);

/// The refusal of the request `id`.
fn refused(id: RequestId, code: ErrorCode, told: String) -> Response {
    Response::new_err(id, code as i32, told)
}

/// What the server does, as the editor asks at the start.
fn initialized() -> InitializeResult {
    InitializeResult {
        capabilities: ServerCapabilities {
            text_document_sync: Some(TextDocumentSyncKind::Full.into()),
            notebook_document_sync: Some(
                NotebookDocumentSyncOptions {
                    notebook_selector: vec![
                        NotebookDocumentFilterWithCells {
                            notebook: None,
                            cells: vec![NotebookCellLanguage {
                                language: "r8".into(),
                            }],
                        }
                        .into(),
                    ],
                    save: None,
                }
                .into(),
            ),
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
            inlay_hint_provider: Some(true.into()),
            signature_help_provider: Some(SignatureHelpOptions {
                trigger_characters: Some(["(", ","].map(String::from).into()),
                ..SignatureHelpOptions::default()
            }),
            document_formatting_provider: Some(true.into()),
            document_range_formatting_provider: Some(true.into()),
            document_on_type_formatting_provider: Some(DocumentOnTypeFormattingOptions {
                first_trigger_character: "\n".into(),
                more_trigger_character: Some([")", "]", "}"].map(String::from).into()),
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
        severity: Some(match failure.error.severity {
            Severity::Error => DiagnosticSeverity::Error,
            _ => DiagnosticSeverity::Warning,
        }),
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
