//! The channel to the editor whose terminal holds the prompt: what each statement gave.
//!
//! The editor listens at a local address, a Unix socket or a named pipe of Windows, which it
//! gives in r8's environment beside a secret. The messages are notifications of JSON-RPC, as
//! the language server's. A thread writes them, so that no statement waits for the editor,
//! and without the two variables there is no thread and no message.

use std::io::{self, Read, Write};
use std::sync::mpsc::{Receiver, SyncSender, channel, sync_channel};
use std::time::Duration;

use lsp_server::{Message, Notification};
use rtemis_r8::diagnostic::Diagnostic;
use rtemis_r8::message::cut_text;
use rtemis_r8_lang::{SourceSpan, parse};
use rtemis_r8_shell::{Entry, Failure, Session, Sink, Value, message_text};
use serde_json::{Value as Json, json};

use crate::Terminal;

/// The variables of the editor's address, and of the secret that it gave this terminal.
const VARIABLES: [&str; 2] = ["R8_EDITOR_ADDRESS", "R8_EDITOR_SECRET"];
/// The messages that wait for the editor at most. Above them the channel closes.
const MOST_WAITING: usize = 64;
/// The bytes of a message at most. A longer one is left out.
const MOST_BYTES: usize = 64 << 20;
/// The columns of the line of a value at most.
const WIDEST: usize = 80;
/// How long the end of r8 waits for the messages that are not written yet.
const LAST_WAIT: Duration = Duration::from_secs(1);

/// The prompt's end of the channel, which does nothing where no editor listens.
pub struct Channel {
    queue: Option<SyncSender<Notification>>,
    /// Closes once every message is written.
    written: Receiver<()>,
    /// The number of the input that runs, from 1.
    input: usize,
    /// How many statements of the input have ended.
    ended: usize,
    /// The line of the value that the statement printed.
    line: String,
    /// The messages of the statement, as the prompt words them.
    messages: Vec<String>,
}

impl Channel {
    /// The channel to the editor that the environment names. Both variables leave the
    /// environment, so that no program that r8 starts reads them.
    ///
    /// # Safety
    ///
    /// No other thread of the program runs yet.
    pub unsafe fn open() -> Channel {
        let [address, secret] = VARIABLES.map(|name| {
            let value = std::env::var(name).ok().filter(|v| !v.is_empty());
            // SAFETY: the caller states that no other thread reads the environment.
            unsafe { std::env::remove_var(name) };
            value
        });
        Channel::to(address.zip(secret))
    }

    /// The channel to the editor at an address, which gave this secret.
    pub fn to(editor: Option<(String, String)>) -> Channel {
        let (done, written) = channel();
        let queue = editor.map(|(address, secret)| {
            let (queue, messages) = sync_channel(MOST_WAITING);
            std::thread::spawn(move || {
                write_to(&address, &secret, &messages);
                drop(done);
            });
            queue
        });
        Channel {
            queue,
            written,
            input: 0,
            ended: 0,
            line: String::new(),
            messages: Vec::new(),
        }
    }

    fn send(&mut self, method: &str, message: impl FnOnce() -> Json) {
        if let Some(queue) = &self.queue {
            let message = Notification::new(method.to_string(), message());
            if queue.try_send(message).is_err() {
                self.queue = None;
            }
        }
    }

    /// Tells that the input `text` runs. A command of the system's shell stays in r8, since
    /// it can hold a password.
    pub fn begin(&mut self, text: &str) {
        self.input += 1;
        self.ended = 0;
        self.clear();
        let input = self.input;
        if !text.trim_start().starts_with(';') {
            self.send("r8/input", || json!({"input": input, "text": text}));
        }
    }

    /// Tells that no statement of the input follows.
    pub fn end(&mut self) {
        let input = self.input;
        self.send("r8/ready", || json!({"input": input}));
    }

    /// Waits for the last messages, for [`LAST_WAIT`] at most.
    pub fn close(mut self) {
        if self.queue.take().is_some() {
            let _ = self.written.recv_timeout(LAST_WAIT);
        }
    }

    /// Tells what the statement at `at` of `text` gave, the last one in the log of `session`.
    fn gave(&mut self, session: &Session, text: &str, at: SourceSpan) {
        self.ended += 1;
        let entries = session.log().entries();
        if let (Some(entry), true) = (entries.last(), self.queue.is_some()) {
            let line = match entry.name().and_then(|n| session.get(n)) {
                Some(value) => line_of(value),
                None => std::mem::take(&mut self.line),
            };
            let mut told = self.told(entry, entries.len() - 1, &line);
            told["lines"] = lines(text, at);
            self.send("r8/statement", || told);
        }
        self.clear();
    }

    /// Tells the statements that the log of `session` holds from the position `from` on,
    /// those of a file, which stand in no line of the input.
    pub fn gained(&mut self, session: &Session, from: usize) {
        for (i, entry) in session.log().entries().iter().enumerate().skip(from) {
            let told = self.told(entry, i, "");
            self.send("r8/statement", || told);
        }
    }

    fn told(&self, entry: &Entry, position: usize, line: &str) -> Json {
        json!({
            "input": self.input,
            "state": "value",
            "text": line,
            "messages": self.messages,
            "name": entry.name(),
            "position": position,
            "reads": entry.reads(),
        })
    }

    /// Tells that the statement of `text` after those that ended gave no value: it `state`,
    /// `failed` or `stopped`, with `line` and the whole `message`. A text that is not
    /// written right has no statement, and its error stands at `at`.
    pub fn broke(
        &mut self,
        text: &str,
        state: &str,
        line: &str,
        message: &str,
        at: Option<SourceSpan>,
    ) {
        self.messages.push(message.to_string());
        let statement = parse(text)
            .ok()
            .and_then(|s| s.statements().get(self.ended).map(|s| s.span()));
        let told = json!({
            "input": self.input,
            "state": state,
            "text": line,
            "messages": self.messages,
            "lines": statement.or(at).map(|at| lines(text, at)),
            "reads": [],
        });
        self.send("r8/statement", || told);
        self.clear();
    }

    /// Tells the error that ended `text`.
    pub fn failed(&mut self, text: &str, failure: &Failure) {
        let error = &failure.error;
        let whole = message_text(error);
        self.broke(text, "failed", &error.headline, &whole, Some(failure.at));
    }

    fn clear(&mut self) {
        self.line.clear();
        self.messages.clear();
    }
}

/// The first and the last line of the part `at` of `text`, from 0.
fn lines(text: &str, at: SourceSpan) -> Json {
    let line = |end: u32| text[..end as usize].matches('\n').count();
    json!([line(at.start), line(at.end)])
}

/// The value as the line of a binding prints it, or the first line of that, cut at
/// [`WIDEST`].
fn line_of(value: &Value) -> String {
    let line = value.summary();
    cut_text(line.lines().next().unwrap_or_default(), WIDEST)
}

/// The terminal, whose statements the editor learns as well.
pub struct Told<'a> {
    pub terminal: Terminal,
    pub channel: &'a mut Channel,
    /// The text that runs.
    pub text: &'a str,
}

impl Sink for Told<'_> {
    fn value(&mut self, value: &Value, at: SourceSpan) {
        self.terminal.value(value, at);
        if self.channel.queue.is_some() {
            self.channel.line = line_of(value);
        }
    }

    fn binding(&mut self, line: &Diagnostic, at: SourceSpan) {
        self.terminal.binding(line, at);
    }

    fn message(&mut self, message: &Diagnostic, at: SourceSpan) {
        self.terminal.message(message, at);
        self.channel.messages.push(message_text(message));
    }

    fn ended(&mut self, session: &Session, at: SourceSpan) {
        self.channel.gave(session, self.text, at);
    }
}

/// Writes each of `messages` to the editor at `address`. An editor that has closed the
/// connection, as at a reload of its window, is asked again at each message.
fn write_to(address: &str, secret: &str, messages: &Receiver<Notification>) {
    let hello = json!({
        "secret": secret,
        "version": env!("CARGO_PKG_VERSION"),
        "process": std::process::id(),
    });
    let hello = Notification::new("r8/hello".to_string(), hello);
    let connected = || {
        let mut stream = connect(address)?;
        write(&mut stream, hello.clone())?;
        Ok::<_, io::Error>(stream)
    };
    let mut stream = connected().ok();
    for message in messages {
        let is_written = |stream: &mut Option<_>| {
            let stream = stream.as_mut();
            stream.is_some_and(|s| write(s, message.clone()).is_ok())
        };
        if !is_written(&mut stream) {
            stream = connected().ok();
            if !is_written(&mut stream) {
                stream = None;
            }
        }
    }
}

fn write(stream: &mut impl Write, message: Notification) -> io::Result<()> {
    let mut bytes = Vec::new();
    Message::Notification(message).write(&mut bytes)?;
    match bytes.len() <= MOST_BYTES {
        true => stream.write_all(&bytes),
        false => Ok(()),
    }
}

/// Connects where the socket's folder is the user's alone. In any other folder, another
/// user could listen in the editor's place.
#[cfg(unix)]
fn connect(address: &str) -> io::Result<impl Read + Write + use<>> {
    use std::os::unix::fs::MetadataExt;

    unsafe extern "C" {
        safe fn geteuid() -> u32;
    }
    let folder = std::path::Path::new(address).parent();
    let folder = folder
        .ok_or(io::ErrorKind::InvalidInput)?
        .symlink_metadata()?;
    if !folder.is_dir() || folder.uid() != geteuid() || folder.mode() & 0o077 != 0 {
        return Err(io::ErrorKind::PermissionDenied.into());
    }
    std::os::unix::net::UnixStream::connect(address)
}

#[cfg(windows)]
fn connect(address: &str) -> io::Result<impl Read + Write + use<>> {
    std::fs::File::options()
        .read(true)
        .write(true)
        .open(address)
}

#[cfg(unix)]
#[cfg(test)]
mod tests {
    use std::io::BufReader;
    use std::os::unix::fs::PermissionsExt;
    use std::os::unix::net::{UnixListener, UnixStream};
    use std::path::PathBuf;
    use std::sync::Arc;

    use rtemis_r8::ir::build::call;
    use rtemis_r8::ir::{ColumnDef, FieldPath, FieldType, Logic, Operator, RuleDef, TypeDef};
    use rtemis_r8::ir::{FieldDef, TableDef};
    use rtemis_r8::metadata::TableMetadata;
    use rtemis_r8::name::{Name, QualifiedName};
    use rtemis_r8::registry::Registry;
    use rtemis_r8::table::owned::{ConvertOptions, OwnedColumn, Settings, Table};

    use super::*;
    use crate::prompt::enter;
    use crate::system::System;

    /// The folder and the socket of an editor, and a channel to it.
    struct Editor {
        folder: PathBuf,
        listener: UnixListener,
        channel: Channel,
        session: Session,
    }

    impl Editor {
        fn new(name: &str) -> Editor {
            let folder = std::env::temp_dir().join(format!("r8-{name}-{}", std::process::id()));
            let _ = std::fs::remove_dir_all(&folder);
            std::fs::create_dir_all(&folder).expect("a folder");
            let own = std::fs::Permissions::from_mode(0o700);
            std::fs::set_permissions(&folder, own).expect("the folder's mode");
            let address = folder.join("r8");
            let listener = UnixListener::bind(&address).expect("a socket");
            let address = address.display().to_string();
            Editor {
                channel: Channel::to(Some((address, "s".to_string()))),
                folder,
                listener,
                session: Session::new(),
            }
        }

        /// The connection of r8, after its first message.
        fn connection(&self) -> BufReader<UnixStream> {
            let (stream, _) = self.listener.accept().expect("a connection");
            let mut stream = BufReader::new(stream);
            let (method, hello) = next(&mut stream);
            assert_eq!((&*method, &hello["secret"]), ("r8/hello", &json!("s")));
            assert_eq!(hello["process"], std::process::id());
            stream
        }

        fn enter(&mut self, text: &str) {
            let mut system = System::default();
            assert!(enter(
                &mut self.session,
                &mut system,
                &mut self.channel,
                text
            ));
        }
    }

    impl Drop for Editor {
        fn drop(&mut self) {
            let _ = std::fs::remove_dir_all(&self.folder);
        }
    }

    fn next(stream: &mut BufReader<UnixStream>) -> (String, Json) {
        match Message::read(stream) {
            Ok(Some(Message::Notification(n))) => (n.method, n.params),
            other => panic!("a notification, not {other:?}"),
        }
    }

    /// The statements of the next input, whose number and text come first.
    fn statements(stream: &mut BufReader<UnixStream>, input: usize, text: &str) -> Vec<Json> {
        let told = json!({"input": input, "text": text});
        assert_eq!(next(stream), ("r8/input".to_string(), told));
        let mut of = Vec::new();
        loop {
            match next(stream) {
                (method, told) if method == "r8/statement" => of.push(told),
                (method, told) => {
                    assert_eq!((&*method, told), ("r8/ready", json!({"input": input})));
                    return of;
                }
            }
        }
    }

    /// The state, the text, the lines, the name, and the statements read.
    fn brief(told: &Json) -> String {
        let of = |name: &str| told[name].to_string().replace('"', "");
        ["state", "text", "lines", "name", "position", "reads"]
            .map(of)
            .join(" | ")
    }

    #[test]
    fn an_editor_learns_what_each_statement_gave() {
        let mut editor = Editor::new("channel");
        let mut stream = editor.connection();
        let file = editor.folder.join("clean.r8");
        std::fs::write(&file, "b = 2\nc = [@b, 3]\n").expect("a file");
        let run = format!(":run \"{}\"", file.display());
        let long = "labs = [\n  1, 2\n]\n@a + 1\n@d\na = 5";
        for text in ["a = 1", long, "a = [1,", &run, "@a + @b", "; true", "a = )"] {
            editor.enter(text);
        }
        let told = |stream: &mut _, input, text: &str| -> Vec<String> {
            let of = statements(stream, input, text);
            of.iter().map(brief).collect()
        };
        assert_eq!(
            told(&mut stream, 1, "a = 1"),
            ["value | 1 | [0,0] | a | 0 | []"]
        );
        let given = told(&mut stream, 2, long);
        assert_eq!(given[0], "value | 2 values | [0,2] | labs | 1 | []");
        assert_eq!(given[1], "value | 2 | [3,3] | null | 2 | [0]");
        assert!(given[2].starts_with("failed | `d` must name"), "{given:?}");
        assert!(
            given[2].ends_with(" | [4,4] | null | null | []"),
            "{given:?}"
        );
        assert_eq!(given.len(), 3);
        assert!(told(&mut stream, 3, "a = [1,")[0].starts_with("failed | "));
        // The statements of a file have no line, and keep the positions right.
        assert_eq!(
            told(&mut stream, 4, &run),
            [
                "value |  | null | b | 3 | []",
                "value |  | null | c | 4 | [3]"
            ]
        );
        assert_eq!(
            told(&mut stream, 5, "@a + @b"),
            ["value | 3 | [0,0] | null | 5 | [0,3]"]
        );
        // The command of the system's shell is not told.
        let ready = ("r8/ready".to_string(), json!({"input": 6}));
        assert_eq!(next(&mut stream), ready);
        assert_eq!(told(&mut stream, 7, "a = )").len(), 1);
    }

    /// A statement gives the counts of a table and no cell of it, and its error
    /// withholds a sensitive value.
    #[test]
    fn no_message_holds_a_cell_or_a_sensitive_value() {
        let mut editor = Editor::new("channel-sensitive");
        let mut stream = editor.connection();
        let file = editor.folder.join("doses.r8d");
        sensitive().write_file(&file, false).expect("a file");
        let read = format!("doses = read(\"{}\")", file.display());
        for text in [&*read, "doses", "doses |> set({dose: dose - 7000.5})"] {
            editor.enter(text);
        }
        let first = statements(&mut stream, 1, &read);
        let second = statements(&mut stream, 2, "doses");
        let third = statements(&mut stream, 3, "doses |> set({dose: dose - 7000.5})");
        assert_eq!(first[0]["text"], "1 row, 1 column");
        assert_eq!(second[0]["text"], "1 row, 1 column");
        assert_eq!(third[0]["state"], "failed");
        let all = json!([first, second, third]).to_string();
        assert!(all.contains("<sensitive>"), "{all}");
        assert!(!all.contains("7007") && !all.contains("6.75"), "{all}");
    }

    /// A table of one sensitive dose, 7007.25, whose type takes doses above 10.
    fn sensitive() -> Table {
        let dose = FieldPath::new(&["dose"]).expect("a name");
        let low = call(Operator::Gt, vec![Logic::Path(dose), Logic::Integer(10)]);
        let mut field = FieldDef::new(
            Name::new("dose").unwrap(),
            FieldType::Double(Default::default()),
        );
        field.sensitive = true;
        let def = TypeDef::Table(Arc::new(TableDef {
            name: Name::new("Doses").unwrap(),
            description: String::new(),
            version: 1,
            columns: vec![ColumnDef::new(field)],
            open: false,
            rules: vec![RuleDef {
                id: None,
                invariant: low,
                when: None,
                description: None,
                inherited_from: None,
            }],
            extensions: Default::default(),
        }));
        let registry = Registry::new();
        registry
            .declare_type(&Name::new("t").unwrap(), def)
            .unwrap();
        let columns = vec![OwnedColumn::Double(vec![7007.25].into())];
        let names = Arc::new(["dose"].into_iter().collect());
        let raven = Table::new(1, names, columns, Arc::new(TableMetadata::empty(1))).unwrap();
        let to = registry.table_type(&QualifiedName::parse("t::Doses").unwrap());
        let options = ConvertOptions::default();
        let made = raven.convert(&to.unwrap(), &options, &Settings::default());
        made.unwrap().0
    }

    /// A window that is loaded again closes the connection and listens at the address again.
    #[test]
    fn an_editor_that_comes_back_learns_the_next_statement() {
        let mut editor = Editor::new("channel-again");
        drop(editor.connection());
        editor.enter("a = 1");
        let mut stream = editor.connection();
        assert_eq!(statements(&mut stream, 1, "a = 1").len(), 1);
        editor.enter("@a");
        assert_eq!(statements(&mut stream, 2, "@a").len(), 1);
    }

    /// A folder that another user can enter, or a link to one, holds no editor of the user.
    #[test]
    fn a_folder_that_others_enter_has_no_channel() {
        let editor = Editor::new("channel-open");
        let address = |folder: &std::path::Path| folder.join("r8").display().to_string();
        assert!(connect(&address(&editor.folder)).is_ok());
        let link = editor.folder.join("link");
        std::os::unix::fs::symlink(&editor.folder, &link).expect("a link");
        assert!(connect(&address(&link)).is_err());
        for mode in [0o777, 0o711, 0o770] {
            let open = std::fs::Permissions::from_mode(mode);
            std::fs::set_permissions(&editor.folder, open).expect("the folder's mode");
            let refused = connect(&address(&editor.folder)).err().map(|e| e.kind());
            assert_eq!(refused, Some(io::ErrorKind::PermissionDenied), "{mode:o}");
        }
        assert!(connect("/tmp/r8-of-none").is_err());
    }

    /// Statements run on where the editor takes no message, and r8 ends within its wait.
    #[test]
    fn no_statement_waits_for_the_editor() {
        let mut editor = Editor::new("channel-slow");
        let _stream = editor.connection();
        let text = format!("a = 1 # {}", "x".repeat(200_000));
        for _ in 0..MOST_WAITING {
            editor.enter(&text);
        }
        assert!(editor.channel.queue.is_none());
        let channel = std::mem::replace(&mut editor.channel, Channel::to(None));
        let began = std::time::Instant::now();
        channel.close();
        assert!(began.elapsed() < LAST_WAIT * 2);
    }
}
