//! The programs of a step as one line of the system shell, which a user can start by hand.
//!
//! The line holds for sh, bash, and zsh: a word with a character that one of them reads as more
//! than itself stands in single quotes, where no character but the quote has a meaning.

use std::path::PathBuf;

use super::KEYWORDS;

/// A program of a line.
#[derive(Debug, Clone, PartialEq)]
pub struct ShellCommand<'a> {
    /// Its name.
    pub program: &'a str,
    /// Its arguments, in order; `None` for one whose value a record withholds.
    pub arguments: Vec<Option<String>>,
    /// The variables that the call sets, each with its value; `None` for one that a record
    /// withholds.
    pub env: Vec<(&'a str, Option<String>)>,
}

/// The programs of a step as a user starts them in a terminal: the folder in which they work,
/// and their line.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct TerminalLine {
    /// The whole path of the folder.
    pub folder: PathBuf,
    /// The line, as [`shell_line()`] writes it.
    pub line: String,
    /// Whether the line withholds a value, so that it does not run as it stands.
    pub is_withheld: bool,
}

impl TerminalLine {
    /// The command that goes to the folder, and the line.
    pub(crate) fn commands(&self) -> [String; 2] {
        let folder = self.folder.to_string_lossy();
        [format!("cd {}", word(&folder, false)), self.line.clone()]
    }
}

/// What stands in a line for a value that a record withholds.
pub(crate) const WITHHELD: &str = "<withheld>";

/// `(programs, stdin, stdout) -> line`: the pipe of `programs`, whose first one reads the file
/// `stdin` and whose last one prints into the file `stdout`. A line with a value that a record
/// withholds holds [`WITHHELD`] in its place, and does not run as it stands.
pub fn shell_line(
    programs: &[ShellCommand<'_>],
    stdin: Option<&str>,
    stdout: Option<&str>,
) -> String {
    let value = |x: &Option<String>| {
        x.as_deref()
            .map_or_else(|| WITHHELD.to_string(), |x| word(x, false))
    };
    let mut line = String::new();
    for (i, p) in programs.iter().enumerate() {
        if i > 0 {
            line += " | ";
        }
        for (name, x) in &p.env {
            line += &format!("{name}={} ", value(x));
        }
        line += &word(p.program, true);
        for x in &p.arguments {
            line.push(' ');
            line += &value(x);
        }
        if let Some(file) = stdin.filter(|_| i == 0) {
            line += &format!(" < {}", word(file, false));
        }
    }
    if let Some(file) = stdout {
        line += &format!(" > {}", word(file, false));
    }
    line
}

/// `text` as one word. A shell reads a first word that is one of its own, such as `if`, or that
/// holds `=`, in another way than as a program, and zsh reads a word after `=` as a program.
fn word(text: &str, is_program: bool) -> String {
    let is_plain = |c: char| c.is_ascii_alphanumeric() || "_@%+:,./-=".contains(c);
    let is_own = is_program && (KEYWORDS.contains(&text) || text == "time" || text.contains('='));
    match !text.is_empty() && !text.starts_with('=') && text.chars().all(is_plain) && !is_own {
        true => text.to_string(),
        false => format!("'{}'", text.replace('\'', r"'\''")),
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    fn program<'a>(program: &'a str, arguments: &[&str]) -> ShellCommand<'a> {
        ShellCommand {
            program,
            arguments: arguments.iter().map(|x| Some(x.to_string())).collect(),
            env: Vec::new(),
        }
    }

    #[test]
    fn a_pipe_is_one_line() {
        let mut bwa = program("bwa", &["mem", "/data/study/ref.fa"]);
        bwa.env = vec![("THREADS", Some("4".into())), ("NOTE", Some("a b".into()))];
        let sort = program("samtools", &["sort", "-"]);
        assert_eq!(
            shell_line(&[bwa, sort], Some("/data/s 1.fq"), Some("s1.bam")),
            "THREADS=4 NOTE='a b' bwa mem /data/study/ref.fa < '/data/s 1.fq' | samtools sort - > s1.bam"
        );
        assert_eq!(shell_line(&[program("ls", &[])], None, None), "ls");
    }

    #[test]
    fn a_withheld_value_leaves_no_trace() {
        let mut fetch = program("fetch", &["-k"]);
        fetch.arguments.push(None);
        fetch.env.push(("KEY", None));
        let line = shell_line(&[fetch], None, None);
        assert_eq!(line, "KEY=<withheld> fetch -k <withheld>");
    }

    #[test]
    fn a_word_is_quoted_where_a_shell_reads_more_in_it() {
        for plain in [
            "-o",
            "s1.bam",
            "/data/a-b",
            "--threads=4",
            "a:b,c",
            "50%",
            "é",
        ] {
            let is_ascii = plain.is_ascii();
            assert_eq!(word(plain, false) == plain, is_ascii, "{plain}");
        }
        assert_eq!(word("", false), "''");
        assert_eq!(word("it's", false), r"'it'\''s'");
        assert_eq!(word("=ls", false), "'=ls'");
        for own in ["if", "time", "a=b"] {
            assert_eq!(word(own, true), format!("'{own}'"));
            assert_eq!(word(own, false), own);
        }
    }

    /// Each shell gives a program the arguments and the variable that r8 would.
    #[cfg(unix)]
    #[test]
    fn each_shell_reads_the_arguments_as_they_are() {
        let hard = [
            "", " ", "a  b", "it's", "\"", "\\", "\\n", "a\nb\n", "\t", "$HOME", "`ls`", "$(ls)",
            "*", "?", "[a]", "{a,b}", "~", "~/a", "!!", "#a", "a;b", "a&b", "a|b", "<a", ">a",
            "=ls", "a=b", "(a)", "^a", "é", "%1", "-n",
        ];
        // `env` prints the variable, and `printf` ends each argument with a byte 0.
        let mut arguments = vec!["%s\\0"];
        arguments.extend(hard);
        let print = program("printf", &arguments);
        let mut variable = program("printenv", &["R8_NOTE"]);
        let value = "it's a\n$HOME";
        variable.env = vec![("R8_NOTE", Some(value.into()))];
        let lines = [&print, &variable].map(|p| shell_line(std::slice::from_ref(p), None, None));
        let mut ran = 0;
        for shell in ["sh", "bash", "zsh"] {
            let run = |line: &str| {
                let out = std::process::Command::new(shell)
                    .args(["-c", line])
                    .output();
                String::from_utf8(out.ok()?.stdout).ok()
            };
            // A system can lack bash and zsh.
            let Some(printed) = run(&lines[0]) else {
                continue;
            };
            let found: Vec<&str> = printed.split_terminator('\0').collect();
            assert_eq!(found, hard, "{shell}");
            assert_eq!(run(&lines[1]), Some(format!("{value}\n")), "{shell}");
            ran += 1;
        }
        assert!(ran > 0);
    }
}
