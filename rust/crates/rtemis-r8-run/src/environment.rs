//! The environment variables that a program gets.

use std::collections::HashSet;
use std::ffi::{OsStr, OsString};

use rtemis_r8::diagnostic::workflow_step::HeldBack;

/// The variables that every program gets beside those of the language and of the libraries:
/// where programs, the home folder, and temporary files are.
const GIVEN: [&str; 5] = ["PATH", "HOME", "TMPDIR", "TMP", "TEMP"];

/// The variables by which the system, R, Python, and Perl find the libraries of a program,
/// which the modules of a cluster set.
const LIBRARY_PATHS: [&str; 8] = [
    "LD_LIBRARY_PATH",
    "DYLD_LIBRARY_PATH",
    "DYLD_FALLBACK_LIBRARY_PATH",
    "R_LIBS",
    "R_LIBS_USER",
    "R_LIBS_SITE",
    "PYTHONPATH",
    "PERL5LIB",
];

/// The variables that a terminal, a login, or a system sets for itself, which the message of a
/// failure leaves out.
const OF_TERMINAL: [&str; 28] = [
    "SHELL",
    "USER",
    "LOGNAME",
    "PWD",
    "OLDPWD",
    "SHLVL",
    "_",
    "TERM",
    "COLORTERM",
    "COLUMNS",
    "LINES",
    "CLICOLOR",
    "LSCOLORS",
    "LS_COLORS",
    "EDITOR",
    "VISUAL",
    "PAGER",
    "LESS",
    "LESSOPEN",
    "HOSTNAME",
    "HOST",
    "MAIL",
    "MANPATH",
    "INFOPATH",
    "DISPLAY",
    "WINDOWID",
    "COMMAND_MODE",
    "SECURITYSESSIONID",
];

/// The beginnings of the names of further ones.
const OF_TERMINAL_BEGIN: [&str; 14] = [
    "TERM_",
    "SSH_",
    "XDG_",
    "XPC_",
    "__CF",
    "DBUS_",
    "HIST",
    "ITERM_",
    "TMUX",
    "VSCODE_",
    "BASH_FUNC_",
    "LMOD_",
    "__LMOD_",
    "R8_",
];

/// The most names of variables that the message of a failure lists.
const LISTED: usize = 10;

/// `(names, printed) -> list`: the variables `names`, which a program did not get, as the
/// message of its failure lists them, where `printed` is what it printed as its errors. Those
/// that it names there stand first. Of the others, those that a terminal sets are left out, and
/// [`LISTED`] names at most are listed.
pub(crate) fn told(names: &[OsString], printed: &str) -> HeldBack {
    let is_part = |c: char| c.is_ascii_alphanumeric() || c == '_';
    let words: HashSet<&str> = printed.split(|c| !is_part(c)).collect();
    let is_of_terminal = |name: &str| {
        OF_TERMINAL.contains(&name) || OF_TERMINAL_BEGIN.iter().any(|b| name.starts_with(b))
    };
    let names = names.iter().map(|n| n.to_string_lossy().into_owned());
    let (mut told, rest): (Vec<String>, Vec<String>) =
        names.partition(|n| n != "_" && words.contains(&**n));
    let rest: Vec<String> = rest.into_iter().filter(|n| !is_of_terminal(n)).collect();
    let listed = LISTED.saturating_sub(told.len()).min(rest.len());
    let others = rest.len() - listed;
    told.extend(rest.into_iter().take(listed));
    HeldBack {
        names: told,
        others,
    }
}

/// Whether the variable `name` holds the folders of a program's libraries. A program gets
/// these variables, and a result can depend on them, so a record holds their values.
pub fn is_library_path(name: &OsStr) -> bool {
    LIBRARY_PATHS.iter().any(|n| name == *n)
}

/// Whether the variable `name` sets the language of a program: `LANG`, `LANGUAGE`, and each
/// name that begins with `LC_`. A program gets these variables, and the order in which
/// `sort` puts its lines depends on them, so the key of a step reads their values.
pub fn is_language(name: &OsStr) -> bool {
    name == "LANG" || name == "LANGUAGE" || name.as_encoded_bytes().starts_with(b"LC_")
}

/// The variables that a program gets, and the names of those that it does not.
#[derive(Debug, Clone, Default, PartialEq, Eq)]
pub struct Environment {
    /// The variables with their values, by their names in order.
    pub given: Vec<(OsString, OsString)>,
    /// The names of the caller's variables that the program does not get, in order.
    pub held_back: Vec<OsString>,
}

/// A variable that a call hands over by its name and that is not set.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct UnsetVariable {
    /// The variable's name.
    pub name: OsString,
}

impl Environment {
    /// The environment of a program among the caller's variables `own`: the short list
    /// that every program gets, the variables whose names `passed` holds, with their
    /// values in `own`, and `set`, whose values win over those of `own`.
    ///
    /// A name of `passed` that `own` lacks is refused, so that a program never runs
    /// without a variable that its call states.
    pub fn new(
        own: impl IntoIterator<Item = (OsString, OsString)>,
        set: &[(OsString, OsString)],
        passed: &[OsString],
    ) -> Result<Environment, UnsetVariable> {
        let mut given = set.to_vec();
        let mut held_back = Vec::new();
        let mut unset: Vec<&OsString> = passed.iter().collect();
        for (name, value) in own {
            unset.retain(|n| **n != name);
            if set.iter().any(|(n, _)| *n == name) {
                continue;
            }
            if is_given(&name) || passed.contains(&name) {
                given.push((name, value));
            } else {
                held_back.push(name);
            }
        }
        if let Some(name) = unset.first() {
            let name = (*name).clone();
            return Err(UnsetVariable { name });
        }
        given.sort();
        held_back.sort();
        Ok(Environment { given, held_back })
    }
}

/// Whether every program gets the variable `name`.
fn is_given(name: &OsStr) -> bool {
    GIVEN.iter().any(|n| name == *n) || is_language(name) || is_library_path(name)
}

#[cfg(test)]
mod tests {
    use super::*;

    fn pairs(of: &[(&str, &str)]) -> Vec<(OsString, OsString)> {
        of.iter().map(|(n, v)| (n.into(), v.into())).collect()
    }

    const OWN: &[(&str, &str)] = &[
        ("PATH", "/bin"),
        ("HF_TOKEN", "secret"),
        ("LC_ALL", "C"),
        ("LD_LIBRARY_PATH", "/opt/lib"),
        ("HOME", "/home"),
        ("OMP_NUM_THREADS", "8"),
        ("AWS_KEY", "secret"),
        ("PYTHONPATH", "/opt/python"),
        ("TZ", "UTC"),
    ];

    #[test]
    fn a_program_gets_the_short_list_and_what_its_call_names() {
        let set = pairs(&[("OMP_NUM_THREADS", "4"), ("MODE", "fast")]);
        let e = Environment::new(pairs(OWN), &set, &["HF_TOKEN".into()]).expect("all are set");
        let want = [
            ("HF_TOKEN", "secret"),
            ("HOME", "/home"),
            ("LC_ALL", "C"),
            ("LD_LIBRARY_PATH", "/opt/lib"),
            ("MODE", "fast"),
            ("OMP_NUM_THREADS", "4"),
            ("PATH", "/bin"),
            ("PYTHONPATH", "/opt/python"),
        ];
        assert_eq!(e.given, pairs(&want));
        assert_eq!(e.held_back, ["AWS_KEY", "TZ"]);
    }

    #[test]
    fn a_message_lists_the_variables_that_a_program_can_need() {
        let names = |of: &[&str]| -> Vec<OsString> { of.iter().map(OsString::from).collect() };
        let own = names(&["AWS_KEY", "SHELL", "SSH_TTY", "TERM", "TZ", "_"]);
        let list = told(&own, "a_b _ TERMS");
        assert_eq!(
            (list.names, list.others),
            (vec!["AWS_KEY".into(), "TZ".into()], 0)
        );
        // The program names one that a terminal sets.
        let list = told(&own, "error: $TERM is unknown; set TZ");
        assert_eq!(list.names, ["TERM", "TZ", "AWS_KEY"]);
        let many: Vec<String> = (10..30).map(|i| format!("A{i}")).collect();
        let many: Vec<&str> = many.iter().map(String::as_str).collect();
        let list = told(&names(&many), "no A29");
        assert_eq!((list.names.len(), list.others), (10, 10));
        assert_eq!(list.names[..2], ["A29", "A10"]);
    }

    #[test]
    fn a_variable_without_a_value_is_refused() {
        let passed = ["HF_TOKEN".into(), "S3_TOKEN".into()];
        let name = "S3_TOKEN".into();
        assert_eq!(
            Environment::new(pairs(OWN), &[], &passed),
            Err(UnsetVariable { name })
        );
    }
}
