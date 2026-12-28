//! The environment variables that a program gets.

use std::ffi::{OsStr, OsString};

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
    fn a_variable_without_a_value_is_refused() {
        let passed = ["HF_TOKEN".into(), "S3_TOKEN".into()];
        let name = "S3_TOKEN".into();
        assert_eq!(
            Environment::new(pairs(OWN), &[], &passed),
            Err(UnsetVariable { name })
        );
    }
}
