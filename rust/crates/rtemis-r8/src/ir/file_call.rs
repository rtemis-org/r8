//! The default of a parameter of a workflow of the type of a file or of a directory: the
//! call that makes the value, `File("plot.R")` or `Directory("runs")`, over constants.
//!
//! The declaration holds the arguments of the call as a [`Literal::Record`], and its digest
//! reads them: a path as it is written, and none of the contents. A host makes the value at
//! each call that omits the argument.

use super::files::{FileFault, SECONDARY_FILES, list_faults, sorted};
use super::literal::Literal;
use super::types::{CharacterType, FieldType};
use crate::access::Access;
use crate::diagnostic::call::{CallExpr, call};
use crate::problem::Syntax;
use crate::rules::NoLookup;
use crate::tree::Tree;

const PATH: &str = "path";

/// The arguments of the call that makes a file or a directory.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct FileCall {
    /// The path as the declaration writes it. A host reads a relative one from the folder of
    /// the text that declares the workflow.
    pub path: Box<str>,
    /// The endings of the files beside it, in the order of their bytes. A directory has none.
    pub secondary_files: Box<[Box<str>]>,
}

/// Why a default is no call that makes a value of its type.
#[derive(Debug, Clone, PartialEq)]
pub enum CallFault {
    /// A string, which the call takes as its path.
    Text(Box<str>),
    /// Another value or another call, by its kind or its text.
    NotCall(String),
    /// An argument that the call does not take, by its name or its text.
    Unknown(String),
    /// An argument given twice.
    Twice(&'static str),
    /// No path, or one that is no string or no constant.
    Path,
    /// `secondary_files` that are no strings or no constants.
    Endings,
    /// An ending that is refused.
    Ending(FileFault),
    /// A secondary file that the type requires and the call leaves out: the whole call.
    Without(FileCall),
}

fn is_directory(ty: &FieldType) -> bool {
    matches!(ty, FieldType::Directory { .. })
}

/// The strings of `v`, one string or several; `None` for any other value.
fn strings<'a, A: Access<'a>>(v: A) -> Option<Box<[Box<str>]>> {
    let one = FieldType::Character(CharacterType::default());
    if let Ok(Literal::Character(t)) = Literal::of(v, &one, &NoLookup) {
        return Some([t].into());
    }
    let many = FieldType::Vec {
        element: Box::new(one),
        min_length: None,
        max_length: None,
        unique: false,
    };
    let Ok(Literal::List(items)) = Literal::of(v, &many, &NoLookup) else {
        return None;
    };
    let items = items.into_iter().map(|x| match x {
        Literal::Character(t) => Some(t),
        _ => None,
    });
    items.collect()
}

/// The refusal of a default, with the argument of the call at fault, from 0.
type Refused = (Option<usize>, CallFault);

impl FileCall {
    /// `(type, literal) -> call`: the call that the default `l` of a parameter of the type
    /// `ty` holds; `None` for every other type and every other literal.
    pub fn of(ty: &FieldType, l: &Literal) -> Option<FileCall> {
        let (true, Literal::Record(members)) = (FileCall::is_of(ty), l) else {
            return None;
        };
        let string = |l: &Literal| match l {
            Literal::Character(t) => Some(t.clone()),
            _ => None,
        };
        let (path, secondary_files) = match &**members {
            [(p, path)] if **p == *PATH => (string(path)?, [].into()),
            [(p, path), (e, Literal::List(endings))]
                if **p == *PATH && **e == *SECONDARY_FILES && !endings.is_empty() =>
            {
                (
                    string(path)?,
                    endings.iter().map(string).collect::<Option<_>>()?,
                )
            }
            _ => return None,
        };
        Some(FileCall {
            path,
            secondary_files,
        })
    }

    /// Whether `ty` is the type of a file or of a directory.
    pub(crate) fn is_of(ty: &FieldType) -> bool {
        matches!(ty, FieldType::File { .. } | FieldType::Directory { .. })
    }

    pub(crate) fn literal(&self) -> Literal {
        let text = |t: &str| Literal::Character(t.into());
        let mut members = vec![(PATH.into(), text(&self.path))];
        if !self.secondary_files.is_empty() {
            let endings = self.secondary_files.iter().map(|e| text(e)).collect();
            members.push((SECONDARY_FILES.into(), Literal::List(endings)));
        }
        Literal::Record(members.into())
    }

    /// `(type, function, arguments, text) -> call`: the call `text` of `function`, each
    /// argument with its name and its value, `None` for one that is no constant.
    pub(crate) fn from_call<'a, A: Access<'a>>(
        ty: &FieldType,
        function: &str,
        args: &[(Option<String>, Option<A>)],
        text: &str,
    ) -> Result<FileCall, Refused> {
        let name = function.strip_prefix("R8::").unwrap_or(function);
        let (own, takes): (_, &[&'static str]) = match is_directory(ty) {
            true => ("Directory", &[PATH]),
            false => ("File", &[PATH, SECONDARY_FILES]),
        };
        if name != own {
            return Err((None, CallFault::NotCall(format!("`{text}`"))));
        }
        let mut at: [Option<usize>; 2] = [None; 2];
        let named = |k: &str| takes.iter().position(|t| *t == k);
        // The arguments with names first: the others take the places that remain.
        let given = |has_name: bool| {
            let args = args.iter().enumerate();
            args.filter(move |(_, (n, _))| n.is_some() == has_name)
        };
        for (i, (name, _)) in given(true).chain(given(false)) {
            let place = match name {
                Some(k) => named(k).ok_or_else(|| CallFault::Unknown(format!("`{k}`"))),
                None => ((0..takes.len()).find(|k| at[*k].is_none()))
                    .ok_or_else(|| CallFault::Unknown(format!("argument {}", i + 1))),
            };
            let place = place.map_err(|f| (Some(i), f))?;
            if at[place].replace(i).is_some() {
                return Err((Some(i), CallFault::Twice(takes[place])));
            }
        }
        let read = |k: usize| at[k].map(|i| (i, args[i].1.and_then(strings)));
        let path = match read(0) {
            Some((_, Some(x))) if x.len() == 1 => x[0].clone(),
            found => return Err((found.map(|(i, _)| i), CallFault::Path)),
        };
        let secondary_files = match read(1) {
            None => [].into(),
            Some((_, Some(x))) => sorted(x),
            Some((i, None)) => return Err((Some(i), CallFault::Endings)),
        };
        let made = FileCall {
            path,
            secondary_files,
        };
        match made.fault(ty) {
            Some(f @ CallFault::Path) => Err((at[0], f)),
            Some(f @ CallFault::Ending(_)) => Err((at[1], f)),
            Some(f) => Err((None, f)),
            None => Ok(made),
        }
    }

    /// Why the call makes no value of `ty`, as far as the declaration shows it.
    pub(crate) fn fault(&self, ty: &FieldType) -> Option<CallFault> {
        if self.path.is_empty() || self.path.contains('\0') {
            return Some(CallFault::Path);
        }
        if let Some((_, f)) =
            (list_faults(SECONDARY_FILES, &self.secondary_files).into_iter()).next()
        {
            return Some(CallFault::Ending(f));
        }
        match ty {
            FieldType::File {
                secondary_files, ..
            } => {
                let missing = secondary_files.iter();
                let missing = missing.filter(|e| !self.secondary_files.contains(e));
                let missing: Vec<Box<str>> = missing.cloned().collect();
                (!missing.is_empty()).then(|| {
                    let all = self.secondary_files.iter().cloned().chain(missing);
                    CallFault::Without(FileCall {
                        path: self.path.clone(),
                        secondary_files: sorted(all.collect()),
                    })
                })
            }
            _ if self.secondary_files.is_empty() => None,
            _ => Some(CallFault::Unknown(format!("`{SECONDARY_FILES}`"))),
        }
    }

    /// The call as the documents of a declaration hold it, an object of its arguments.
    pub(crate) fn to_tree(&self) -> Tree {
        let mut members = vec![(PATH.into(), Tree::Str(self.path.clone()))];
        if !self.secondary_files.is_empty() {
            let endings = self.secondary_files.iter().cloned().map(Tree::Str);
            members.push((SECONDARY_FILES.into(), Tree::Array(endings.collect())));
        }
        Tree::Object(members.into())
    }

    /// `(type, tree) -> call`: the call that [`FileCall::to_tree()`] writes.
    pub(crate) fn from_tree(ty: &FieldType, t: &Tree) -> Result<FileCall, CallFault> {
        use crate::access::JsonOf;
        use crate::tree::TreeRef;
        let Tree::Object(members) = t else {
            return Err(CallFault::of_value(JsonOf::of(TreeRef::new(t))));
        };
        let args = members.iter().map(|(k, x)| {
            let value = JsonOf::of(TreeRef::new(x));
            (Some(k.to_string()), Some(value))
        });
        let args: Vec<_> = args.collect();
        let function = if is_directory(ty) {
            "Directory"
        } else {
            "File"
        };
        FileCall::from_call(ty, function, &args, "").map_err(|(_, f)| f)
    }

    /// The call in the host's code.
    pub(crate) fn code(&self, is_directory: bool, s: &dyn Syntax) -> String {
        let mut args = vec![("", CallExpr::from(&*self.path))];
        let endings: Vec<String> = self.secondary_files.iter().map(|e| e.to_string()).collect();
        match &endings[..] {
            [] => {}
            [one] => args.push((SECONDARY_FILES, one.into())),
            _ => args.push((SECONDARY_FILES, endings.into())),
        }
        let function = if is_directory {
            "R8::Directory"
        } else {
            "R8::File"
        };
        s.call(&call(function, &args))
    }
}

impl CallFault {
    /// The refusal of the constant `v`, which is no call.
    pub(crate) fn of_value<'a, A: Access<'a>>(v: A) -> CallFault {
        match strings(v).as_deref() {
            Some([path]) => CallFault::Text(path.clone()),
            _ => CallFault::NotCall("a constant of another kind".to_string()),
        }
    }

    /// The sentence of the refusal of the default of `name`, without its period.
    pub(crate) fn sentence(&self, name: &str, is_directory: bool, s: &dyn Syntax) -> String {
        let example = |path: Option<&str>| {
            let path = path.unwrap_or(if is_directory { "runs" } else { "plot.R" });
            let call = FileCall {
                path: path.into(),
                secondary_files: [].into(),
            };
            call.code(is_directory, s)
        };
        let what = if is_directory { "directory" } else { "file" };
        let of = format!("the default of `{name}`");
        match self {
            CallFault::Text(p) => {
                format!("{of} must be `{}`, not {}", example(Some(p)), s.string(p))
            }
            CallFault::NotCall(given) => format!(
                "{of} must be a call that gives the {what}, such as `{}`, not {given}",
                example(None)
            ),
            CallFault::Unknown(argument) if is_directory => {
                format!("{of} must be a call with `path` alone; leave out {argument} of the call")
            }
            CallFault::Unknown(argument) => format!(
                "{of} must be a call with `path` and `{SECONDARY_FILES}` alone; leave out {argument} of the call"
            ),
            CallFault::Twice(argument) => format!("{of} must give `{argument}` once"),
            CallFault::Path => format!(
                "`path` in {of} must be one string, such as {}",
                s.string(if is_directory { "runs" } else { "plot.R" })
            ),
            CallFault::Endings => format!(
                "`{SECONDARY_FILES}` in {of} must be written as strings, such as {}",
                s.string(".bai")
            ),
            CallFault::Ending(f) => format!("in {of}, {}", f.sentence(s)),
            CallFault::Without(whole) => format!(
                "{of} must name the secondary files that its type requires: write `{}`",
                whole.code(is_directory, s)
            ),
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::ir::LiteralRef;
    use crate::ir::build::{directory, file};
    use crate::problem::R8Syntax;

    fn text(t: &str) -> Literal {
        Literal::Character(t.into())
    }

    /// The call `function(args)` at the type `ty`, or the place and the sentence of its
    /// refusal. An argument without a value is no constant.
    fn read(
        ty: &FieldType,
        function: &str,
        args: &[(&str, Option<Literal>)],
    ) -> Result<FileCall, (Option<usize>, String)> {
        let args = args.iter().map(|(k, x)| {
            let name = Some(k.to_string()).filter(|k| !k.is_empty());
            (name, x.as_ref().map(LiteralRef::new))
        });
        let args: Vec<_> = args.collect();
        FileCall::from_call(ty, function, &args, "f(1)")
            .map_err(|(at, f)| (at, f.sentence("x", is_directory(ty), &R8Syntax)))
    }

    #[test]
    fn a_call_over_constants_is_a_default() {
        let bam = file(Some("bam"), vec![".bai".into()]).unwrap();
        let endings = |e: &[&str]| Some(Literal::List(e.iter().map(|e| text(e)).collect()));
        let path = || Some(text("s1.bam"));
        let one = read(
            &bam,
            "File",
            &[("", path()), ("secondary_files", Some(text(".bai")))],
        );
        let one = one.unwrap();
        for (function, args) in [
            ("R8::File", [("path", path()), ("", endings(&[".bai"]))]),
            (
                "File",
                [("secondary_files", endings(&[".bai"])), ("", path())],
            ),
        ] {
            assert_eq!(read(&bam, function, &args).unwrap(), one);
        }
        let args = [("", path()), ("", endings(&[".csi", ".bai"]))];
        let two = read(&bam, "File", &args).unwrap();
        assert_eq!(two.secondary_files.len(), 2);
        let runs = directory(vec!["a".into()]).unwrap();
        let folder = read(&runs, "Directory", &[("", Some(text("runs")))]).unwrap();
        for (ty, x, code) in [
            (&bam, &one, "File(\"s1.bam\", secondary_files = \".bai\")"),
            (
                &bam,
                &two,
                "File(\"s1.bam\", secondary_files = [\".bai\", \".csi\"])",
            ),
            (&runs, &folder, "Directory(\"runs\")"),
        ] {
            assert_eq!(FileCall::of(ty, &x.literal()).as_ref(), Some(x));
            assert_eq!(FileCall::from_tree(ty, &x.to_tree()).as_ref(), Ok(x));
            assert_eq!(x.code(is_directory(ty), &R8Syntax), code);
        }
        let one = one.literal();
        assert_eq!(FileCall::of(&FieldType::Logical, &one), None);
        assert_eq!(FileCall::of(&bam, &text("s1.bam")), None);
    }

    #[test]
    fn any_other_default_is_refused_at_its_argument() {
        let any = file(None, Vec::new()).unwrap();
        let bam = file(None, vec![".bai".into()]).unwrap();
        let runs = directory(Vec::new()).unwrap();
        let (a, n) = (|| Some(text("a")), || Some(Literal::Integer(1)));
        for (ty, function, args, at, why) in [
            (
                &any,
                "g",
                vec![("", a())],
                None,
                "such as `File(\"plot.R\")`, not `f(1)`",
            ),
            (&any, "Directory", vec![("", a())], None, "gives the file"),
            (
                &runs,
                "File",
                vec![("", a())],
                None,
                "such as `Directory(\"runs\")`",
            ),
            (&any, "File", vec![], None, "`path` in the default of `x`"),
            (&any, "File", vec![("", n())], Some(0), "must be one string"),
            (
                &any,
                "File",
                vec![("", None)],
                Some(0),
                "must be one string",
            ),
            (
                &any,
                "File",
                vec![("", Some(text("")))],
                Some(0),
                "must be one string",
            ),
            (
                &any,
                "File",
                vec![("", a()), ("path", a())],
                Some(0),
                "endings of file names",
            ),
            (
                &any,
                "File",
                vec![("path", a()), ("path", a())],
                Some(1),
                "`path` once",
            ),
            (
                &any,
                "File",
                vec![("", a()), ("format", a())],
                Some(1),
                "leave out `format`",
            ),
            (
                &any,
                "File",
                vec![("", a()), ("", None)],
                Some(1),
                "written as strings",
            ),
            (
                &any,
                "File",
                vec![("", a()), ("", a())],
                Some(1),
                "endings of file names",
            ),
            (
                &any,
                "File",
                vec![("", a()), ("", a()), ("", a())],
                Some(2),
                "leave out argument 3",
            ),
            (
                &runs,
                "Directory",
                vec![("", a()), ("", a())],
                Some(1),
                "with `path` alone",
            ),
            (
                &bam,
                "File",
                vec![("", a())],
                None,
                "write `File(\"a\", secondary_files = \".bai\")`",
            ),
        ] {
            let (found, text) = read(ty, function, &args).unwrap_err();
            assert!(text.contains(why), "{text}");
            assert_eq!(found, at, "{text}");
        }
        let e = FileCall::from_tree(&any, &Tree::Str("plot.R".into())).unwrap_err();
        assert_eq!(
            e.sentence("x", false, &R8Syntax),
            "the default of `x` must be `File(\"plot.R\")`, not \"plot.R\""
        );
    }
}
