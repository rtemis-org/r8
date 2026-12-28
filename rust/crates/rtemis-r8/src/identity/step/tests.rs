use super::*;
use crate::file_value::{DirectoryEntry, FileContents};
use crate::ir::build::file;
use crate::ir::{FieldType, Literal, Output};
use crate::name::{Name, QualifiedName};

fn digest(of: &str) -> Digest {
    Digest::of(of.as_bytes())
}

fn a_file(name: &str, path: &str, of: &str, beside: &[(&str, &str)]) -> OwnedFile {
    let contents = |name: String, of: &str| FileContents {
        basename: name.into(),
        digest: digest(of),
        size: of.len() as u64,
    };
    let beside = beside
        .iter()
        .map(|(ending, of)| ((*ending).into(), contents(format!("{name}{ending}"), of)));
    let own = contents(name.to_string(), of);
    OwnedFile::new(own, Some(path.into()), None, beside.collect()).unwrap()
}

fn a_directory(entry: &str, of: &str) -> OwnedDirectory {
    let file = DirectoryEntry::File {
        digest: digest(of),
        size: of.len() as u64,
    };
    OwnedDirectory::new("d".into(), None, vec![(entry.into(), file)]).unwrap()
}

fn texts(x: &[&str]) -> Vec<String> {
    x.iter().map(|x| x.to_string()).collect()
}

fn pairs(x: &[(&str, &str)]) -> Vec<(String, String)> {
    let pair = |(n, v): &(&str, &str)| (n.to_string(), v.to_string());
    x.iter().map(pair).collect()
}

fn output(name: &str, format: Option<&str>) -> Output {
    Output {
        name: name.into(),
        ty: file(format, Vec::new()).unwrap(),
    }
}

/// The parts of a step of one program, which a test changes one by one.
#[derive(Clone)]
struct Parts {
    stdin: Option<Digest>,
    program: &'static str,
    arguments: Vec<String>,
    variables: Vec<(String, String)>,
    pass_env: Vec<Box<str>>,
    place: &'static str,
    input: OwnedFile,
    result: ProgramResult,
}

fn parts() -> Parts {
    Parts {
        stdin: None,
        program: "samtools",
        arguments: texts(&["sort", "../inputs/1/a.bam"]),
        variables: pairs(&[("LANG", "C"), ("THREADS", "4")]),
        pass_env: vec!["A".into(), "B".into()],
        place: "../inputs/1/a.bam",
        input: a_file("a.bam", "/data/a.bam", "reads", &[(".bai", "index")]),
        result: ProgramResult::Written(output("s.bam", None)),
    }
}

impl Parts {
    fn preimage(&self) -> Vec<u8> {
        let command = CommandParts {
            program: self.program,
            arguments: &self.arguments,
            variables: &self.variables,
            pass_env: &self.pass_env,
        };
        let input = PlacedInput {
            place: self.place,
            content: InputContent::File(&self.input),
        };
        step_key_preimage(&StepParts {
            stdin: self.stdin,
            commands: &[command],
            inputs: &[input],
            result: &self.result,
        })
    }

    fn with(change: impl FnOnce(&mut Parts)) -> Vec<u8> {
        let mut x = parts();
        change(&mut x);
        x.preimage()
    }
}

/// The bytes are the form that the module states, written here by hand.
#[test]
fn the_preimage_is_the_stated_form() {
    let count = |n: u64| n.to_le_bytes().to_vec();
    let text = |s: &str| [count(s.len() as u64), s.as_bytes().to_vec()].concat();
    let ty = {
        let mut w = Form::new(b"    ", Strip::Declaration);
        w.field_type(&FieldType::File {
            format: None,
            secondary_files: Box::new([]),
        });
        w.into_bytes()[4..].to_vec()
    };
    let expected = [
        b"R8SK".to_vec(),
        vec![0],
        count(1),
        text("samtools"),
        count(2),
        text("sort"),
        text("../inputs/1/a.bam"),
        count(2),
        text("LANG"),
        text("C"),
        text("THREADS"),
        text("4"),
        count(2),
        text("A"),
        text("B"),
        count(1),
        text("../inputs/1/a.bam"),
        vec![0],
        digest("reads").0.to_vec(),
        count(1),
        text(".bai"),
        digest("index").0.to_vec(),
        vec![0],
        text("s.bam"),
        ty,
    ];
    assert_eq!(parts().preimage(), expected.concat());
}

#[test]
fn each_part_that_a_program_or_the_step_reads_changes_the_key() {
    let several = |label: &str| {
        let label = Name::new(label).unwrap();
        ProgramResult::Several(vec![(label, output("s.bam", None))])
    };
    let changed = [
        parts().preimage(),
        Parts::with(|x| x.stdin = Some(digest("reads"))),
        // An empty file is not an absent one.
        Parts::with(|x| x.stdin = Some(digest(""))),
        Parts::with(|x| x.program = "/opt/samtools"),
        Parts::with(|x| x.arguments.swap(0, 1)),
        // The boundary between two arguments.
        Parts::with(|x| x.arguments = texts(&["sort../inputs/1/a.bam"])),
        Parts::with(|x| x.variables[0].1 = "en_US.UTF-8".into()),
        Parts::with(|x| x.variables[1].0 = "CORES".into()),
        Parts::with(|x| x.pass_env.truncate(1)),
        Parts::with(|x| x.place = "../inputs/1/b.bam"),
        Parts::with(|x| x.input = a_file("a.bam", "/data/a.bam", "other", &[(".bai", "index")])),
        Parts::with(|x| x.input = a_file("a.bam", "/data/a.bam", "reads", &[(".bai", "other")])),
        Parts::with(|x| x.input = a_file("a.bam", "/data/a.bam", "reads", &[(".csi", "index")])),
        Parts::with(|x| x.input = a_file("a.bam", "/data/a.bam", "reads", &[])),
        Parts::with(|x| x.result = ProgramResult::Written(output("t.bam", None))),
        Parts::with(|x| x.result = ProgramResult::Written(output("s.bam", Some("bam")))),
        Parts::with(|x| x.result = ProgramResult::Printed(output("s.bam", None))),
        Parts::with(|x| x.result = several("sorted")),
        Parts::with(|x| x.result = several("other")),
    ];
    for (i, a) in changed.iter().enumerate() {
        for (j, b) in changed.iter().enumerate().skip(i + 1) {
            assert_ne!(a, b, "{i} and {j}");
        }
    }
}

#[test]
fn an_argument_belongs_to_its_command() {
    let result = ProgramResult::Printed(output("n.txt", None));
    let key = |first: &[&str], second: &[&str]| {
        let arguments = [texts(first), texts(second)];
        let commands = arguments.each_ref().map(|arguments| CommandParts {
            program: "cat",
            arguments,
            variables: &[],
            pass_env: &[],
        });
        step_key(&StepParts {
            stdin: None,
            commands: &commands,
            inputs: &[],
            result: &result,
        })
    };
    let keys = [
        key(&["a", "b"], &[]),
        key(&["a"], &["b"]),
        key(&[], &["a", "b"]),
        key(&["ab"], &[]),
    ];
    for (i, a) in keys.iter().enumerate() {
        assert!(!keys[i + 1..].contains(a), "{i}");
    }
}

#[test]
fn what_no_program_sees_leaves_the_key_as_it_is() {
    let same = [
        // The user's own path of an input.
        Parts::with(|x| x.input = a_file("a.bam", "/moved/a.bam", "reads", &[(".bai", "index")])),
        Parts::with(|x| x.variables.reverse()),
        Parts::with(|x| x.pass_env.reverse()),
    ];
    for (i, x) in same.iter().enumerate() {
        assert_eq!(*x, parts().preimage(), "{i}");
    }
}

#[test]
fn a_directory_is_known_by_its_entries_and_its_place() {
    let result = ProgramResult::Written(output("s.bam", None));
    let key = |place: &str, x: &OwnedDirectory| {
        let input = PlacedInput {
            place,
            content: InputContent::Directory(x),
        };
        step_key(&StepParts {
            stdin: None,
            commands: &[],
            inputs: &[input],
            result: &result,
        })
    };
    let index = a_directory("genome.fa", "bases");
    let own = key("../inputs/1/index", &index);
    assert_eq!(own, key("../inputs/1/index", &index.clone()));
    assert_ne!(own, key("../inputs/1/other", &index));
    assert_ne!(own, key("../inputs/1/index", &a_directory("g.fa", "bases")));
    assert_ne!(own, key("../inputs/1/index", &a_directory("genome.fa", "")));
}

#[test]
fn the_hash_of_the_programs_reads_their_files_and_the_library_paths() {
    let (a, b) = (digest("samtools 1.20"), digest("samtools 1.21"));
    let paths = pairs(&[("LD_LIBRARY_PATH", "/opt/lib"), ("PYTHONPATH", "/opt/py")]);
    let own = programs_hash(&[a, b], &paths);
    let reversed: Vec<_> = paths.iter().rev().cloned().collect();
    assert_eq!(own, programs_hash(&[a, b], &reversed));
    assert_ne!(own, programs_hash(&[b, a], &paths));
    assert_ne!(own, programs_hash(&[a], &paths));
    assert_ne!(own, programs_hash(&[a, b], &paths[..1]));
}

/// The bytes are the form that the module states, written here by hand.
#[test]
fn the_preimage_of_a_function_is_the_stated_form() {
    let count = |n: u64| n.to_le_bytes().to_vec();
    let text = |s: &str| [count(s.len() as u64), s.as_bytes().to_vec()].concat();
    let constant = Constant::Value {
        ty: FieldType::Logical,
        value: Literal::Logical(true),
    };
    let value = Literal::Character(",".into());
    let mut arguments = vec![
        ("x", FunctionArgument::Made(digest("labs"))),
        (
            "file",
            FunctionArgument::File {
                name: "a.csv",
                digest: digest("cells"),
                descriptor: Some(digest("types")),
            },
        ),
        ("delimiter", FunctionArgument::Value(&value)),
        ("header", FunctionArgument::Constant(&constant)),
    ];
    let function = QualifiedName::parse("R8::read_table").unwrap();
    let settings = pairs(&[("system", "macos aarch64"), ("math_library", "platform")]);
    let preimage = |arguments: &[(&str, FunctionArgument<'_>)]| {
        function_key_preimage(&FunctionParts {
            build: "1.0.0",
            function: &function,
            settings: &settings,
            arguments,
        })
    };
    let expected = [
        b"R8SF".to_vec(),
        text("1.0.0"),
        text("R8::read_table"),
        count(2),
        text("math_library"),
        text("platform"),
        text("system"),
        text("macos aarch64"),
        count(4),
        text("delimiter"),
        vec![1, 4],
        text(","),
        text("file"),
        vec![2],
        text("a.csv"),
        digest("cells").0.to_vec(),
        vec![1],
        digest("types").0.to_vec(),
        text("header"),
        // A constant that is a value, of the type of a logical, and the logical.
        vec![0, 0, 1, 1, 1],
        text("x"),
        vec![3],
        digest("labs").0.to_vec(),
    ];
    assert_eq!(preimage(&arguments), expected.concat());
    arguments.reverse();
    assert_eq!(preimage(&arguments), expected.concat());
}
