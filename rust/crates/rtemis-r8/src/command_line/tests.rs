use super::*;
use crate::problem::{R8Syntax, RSyntax};

fn of(line: &str) -> CommandLine {
    read(line).unwrap_or_else(|e| panic!("{line}: {e:?}"))
}

/// The code and the parameters of `line`, `name = word` each.
fn code(line: &str) -> (String, String) {
    let x = of(line);
    let parameter = |p: &LineParameter| {
        let ty = match p.ty {
            FieldType::Directory { .. } => ": Directory",
            _ => "",
        };
        format!("{}{ty} = {}", p.name, p.word)
    };
    let parameters: Vec<String> = x.parameters.iter().map(parameter).collect();
    (x.code(&R8Syntax), parameters.join(", "))
}

/// The arguments of the one program of `echo` and `words`: a text in quotes, and a parameter
/// without them.
fn arguments(words: &str) -> Vec<String> {
    let x = of(&format!("echo {words}"));
    let argument = |a: &ProgramArgument| match a {
        ProgramArgument::Text(t) => format!("{t:?}"),
        ProgramArgument::Source(p) => p.first().to_string(),
    };
    let args = &x.program.commands[0].args;
    args.iter().map(argument).collect()
}

#[test]
fn a_line_becomes_the_calls_that_do_the_same() {
    for (line, want, parameters) in [
        (
            "bwa mem -t 8 ref.fa r1.fq > a.sam",
            r#"program("bwa", ["mem", "-t", "8", ref, r1], stdout = output_file("a.sam"))"#,
            "ref = ref.fa, r1 = r1.fq",
        ),
        (
            "samtools view -b a.sam | samtools sort -o s.bam",
            r#"program("samtools", ["view", "-b", a]) |> program("samtools", ["sort", "-o", "s.bam"], result = output_file("s.bam"))"#,
            "a = a.sam",
        ),
        (
            "sort -u < ids.txt > u.txt",
            r#"ids |> program("sort", "-u", stdout = output_file("u.txt"))"#,
            "ids = ids.txt",
        ),
        (
            "B=x.fa A=4 mafft x.fa 1> y.fa",
            r#"program("mafft", [x], stdout = output_file("y.fa"), env = {A: "4", B: x})"#,
            "x = x.fa",
        ),
        (
            "\nsort x.txt > s.txt ;\n",
            r#"program("sort", [x], stdout = output_file("s.txt"))"#,
            "x = x.txt",
        ),
        (
            "fastqc r1.fq 2> log.txt",
            r#"program("fastqc", [r1], result = output_file("..."))"#,
            "r1 = r1.fq",
        ),
        (
            "salmon index -t ~/tx.fa.gz --output out/idx/",
            r#"program("salmon", ["index", "-t", tx, "--output", "idx"], result = output_directory("idx"))"#,
            "tx = ~/tx.fa.gz",
        ),
        // The file of an input and the file of an output that share a name.
        (
            "sort -o x.txt x.txt",
            r#"program("sort", ["-o", "x.txt", x], result = output_file("x.txt"))"#,
            "x = x.txt",
        ),
        (
            "ls ../data /ref > l.txt",
            r#"program("ls", [data, ref], stdout = output_file("l.txt"))"#,
            "data: Directory = ../data, ref: Directory = /ref",
        ),
        (
            "bash run.sh \\\n  -n 2 # a remark\n",
            r#"program("bash", [run, "-n", "2"], result = output_file("..."))"#,
            "run = run.sh",
        ),
        (
            "a 1 |\n  b > c.txt",
            r#"program("a", "1") |> program("b", stdout = output_file("c.txt"))"#,
            "",
        ),
    ] {
        assert_eq!(code(line), (want.into(), parameters.into()), "{line}");
    }
}

#[test]
fn a_word_is_what_the_shell_gives_the_program() {
    for (words, want) in [
        (r#"'a b' "c d" e\ f"#, &["a b", "c d", "e f"][..]),
        (r#""" '' x"y"'z'"#, &["", "", "xyz"]),
        (r#"'\n$x' "\n\$x\"\\" \$x"#, &["\\n$x", "\\n$x\"\\", "$x"]),
        (r#"-R "@RG\tID:s1" a$ é"#, &["-R", "@RG\\tID:s1", "a$", "é"]),
        (
            "a#b {} {a} a~ 2 '*' #c",
            &["a#b", "{}", "{a}", "a~", "2", "*"],
        ),
        // A path in quotes stays a text.
        ("'ref.fa' a\\ b.fa", &["ref.fa", "a b.fa"]),
    ] {
        let want: Vec<String> = want.iter().map(|w| format!("{w:?}")).collect();
        assert_eq!(arguments(words), want, "{words}");
    }
}

/// A file has an ending or begins as a path. A `/` alone makes none.
#[test]
fn a_word_that_names_a_file_is_a_parameter() {
    for text in [
        "s/a/b/",
        "s/a.b/c/",
        "https://host/x.fa",
        "1/2",
        "chr1:1-100",
        "-Xmx4g",
        "v1.2",
        "org.tool.Main",
        "0.05",
        "1.5e-3",
        "-",
        "/dev/stdin",
        "a.",
        ".hidden",
        "data/",
        "x=1",
        "--format=bam",
        "a,b",
        "-Iref.fa",
    ] {
        assert_eq!(arguments(text), [format!("{text:?}")]);
    }
    for (word, name) in [
        ("ref.fa", "ref"),
        ("data/s1.bam", "s1"),
        ("reads.fastq.gz", "reads"),
        ("hg38.p14.fa", "hg38_p14"),
        ("plot.R", "plot"),
        ("1000g-panel.vcf", "file_1000g_panel"),
        ("for.txt", "file_for"),
        ("../a.b.mp3", "a_b"),
        ("/data/ref", "ref"),
        (".", "file"),
    ] {
        assert_eq!(arguments(word), [name], "{word}");
    }
    // Two files of one stem have two names, and one file has one.
    let given = arguments("s1.bam s1.bai x/s1.bam s1.bam y/s1.bam");
    assert_eq!(given, ["s1", "s1_bai", "s1_bam", "s1", "s1_2"]);
}

#[test]
fn the_notes_state_what_differs() {
    use LineNote as N;
    let x = of("a x.fa 2>> e.txt | b | c -o out/s.bam");
    let output = N::Output {
        option: "-o".into(),
        name: "s.bam".into(),
    };
    let folder = N::Folder("out/s.bam".into());
    assert_eq!(x.notes, [N::Pipe, N::Errors, folder, output]);
    assert!(x.has_result);
    assert_eq!(of("a 1 > b.txt").notes, []);
    assert!(!of("a > /dev/null").has_result);
    // A word in quotes that reads as a file, and not the text of a program.
    let quoted = of(r#"a "s 1.bam" 's/a.b/c.d/' '{print $1.x}' 'v1.2' > b.txt"#);
    assert_eq!(quoted.notes, [N::Quoted("s 1.bam".into())]);
}

#[test]
fn a_part_without_a_form_is_refused_at_its_place() {
    use LineFaultKind as K;
    for (line, part, kind) in [
        ("", "", K::NoProgram),
        ("a > b.txt && a c", "a", K::Several),
        ("a 1; b", "b", K::Several),
        ("a 1\n| b", "|", K::Several),
        ("a > x.txt |", ">", K::EarlierOutput),
        ("a |", "|", K::NoProgram),
        ("| a", "|", K::NoProgram),
        ("a >", ">", K::NoFile),
        ("a 'b c", "'", K::Unclosed),
        ("a \"b", "\"", K::Unclosed),
        ("a \\", "\\", K::Unclosed),
        ("a -db $DB x", "$DB", K::Variable),
        ("a \"x${DB}y\"", "${DB}", K::Variable),
        ("a $1", "$1", K::Variable),
        ("a $@", "$@", K::Variable),
        ("a $(date +%s) b", "$(date +%s)", K::Substitution),
        ("a \"`date`\"", "`date`", K::Substitution),
        ("a m.bam x/*.bam y", "x/*.bam", K::Glob),
        ("a s?.bam", "s?.bam", K::Glob),
        ("a s[12].bam", "s[12].bam", K::Glob),
        ("a s{1,2}.bam", "s{1,2}.bam", K::Braces),
        ("a ~ann/x.fa", "~ann/x.fa", K::Home),
        ("a > o.log 2>&1", "2>&1", K::ErrorsJoined),
        ("a &> o.log", "&>", K::ErrorsJoined),
        ("a |& b", "|&", K::ErrorsJoined),
        ("a >&2", ">&2", K::ErrorsJoined),
        ("a >> b.txt", ">>", K::Append),
        ("a << END", "<<", K::Script),
        ("a <(b)", "<(", K::Script),
        ("a || b", "||", K::Script),
        ("a & b", "&", K::Script),
        ("(a; b)", "(", K::Script),
        ("a 3> b.txt", "3>", K::Script),
        ("a $'x'", "$'", K::Script),
        ("for i in 1 2; do a; done", "for", K::Script),
        ("cd out && a", "cd", K::Folder),
        ("module load bwa; bwa", "module", K::Setup),
        ("conda activate x", "conda", K::Setup),
        ("A=1", "A=1", K::Setup),
        ("./run.sh x", "./run.sh", K::Path),
        ("a --ref=ref.fa", "--ref=ref.fa", K::Joined),
        ("a r1.fq,r2.fq", "r1.fq,r2.fq", K::Joined),
        ("PATH=/x a", "PATH=/x", K::SearchPath),
        ("A=1 A=2 a", "A=2", K::VariableRepeated),
        ("a | b < x.txt", "<", K::Input),
        ("a < x.txt < y.txt", "<", K::Input),
        ("a -o x.bam | b", "x.bam", K::EarlierOutput),
        ("a -o x.bam > y.txt", ">", K::SecondOutput),
        ("a -o x.bam -o y.bam", "y.bam", K::SecondOutput),
        ("a > ..", "..", K::OutputName),
    ] {
        let e = read(line).expect_err(line);
        assert_eq!(e.kind, kind, "{line}");
        assert_eq!(
            &line[e.at.start as usize..e.at.end as usize],
            part,
            "{line}"
        );
    }
}

/// The step that a line becomes is one that a workflow can hold.
#[test]
fn the_step_of_a_line_has_no_fault() {
    for line in [
        "a -x 1 x.fa | b -o out/s.bam",
        "A=1 B=2 a < x.txt > y.vcf.gz",
        "a -o d/ ~/x",
        "a",
    ] {
        assert_eq!(of(line).program.faults(), [], "{line}");
    }
}

#[test]
fn the_answer_gives_the_call_and_what_to_look_at() {
    let of = |line| answer(line, &RSyntax).unwrap_or_default();
    assert_eq!(
        of("sort ../ids > s.txt 2> log"),
        "write `program(\"sort\", list(ids), stdout = output_file(\"s.txt\"))` in its place. Add to the parameters of the workflow `ids = arg(type_directory())` for `../ids`; a word that names no file is a string, as `\"../ids\"`. `2>` is left out, since the error output of each program is kept apart from its result"
    );
    // Each note stands once, however many parameters and pipes there are.
    let all = of("a x.fa | b y.fa | c -o out/z.fa");
    for part in ["secondary_files", "`exit 0`", "`out/z.fa`", "`-o`"] {
        assert_eq!(all.matches(part).count(), 1, "{part}: {all}");
    }
    assert!(of("fastqc 1").contains("in place of `...`"));
    let two = of("a 1 > b.txt && c");
    assert!(
        two.ends_with(
            "the first one as `program(\"a\", c(\"1\"), stdout = output_file(\"b.txt\"))`"
        ),
        "{two}"
    );
    for (line, fix) in [
        ("a -db $DB", "`$DB` is"),
        ("a > o.log 2>&1", "delete it"),
        ("a |& b", "write `|`"),
        ("a *.bam", "`files = arg(type_vec(type_file()))`"),
        ("./run.py x", "write `python3 ./run.py`"),
        ("/usr/bin/bwa x", "write `bwa`"),
        ("a --ref=ref.fa", "as `--ref ref.fa`"),
        ("module load bwa; bwa", "before you start R"),
        ("for i in 1 2; do a; done", "in a script"),
    ] {
        assert!(of(line).contains(fix), "{}", of(line));
    }
    assert_eq!(of(" # a remark"), "");
}
