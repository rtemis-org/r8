//! The times of the table that the core owns (`rtemis_r8::table::owned`) on the
//! data of R's benchmark of table operations.
//!
//! `r8-bench-owned-tables <directory> <rounds> <threads>` reads what
//! `bench/owned-tables.R` writes: `x.r8d`, the table; `z.r8d`, the doubles that
//! a write takes; `ruled.r8d`, the table with a rule that reads `d1`; `rows.r8d`,
//! the rows of an index, from 1; and `hashes.tsv`, the content hash of each input
//! and of the result of each operation of R8 in R. An operation whose result has
//! another hash ends the program. Each operation then runs in `rounds` rounds, in
//! the core and in polars, whose values are compared with the core's first
//! ([`peer::differs()`]), and prints its name, the system, and the milliseconds of
//! each run, separated by tabs.
//! polars reads no `.r8d` file, so `read_file` runs in the core alone.

mod ops;
mod peer;
mod read;

use std::hint::black_box;
use std::path::Path;
use std::time::Instant;

use ops::Inputs;
use peer::Frames;
use rtemis_r8::hash::{HashOptions, content_hash};
use rtemis_r8::memory::{Budget, MemoryLimit};
use rtemis_r8::r8d::write_file;
use rtemis_r8::table::owned::{OwnedColumn, OwnedTable, OwnedView};

type Run = Box<dyn Fn(&Inputs) -> OwnedTable>;

/// The operation of the scenario `id` of `bench/tables/scenarios.R`; `value`
/// is the bound of a filter or the cell to write, which R writes beside its hash,
/// and `dir` the directory of the inputs.
fn operation(id: &str, value: Option<f64>, dir: &Path) -> Run {
    match id {
        "filter_index" => Box::new(Inputs::index),
        "select_columns" => Box::new(Inputs::select),
        "sort_number_1" => Box::new(|x| x.sort(&["d1"])),
        "sort_text_1" => Box::new(|x| x.sort(&["s1"])),
        "sort_number_3" => Box::new(|x| x.sort(&["i1", "i2", "d1"])),
        "sort_text_3" => Box::new(|x| x.sort(&["s1", "s2", "s3"])),
        "bind_2" => Box::new(|x| x.bind(&x.parts, 2)),
        "bind_100" => Box::new(|x| x.bind(&x.parts, 100)),
        "bind_apart_2" => Box::new(|x| x.bind(&x.apart, 2)),
        "bind_apart_20" => Box::new(|x| x.bind(&x.apart, 20)),
        "bind_apart_100" => Box::new(|x| x.bind(&x.apart, 100)),
        "calc_element" => Box::new(Inputs::calc),
        "summarize_grouped" => Box::new(Inputs::summarize),
        "calc_grouped" => Box::new(Inputs::calc_grouped),
        "write_column" => Box::new(|x| x.write_column(&x.t)),
        "write_column_rule" => Box::new(|x| x.write_column(&x.ruled)),
        "write_cells" => {
            let value = value.expect("the value of the cell");
            Box::new(move |x| x.write_cell(value))
        }
        "rename" => Box::new(Inputs::rename),
        "filter_text" => Box::new(Inputs::filter_text),
        "read_file" => {
            let file = dir.join("x.r8d");
            Box::new(move |_| read::table(&file).x)
        }
        id if id.starts_with("filter_rule_") => {
            let q = value.expect("the bound of the filter");
            Box::new(move |x| x.filter(q))
        }
        other => panic!("no operation `{other}`"),
    }
}

/// Whether polars runs the scenario `id`: it reads no `.r8d` file, and binds no
/// tables of files.
fn in_polars(id: &str) -> bool {
    id != "read_file" && !id.starts_with("bind_apart_")
}

/// The rows of `x` in `k` tables of their own storage, as R splits them.
fn split(x: &OwnedTable, k: usize) -> Vec<OwnedTable> {
    let budget = Budget::new("R8::bind", MemoryLimit::default());
    let (n, size) = (x.rows(), x.rows().div_ceil(k));
    let part = |i: usize| x.slice(i.min(n)..(i + size).min(n)).to_compact(&budget);
    let parts = (0..n).step_by(size).map(part);
    parts
        .collect::<Result<_, _>>()
        .expect("the memory of the parts")
}

/// The milliseconds of a run of `f`, without the drop of its result.
fn ms<T>(f: impl FnOnce() -> T) -> String {
    let start = Instant::now();
    let made = black_box(f());
    let ms = start.elapsed().as_secs_f64() * 1e3;
    drop(made);
    format!("{ms:.6}")
}

fn main() {
    let args: Vec<String> = std::env::args().skip(1).collect();
    let [dir, rounds, threads] = &args[..] else {
        panic!("a directory, the rounds, and the threads");
    };
    let (dir, rounds) = (Path::new(dir), rounds.parse::<usize>().expect("the rounds"));
    let t = read::table(&dir.join("x.r8d"));
    let one = |file: &str| read::table(&dir.join(file)).x.columns()[0].clone();
    let OwnedColumn::Integer(rows) = one("rows.r8d") else {
        panic!("rows.r8d holds integers");
    };
    let parts: Vec<_> = [2, 100].map(|k| (k, split(&t.x, k))).into();
    // Each part written and read alone, as a table of a file of its own.
    let read_back = |x: &OwnedTable| {
        let file = dir.join("part.r8d");
        write_file(&file, OwnedView::new(x), &t.ty, &t.docs, true).expect("a file");
        read::table(&file).x
    };
    let apart = [2, 20, 100].map(|k| (k, split(&t.x, k).iter().map(read_back).collect()));
    let inputs = Inputs {
        apart: apart.into(),
        parts,
        rows: rows.iter().map(|&i| i as u32 - 1).collect(),
        z: one("z.r8d"),
        ruled: read::table(&dir.join("ruled.r8d")),
        threads: threads.parse().expect("the threads"),
        t,
    };
    let hash = |x: &OwnedTable| {
        let ty = x.type_name().unwrap_or(&inputs.t.ty);
        let options = HashOptions {
            threads: inputs.threads,
            ..HashOptions::default()
        };
        content_hash(OwnedView::new(x), ty, &inputs.t.docs, &options)
    };
    let stated = std::fs::read_to_string(dir.join("hashes.tsv")).expect("hashes.tsv");
    let stated: Vec<Vec<&str>> = stated.lines().map(|l| l.split('\t').collect()).collect();
    let frames = Frames::new(&inputs);
    let mut operations = Vec::new();
    let mut differ = Vec::new();
    // The bind of the tables of files, whose table is that of `bind_2`.
    let bound = stated.iter().find(|l| l[0] == "bind_2").map(|l| l[1]);
    let apart = ["bind_apart_2", "bind_apart_20", "bind_apart_100"];
    let apart = apart
        .iter()
        .filter_map(|id| bound.map(|hash| vec![*id, hash]));
    let stated: Vec<Vec<&str>> = stated.iter().cloned().chain(apart).collect();
    for line in &stated {
        let (id, want) = (line[0], line[1]);
        let value = line.get(2).map(|v| v.parse::<f64>().expect("a double"));
        let got = if id == "x" {
            hash(&inputs.t.x)
        } else {
            let run = operation(id, value, dir);
            let made = run(&inputs);
            if in_polars(id) {
                let peer = frames.run(id, value).expect("polars runs");
                if let Some(what) = peer::differs(id, peer, &made).expect("polars reads") {
                    differ.push(format!("{id} in polars: {what}"));
                }
            }
            operations.push((id, value, run));
            hash(&made)
        };
        if got != want {
            differ.push(format!("{id}: {got}, and {want} in R"));
        }
    }
    assert!(
        differ.is_empty(),
        "results that differ:\n{}",
        differ.join("\n")
    );
    let mut times = vec![[const { Vec::new() }; 2]; operations.len()];
    for _ in 0..rounds {
        for ((id, value, run), [core, polars]) in operations.iter().zip(&mut times) {
            core.push(ms(|| run(&inputs)));
            if in_polars(id) {
                polars.push(ms(|| frames.run(id, *value).expect("polars runs")));
            }
        }
    }
    for ((id, ..), times) in operations.iter().zip(&times) {
        let run = ["core", "polars"].iter().zip(times);
        for (system, ms) in run.filter(|(_, ms)| !ms.is_empty()) {
            println!("{id}\t{system}\t{}", ms.join("\t"));
        }
    }
}
