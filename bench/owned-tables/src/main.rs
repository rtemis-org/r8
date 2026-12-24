//! The times of the table that the core owns (`rtemis_r8::table::owned`) on the
//! data of R's benchmark of table operations.
//!
//! `r8-bench-owned-tables <directory> <rounds> <threads>` reads what
//! `bench/owned-tables.R` writes: `x.r8d`, the table; `z.r8d`, the doubles that
//! a write takes; `rows.r8d`, the rows of an index, from 1; and `hashes.tsv`,
//! the content hash of each input and of the result of each operation of R8 in
//! R. An operation whose result has another hash ends the program. Each
//! operation then runs in `rounds` rounds, one run of each in a round, and
//! prints its name and the milliseconds of each run, separated by tabs.

mod ops;
mod read;

use std::collections::HashMap;
use std::hint::black_box;
use std::path::Path;
use std::time::Instant;

use ops::Inputs;
use rtemis_r8::hash::{HashOptions, content_hash};
use rtemis_r8::memory::{Budget, MemoryLimit};
use rtemis_r8::table::owned::{OwnedColumn, OwnedTable, OwnedView};

type Run = Box<dyn Fn(&Inputs) -> OwnedTable>;

/// The operation of the scenario `id` of `bench/tables/scenarios.R`; `value`
/// is the bound of a filter or the cell to write, which R writes beside its hash.
fn operation(id: &str, value: Option<f64>) -> Run {
    match id {
        "filter_index" => Box::new(Inputs::index),
        "select_columns" => Box::new(Inputs::select),
        "sort_number_1" => Box::new(|x| x.sort(&["d1"])),
        "sort_text_1" => Box::new(|x| x.sort(&["s1"])),
        "sort_number_3" => Box::new(|x| x.sort(&["i1", "i2", "d1"])),
        "sort_text_3" => Box::new(|x| x.sort(&["s1", "s2", "s3"])),
        "bind_2" => Box::new(|x| x.bind(2)),
        "bind_100" => Box::new(|x| x.bind(100)),
        "calc_element" => Box::new(Inputs::calc),
        "summarize_grouped" => Box::new(Inputs::summarize),
        "write_column" => Box::new(Inputs::write_column),
        "write_cells" => {
            let value = value.expect("the value of the cell");
            Box::new(move |x| x.write_cell(value))
        }
        "rename" => Box::new(Inputs::rename),
        id if id.starts_with("filter_rule_") => {
            let q = value.expect("the bound of the filter");
            Box::new(move |x| x.filter(q))
        }
        other => panic!("no operation `{other}`"),
    }
}

/// The rows of `x` in `k` tables of their own storage, as R splits them.
fn parts(x: &OwnedTable, k: usize) -> Vec<OwnedTable> {
    let budget = Budget::new("R8::bind", MemoryLimit::default());
    let (n, size) = (x.rows(), x.rows().div_ceil(k));
    let part = |i: usize| x.slice(i.min(n)..(i + size).min(n)).to_compact(&budget);
    let parts = (0..n).step_by(size).map(part);
    parts
        .collect::<Result<_, _>>()
        .expect("the memory of the parts")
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
    let inputs = Inputs {
        parts: [2, 100].map(|k| (k, parts(&t.x, k))).into(),
        rows: rows.iter().map(|&i| i as u32 - 1).collect(),
        z: one("z.r8d"),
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
    let mut operations = Vec::new();
    let mut differ = Vec::new();
    for line in &stated {
        let (id, want) = (line[0], line[1]);
        let got = if id == "x" {
            hash(&inputs.t.x)
        } else {
            let run = operation(id, line.get(2).map(|q| q.parse().expect("a double")));
            let got = hash(&run(&inputs));
            operations.push((id, run));
            got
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
    let mut times: HashMap<&str, Vec<String>> = HashMap::new();
    for _ in 0..rounds {
        for (id, run) in &operations {
            let start = Instant::now();
            let made = black_box(run(&inputs));
            let ms = start.elapsed().as_secs_f64() * 1e3;
            drop(made);
            times.entry(id).or_default().push(format!("{ms:.6}"));
        }
    }
    for (id, _) in &operations {
        println!("{id}\t{}", times[id].join("\t"));
    }
}
