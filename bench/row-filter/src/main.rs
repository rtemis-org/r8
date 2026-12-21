//! Times the compile and the call of a filter and of a rule over the rows of
//! a table, `RowRule::filter()` and `RowRule::compile()`, for the expression
//! `x > 0.5 && y < 0.5`, three levels, over a table of two double columns
//! held as typed slices ([`Columns`]).
//!
//! `time <rows> <passes> <runs>` prints four cases, each as the least and the
//! median of `runs` runs of `passes` calls, in milliseconds a call:
//! `filter_compile`, the compile of the filter; `filter_call`, its compile
//! and `choose()` over `rows` rows; `rule_compile`, the compile of the rule of
//! the same invariant; and `rule_call`, its compile and `failing()` over
//! `rows` rows.
//! spec: R8/cleanup#the-depth-of-a-rule

use std::borrow::Cow;
use std::hint::black_box;
use std::time::Instant;

use rtemis_r8::access::{Access, Dense, Factor, Form, Read, SemiNode, Sparse, Table, Unnamed};
use rtemis_r8::ir::{
    Column, Double, DoubleType, EnumDef, FieldDef, FieldPath, FieldType, Logic, Operator, RuleDef,
};
use rtemis_r8::metadata::ColumnKind;
use rtemis_r8::name::{Name, QualifiedName};
use rtemis_r8::rules::{NoLookup, RowRule, TypeLookup};

/// A table of double columns as the row evaluator reads it: the table, one
/// of its columns, or a member it does not hold. A column gives its cells as
/// a slice ([`Access::f64_slice`]); every other read is refused.
#[derive(Clone, Copy)]
enum Columns<'a> {
    Table(&'a [(&'a str, Vec<f64>)]),
    Column(&'a [f64]),
    Absent,
}

/// The refusal of a read that the benchmark's table does not hold.
fn refused<T>() -> Read<T> {
    Err(Form::new(
        "bench_unread",
        "the benchmark's table holds double columns alone",
    ))
}

impl<'a> Access<'a> for Columns<'a> {
    const POSITION_BASE: i64 = 0;

    fn is_absent(self) -> bool {
        matches!(self, Columns::Absent)
    }
    fn is_omitted(self) -> bool {
        matches!(self, Columns::Absent)
    }
    fn logical(self) -> Read<bool> {
        refused()
    }
    fn integer(self) -> Read<i64> {
        refused()
    }
    fn double(self) -> Read<f64> {
        refused()
    }
    fn character(self) -> Read<Cow<'a, str>> {
        refused()
    }
    fn date(self) -> Read<i64> {
        refused()
    }
    fn datetime(self) -> Read<i64> {
        refused()
    }
    fn civil_datetime(self) -> Read<i64> {
        refused()
    }
    fn raw(self) -> Read<()> {
        refused()
    }
    fn bytes(self) -> Read<Cow<'a, [u8]>> {
        refused()
    }
    fn semi_structured(self) -> Read<SemiNode<'a, Self>> {
        refused()
    }
    fn host_class(self, _host: &str, _class: &str) -> Read<()> {
        refused()
    }
    fn vec(self, _element: &FieldType) -> Read<usize> {
        match self {
            Columns::Column(x) => Ok(x.len()),
            _ => refused(),
        }
    }
    fn item(self, _i: usize) -> Self {
        Columns::Absent
    }
    fn f64_slice(self) -> Option<&'a [f64]> {
        match self {
            Columns::Column(x) => Some(x),
            _ => None,
        }
    }
    fn map(self, _value: &FieldType, _ordered: bool) -> Read<usize> {
        refused()
    }
    fn each_entry(self, _f: impl FnMut(usize, Read<(Cow<'a, str>, Self)>)) {}
    fn factor(self, _declared: Option<&[Box<str>]>, _ordered: bool) -> Read<Factor<'a, Self>> {
        refused()
    }
    fn dense(self, _element: &FieldType) -> Read<Dense<Self>> {
        refused()
    }
    fn sparse(self, _element: &FieldType) -> Read<Sparse<Self>> {
        refused()
    }
    fn table<C: Column>(self, _columns: &[C], _open: bool) -> Read<Table<'a, Self>> {
        refused()
    }
    fn column_kind(self, _name: &str, _cells: Self) -> Read<ColumnKind> {
        refused()
    }
    fn row(self, _i: usize) -> Self {
        Columns::Absent
    }
    fn record(self, _name: &QualifiedName) -> Read<()> {
        refused()
    }
    fn member(self, name: &str) -> Self {
        match self {
            Columns::Table(t) => t
                .iter()
                .find(|(n, _)| *n == name)
                .map_or(Columns::Absent, |(_, x)| Columns::Column(x)),
            _ => Columns::Absent,
        }
    }
    fn members(self) -> Vec<Cow<'a, str>> {
        match self {
            Columns::Table(t) => t.iter().map(|(n, _)| Cow::Borrowed(*n)).collect(),
            _ => Vec::new(),
        }
    }
    fn variant(self, _name: &QualifiedName, _def: &EnumDef) -> Read<Cow<'a, str>> {
        refused()
    }
    fn value_type_name(self) -> Result<(QualifiedName, Option<String>), Unnamed> {
        Err(Unnamed::NotValue("a table of the benchmark".to_string()))
    }
    fn implementor(
        self,
        _trait: &QualifiedName,
        _lookup: &dyn TypeLookup,
    ) -> Result<(QualifiedName, Option<String>), Unnamed> {
        Err(Unnamed::NotValue("a table of the benchmark".to_string()))
    }
}

/// The least and the median of `runs` runs of `passes` calls of `f`, in
/// milliseconds a call.
fn time(passes: usize, runs: usize, f: &dyn Fn()) -> (f64, f64) {
    let mut ms: Vec<f64> = (0..runs)
        .map(|_| {
            let t = Instant::now();
            (0..passes).for_each(|_| f());
            t.elapsed().as_secs_f64() * 1e3 / passes as f64
        })
        .collect();
    ms.sort_by(f64::total_cmp);
    (ms[0], ms[runs / 2])
}

/// `rows` values in [0, 1) of a fixed sequence, so that each comparison with
/// 0.5 holds in about half the rows.
fn cells(rows: usize, seed: u64) -> Vec<f64> {
    let mut s = seed;
    (0..rows)
        .map(|_| {
            s ^= s << 13;
            s ^= s >> 7;
            s ^= s << 17;
            (s >> 11) as f64 / (1u64 << 53) as f64
        })
        .collect()
}

/// `name op 0.5`.
fn compare(op: Operator, name: &str) -> Logic {
    Logic::Call {
        op,
        args: Box::new([
            Logic::Path(FieldPath::new(&[name]).expect("a path")),
            Logic::Double(Double::constant(0.5).expect("a constant")),
        ]),
    }
}

fn main() {
    let args: Vec<String> = std::env::args().collect();
    assert_eq!(
        args.get(1).map(String::as_str),
        Some("time"),
        "usage: time <rows> <passes> <runs>"
    );
    let rows: usize = args[2].parse().expect("rows");
    let passes: usize = args[3].parse().expect("passes");
    let runs: usize = args[4].parse().expect("runs");
    let field = |n: &str| {
        FieldDef::new(
            Name::new(n).expect("a name"),
            FieldType::Double(DoubleType::default()),
        )
    };
    let fields = [field("x"), field("y")];
    let fields = fields.as_slice();
    let condition = Logic::Call {
        op: Operator::And,
        args: Box::new([compare(Operator::Gt, "x"), compare(Operator::Lt, "y")]),
    };
    let rule = RuleDef {
        id: Some(Name::new("R").expect("a name")),
        invariant: condition.clone(),
        when: None,
        description: None,
        inherited_from: None,
    };
    let data = [
        ("x", cells(rows, 0x2545_f491_4f6c_dd1d)),
        ("y", cells(rows, 0x9e37_79b9_7f4a_7c15)),
    ];
    let table = Columns::Table(&data);
    let chosen = RowRule::filter(&condition, &fields, &NoLookup)
        .expect("the filter compiles")
        .choose(table, rows)
        .expect("the rows evaluate")
        .expect("no row errs");
    println!("# rows {rows}, chosen {}", chosen.rows.len());
    let cases: [(&str, &dyn Fn()); 4] = [
        ("filter_compile", &|| {
            black_box(RowRule::filter(&condition, &fields, &NoLookup).unwrap());
        }),
        ("filter_call", &|| {
            let f = RowRule::filter(&condition, &fields, &NoLookup).unwrap();
            black_box(f.choose(table, rows).unwrap().unwrap());
        }),
        ("rule_compile", &|| {
            black_box(RowRule::compile(&rule, &fields, &NoLookup).unwrap());
        }),
        ("rule_call", &|| {
            let r = RowRule::compile(&rule, &fields, &NoLookup).unwrap();
            black_box(r.failing(table, rows).unwrap());
        }),
    ];
    println!("case\tleast_ms\tmedian_ms");
    for (name, f) in cases {
        let (least, median) = time(passes, runs, f);
        println!("{name}\t{least:.5}\t{median:.5}");
    }
}
