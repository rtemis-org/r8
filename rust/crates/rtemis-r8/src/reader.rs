//! An [`abi::Reader`] over the compact tree of a document read
//! ([`crate::tree::Tree`]): the reader R8 lends a Rust-stored codec for a
//! document it has read and validated, so that the codec builds its state
//! from the value in place, with no JSON text and no second tree. A
//! [`abi::Node`] is a `*const Tree` into the value, valid while the value
//! lives; an item of a run of numbers read one at a time is a node the reader
//! keeps for the call ([`TreeReader`]), and a block read of a run copies the
//! run.
//!
//! A node of a value whose type the codec does not know reads as an R value,
//! which the host gives ([`HostValues`]).
//!
//! A null reads as R's `NA` in a logical, an integer, or a double
//! ([`abi::NA_INTEGER`], [`abi::NA_DOUBLE_BITS`]), and the strings `"NaN"`,
//! `"Infinity"`, and `"-Infinity"` read as their doubles, as R8 reads a
//! document into R values.
//! spec: R8/class-system#c-interface

use std::ffi::{CStr, c_char, c_void};

use std::cell::RefCell;

use crate::abi::{self, Error, Node, Reader, Sexp, Status};
use crate::diagnostic::Diagnostic;
use crate::diagnostic::messages::declaration::TypeNameInvalid;
use crate::diagnostic::messages::services::{
    FunctionTable, NodeAbsent, NodeBlockOutOfRange, NodeKind, NodeKindMismatch, PointerNull,
    ReaderValueKindInvalid, TypeNameNotUtf8,
};
use crate::diagnostic::messages::{GivenName, Message};
use crate::ir::{FieldType, Number};
use crate::name::QualifiedName;
use crate::problem::{Neutral, Syntax};
use crate::tree::Tree;

/// Why the host gives no value of a node: the status that `R8Reader.value`
/// returns, with the report that the host fills and the reader gives the
/// codec.
pub struct HostFailure {
    /// [`abi::UNWIND`] where R jumped and the host holds the jump, which R8
    /// continues once the codec has returned, as the `R8Api` functions report
    /// it; [`abi::ERROR`] otherwise.
    pub status: Status,
    /// The report: the code `unwind` with [`abi::UNWIND`], or the record of
    /// the host's refusal, which the host fills through
    /// [`Error::fill_record()`] and keeps until the codec returns the report
    /// ([`abi::take_if_matches()`]).
    pub report: Box<Error>,
}

/// The values of the host that reads the tree.
pub trait HostValues {
    /// The host value of `node`, a valid value of the field type `ty`. It
    /// raises no error of the host and does not panic.
    fn value(&self, node: &Tree, ty: &FieldType) -> Result<Sexp, HostFailure>;
}

/// The state of a reader for one call: the nodes of the run items it has
/// lent, freed with it, the host's values, and the host's syntax, in which
/// the reader words its refusals.
pub struct TreeReader<'a> {
    // Boxed: a lent node's address stays fixed while the vector grows.
    #[allow(clippy::vec_box)]
    items: RefCell<Vec<Box<Tree>>>,
    values: &'a dyn HostValues,
    syntax: &'a dyn Syntax,
}

impl<'a> TreeReader<'a> {
    /// `(values, syntax) -> TreeReader`: a reader with no lent items, whose
    /// host values are `values` and whose refusals are records in the
    /// host's syntax `syntax`. spec: R8/class-system#c-interface
    pub fn new(values: &'a dyn HostValues, syntax: &'a dyn Syntax) -> Self {
        TreeReader {
            items: RefCell::default(),
            values,
            syntax,
        }
    }

    /// The function table of the reader, whose context is `self`; valid
    /// while `self` lives.
    pub fn table(&self) -> Reader {
        reader_table((self as *const TreeReader<'a>).cast_mut().cast())
    }
}

/// `null`, the node of a run's `NA_real_` item.
static NULL: Tree = Tree::Null;

fn reader_table(context: *mut c_void) -> Reader {
    Reader {
        size: std::mem::size_of::<Reader>() as u32,
        context,
        kind: Some(kind),
        member: Some(member),
        item: Some(item),
        length: Some(length),
        logical: Some(logical),
        number: Some(number),
        string: Some(string),
        doubles: Some(doubles),
        integers: Some(integers),
        logicals: Some(logicals),
        value: Some(host_value),
    }
}

/// The node of `t`.
pub fn node(t: &Tree) -> Node {
    (t as *const Tree).cast()
}

/// The tree of a node, or `None` for an absent one.
///
/// # Safety
///
/// `n` is NULL or a node of a tree that is alive.
unsafe fn value<'a>(n: Node) -> Option<&'a Tree> {
    unsafe { n.cast::<Tree>().as_ref() }
}

fn is_na(x: f64) -> bool {
    x.to_bits() == abi::NA_DOUBLE_BITS
}

/// `(context, err, m) -> Status`: fills `err`, when it is writable, with the
/// record of the refusal `m` ([`Error::fill_record()`]), in the syntax of the
/// reader at `context`, and the neutral syntax for a NULL context; returns
/// [`abi::ERROR`]. A codec that returns the report unchanged has R8 raise the
/// record. spec: R8/class-system#c-interface
fn refuse(context: *mut c_void, err: *mut Error, m: &dyn Message) -> Status {
    if let Some(e) = unsafe { err.as_mut() } {
        let reader = unsafe { context.cast::<TreeReader>().as_ref() };
        let s = reader.map_or(&Neutral as &dyn Syntax, |r| r.syntax);
        e.fill_record(Diagnostic::message(m, s), s);
    }
    abi::ERROR
}

/// `(context, err, member) -> Status`: the refusal of an absent node by the
/// member `member` (`node_absent`).
fn absent(context: *mut c_void, err: *mut Error, member: &str) -> Status {
    let m = NodeAbsent {
        member: member.to_string(),
    };
    refuse(context, err, &m)
}

/// `(context, err, requested, whole, found, item) -> Status`: the refusal of
/// a read of the kind `requested`, of a whole number in the range of an R
/// integer where `whole`, from a node or the item `item` of the kind `found`
/// (`node_kind_mismatch`).
fn mismatch(
    context: *mut c_void,
    err: *mut Error,
    (requested, whole): (NodeKind, bool),
    found: NodeKind,
    item: Option<usize>,
) -> Status {
    let item = item.map(|i| i as u64);
    let m = NodeKindMismatch {
        requested,
        whole,
        found,
        item,
    };
    refuse(context, err, &m)
}

/// `tree -> NodeKind`: the kind of a node, as [`kind`] gives its constant.
fn node_kind(t: &Tree) -> NodeKind {
    match t {
        Tree::Null => NodeKind::Null,
        Tree::Bool(_) => NodeKind::Logical,
        Tree::Num(_) => NodeKind::Number,
        Tree::Str(_) => NodeKind::String,
        Tree::Array(_) | Tree::Doubles(_) => NodeKind::Array,
        Tree::Object(_) => NodeKind::Object,
    }
}

unsafe extern "C" fn kind(_: *mut c_void, n: Node) -> u32 {
    match unsafe { value(n) } {
        None => abi::NODE_ABSENT,
        Some(Tree::Null) => abi::NODE_NULL,
        Some(Tree::Bool(_)) => abi::NODE_LOGICAL,
        Some(Tree::Num(_)) => abi::NODE_NUMBER,
        Some(Tree::Str(_)) => abi::NODE_STRING,
        Some(Tree::Array(_) | Tree::Doubles(_)) => abi::NODE_ARRAY,
        Some(Tree::Object(_)) => abi::NODE_OBJECT,
    }
}

unsafe extern "C" fn member(_: *mut c_void, n: Node, name: *const c_char) -> Node {
    let (Some(t), false) = (unsafe { value(n) }, name.is_null()) else {
        return std::ptr::null();
    };
    let Ok(name) = unsafe { CStr::from_ptr(name) }.to_str() else {
        return std::ptr::null();
    };
    t.get(name).map_or(std::ptr::null(), node)
}

unsafe extern "C" fn item(context: *mut c_void, n: Node, i: usize) -> Node {
    match unsafe { value(n) } {
        Some(Tree::Array(a)) => a.get(i).map_or(std::ptr::null(), node),
        Some(Tree::Doubles(d)) => match d.get(i) {
            None => std::ptr::null(),
            Some(&x) if is_na(x) => node(&NULL),
            Some(&x) => {
                let Some(reader) = (unsafe { context.cast::<TreeReader>().as_ref() }) else {
                    return std::ptr::null();
                };
                let lent = Box::new(Tree::Num(Number::of_f64(x)));
                let p = node(&lent);
                reader.items.borrow_mut().push(lent);
                p
            }
        },
        _ => std::ptr::null(),
    }
}

unsafe extern "C" fn length(_: *mut c_void, n: Node) -> usize {
    match unsafe { value(n) } {
        Some(Tree::Array(a)) => a.len(),
        Some(Tree::Doubles(d)) => d.len(),
        Some(Tree::Object(m)) => m.len(),
        _ => 0,
    }
}

fn logical_of(v: &Tree) -> Option<i32> {
    match v {
        Tree::Bool(b) => Some(i32::from(*b)),
        Tree::Null => Some(abi::NA_INTEGER),
        _ => None,
    }
}

fn number_of(v: &Tree) -> Option<f64> {
    match v {
        Tree::Num(x) => Some(x.as_f64()),
        Tree::Null => Some(f64::from_bits(abi::NA_DOUBLE_BITS)),
        Tree::Str(s) => match &**s {
            "NaN" => Some(f64::NAN),
            "Infinity" => Some(f64::INFINITY),
            "-Infinity" => Some(f64::NEG_INFINITY),
            _ => None,
        },
        _ => None,
    }
}

fn integer_of(v: &Tree) -> Option<i32> {
    match v {
        Tree::Null => Some(abi::NA_INTEGER),
        Tree::Num(x) => whole_i32(x.as_f64()),
        _ => None,
    }
}

/// A whole number within R's integer range.
fn whole_i32(x: f64) -> Option<i32> {
    (x.fract() == 0.0 && (-2147483647.0..=2147483647.0).contains(&x)).then_some(x as i32)
}

unsafe extern "C" fn logical(cx: *mut c_void, n: Node, out: *mut i32, err: *mut Error) -> Status {
    let Some(t) = (unsafe { value(n) }) else {
        return absent(cx, err, "logical");
    };
    match logical_of(t) {
        Some(b) => {
            unsafe { *out = b };
            abi::OK
        }
        None => mismatch(cx, err, (NodeKind::Logical, false), node_kind(t), None),
    }
}

unsafe extern "C" fn number(cx: *mut c_void, n: Node, out: *mut f64, err: *mut Error) -> Status {
    let Some(t) = (unsafe { value(n) }) else {
        return absent(cx, err, "number");
    };
    match number_of(t) {
        Some(x) => {
            unsafe { *out = x };
            abi::OK
        }
        None => mismatch(cx, err, (NodeKind::Number, false), node_kind(t), None),
    }
}

unsafe extern "C" fn string(
    cx: *mut c_void,
    n: Node,
    out: *mut *const c_char,
    len: *mut usize,
    err: *mut Error,
) -> Status {
    match unsafe { value(n) } {
        Some(Tree::Str(s)) => {
            unsafe {
                *out = s.as_ptr().cast();
                *len = s.len();
            }
            abi::OK
        }
        Some(t) => mismatch(cx, err, (NodeKind::String, false), node_kind(t), None),
        None => absent(cx, err, "string"),
    }
}

/// A block read of the member `member` of `R8Reader`: the items
/// `start..start + count` into `out`, each of the kind that `requested`
/// gives, which `f` reads.
struct Block<T> {
    member: &'static str,
    start: usize,
    count: usize,
    out: *mut T,
    requested: (NodeKind, bool),
    f: fn(&Tree) -> Option<T>,
}

/// Reads the block `b` of the node `n` into `b.out`.
///
/// # Safety
///
/// `n` is NULL or a live node, and `b.out` holds `b.count` writable items.
unsafe fn block<T>(cx: *mut c_void, n: Node, b: Block<T>, err: *mut Error) -> Status {
    let a = match unsafe { value(n) } {
        Some(Tree::Array(a)) => a,
        Some(t) => return mismatch(cx, err, (NodeKind::Array, false), node_kind(t), None),
        None => return absent(cx, err, b.member),
    };
    let items = match part(cx, a, b.start, b.count, err) {
        Ok(items) => items,
        Err(status) => return status,
    };
    let out = unsafe { std::slice::from_raw_parts_mut(b.out, b.count) };
    for (k, (o, v)) in out.iter_mut().zip(items).enumerate() {
        match (b.f)(v) {
            Some(x) => *o = x,
            None => return mismatch(cx, err, b.requested, node_kind(v), Some(b.start + k)),
        }
    }
    abi::OK
}

/// The items `start..start + count` of an array or a run, or the refusal of
/// a block past its end (`node_block_out_of_range`).
fn part<T>(
    cx: *mut c_void,
    d: &[T],
    start: usize,
    count: usize,
    err: *mut Error,
) -> Result<&[T], Status> {
    start
        .checked_add(count)
        .and_then(|end| d.get(start..end))
        .ok_or_else(|| {
            let m = NodeBlockOutOfRange {
                start: start as u64,
                count: count as u64,
                length: d.len() as u64,
            };
            refuse(cx, err, &m)
        })
}

unsafe extern "C" fn doubles(
    cx: *mut c_void,
    n: Node,
    start: usize,
    count: usize,
    out: *mut f64,
    err: *mut Error,
) -> Status {
    if let Some(Tree::Doubles(d)) = unsafe { value(n) } {
        // A run holds `null` as `NA_real_`, which is what `number` reads.
        return match part(cx, d, start, count, err) {
            Ok(part) => {
                unsafe { std::ptr::copy_nonoverlapping(part.as_ptr(), out, count) };
                abi::OK
            }
            Err(status) => status,
        };
    }
    let b = Block {
        member: "doubles",
        start,
        count,
        out,
        requested: (NodeKind::Number, false),
        f: number_of,
    };
    unsafe { block(cx, n, b, err) }
}

unsafe extern "C" fn integers(
    cx: *mut c_void,
    n: Node,
    start: usize,
    count: usize,
    out: *mut i32,
    err: *mut Error,
) -> Status {
    if let Some(Tree::Doubles(d)) = unsafe { value(n) } {
        let part = match part(cx, d, start, count, err) {
            Ok(part) => part,
            Err(status) => return status,
        };
        let out = unsafe { std::slice::from_raw_parts_mut(out, count) };
        for (k, (o, &x)) in out.iter_mut().zip(part).enumerate() {
            match if is_na(x) {
                Some(abi::NA_INTEGER)
            } else {
                whole_i32(x)
            } {
                Some(i) => *o = i,
                None => {
                    let whole = (NodeKind::Number, true);
                    return mismatch(cx, err, whole, NodeKind::Number, Some(start + k));
                }
            }
        }
        return abi::OK;
    }
    let b = Block {
        member: "integers",
        start,
        count,
        out,
        requested: (NodeKind::Number, true),
        f: integer_of,
    };
    unsafe { block(cx, n, b, err) }
}

unsafe extern "C" fn logicals(
    cx: *mut c_void,
    n: Node,
    start: usize,
    count: usize,
    out: *mut i32,
    err: *mut Error,
) -> Status {
    let b = Block {
        member: "logicals",
        start,
        count,
        out,
        requested: (NodeKind::Logical, false),
        f: logical_of,
    };
    unsafe { block(cx, n, b, err) }
}

unsafe extern "C" fn host_value(
    context: *mut c_void,
    n: Node,
    kind: u32,
    name: *const c_char,
    out: *mut Sexp,
    err: *mut Error,
) -> Status {
    // The pointers that the call reads, of which a NULL one is
    // `pointer_null`.
    let null: Vec<String> = [
        ("context", context.is_null()),
        ("name", name.is_null()),
        ("out", out.is_null()),
    ]
    .into_iter()
    .filter(|&(_, is_null)| is_null)
    .map(|(a, _)| a.to_string())
    .collect();
    if !null.is_empty() {
        let m = PointerNull {
            table: FunctionTable::Reader,
            service: "value".to_string(),
            arguments: null,
        };
        return refuse(context, err, &m);
    }
    let Some(t) = (unsafe { value(n) }) else {
        return absent(context, err, "value");
    };
    // The context is not NULL, which the check above refuses.
    let reader = unsafe { &*context.cast::<TreeReader>() };
    let q = match unsafe { CStr::from_ptr(name) }.to_str() {
        Err(e) => {
            let m = TypeNameNotUtf8 {
                offset: e.valid_up_to() as u64,
            };
            return refuse(context, err, &m);
        }
        Ok(s) => match QualifiedName::parse(s) {
            Ok(q) => q,
            Err(_) => {
                let m = TypeNameInvalid {
                    name: GivenName(Some(s.to_string())),
                    example: "pkg::Model".to_string(),
                };
                return refuse(context, err, &m);
            }
        },
    };
    let ty = match kind {
        abi::VALUE_TYPE => FieldType::Named { name: q },
        abi::VALUE_SUBTYPE => FieldType::Subtype { of: q },
        abi::VALUE_IMPLEMENTOR => FieldType::Dyn { r#trait: q },
        _ => {
            let m = ReaderValueKindInvalid { kind: kind as u64 };
            return refuse(context, err, &m);
        }
    };
    match reader.values.value(t, &ty) {
        Ok(v) => {
            unsafe { *out = v };
            abi::OK
        }
        Err(f) => {
            if let Some(e) = unsafe { err.as_mut() } {
                *e = *f.report;
            }
            f.status
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    /// The failure of the status `status` whose report holds `code` and
    /// `message`.
    fn failure(status: Status, code: &str, message: &str) -> HostFailure {
        let mut report = Box::new(Error {
            code: [0; 64],
            message: [0; 1024],
        });
        report.fill(code, message);
        HostFailure { status, report }
    }

    /// A host whose value of a node is its address, for `subtype(demo::A)`,
    /// and that holds a jump of R for `demo::Jump`.
    struct Addresses;

    impl HostValues for Addresses {
        fn value(&self, node: &Tree, ty: &FieldType) -> Result<Sexp, HostFailure> {
            match ty {
                FieldType::Subtype { of } if of.to_string() == "demo::A" => {
                    Ok((node as *const Tree).cast_mut().cast())
                }
                FieldType::Named { name } if name.to_string() == "demo::Jump" => {
                    Err(failure(abi::UNWIND, abi::CODE_UNWIND, "R jumped"))
                }
                other => Err(failure(abi::ERROR, "other_type", &format!("{other:?}"))),
            }
        }
    }

    #[test]
    fn reads_a_node_as_a_host_value() {
        let t: Tree = serde_json::from_str(r#"{"a": {"$type": "demo::A"}}"#).unwrap();
        let reader = TreeReader::new(&Addresses, &Neutral);
        let r = reader.table();
        unsafe {
            let a = r.member.unwrap()(r.context, node(&t), c"a".as_ptr());
            let read = |n: Node, kind: u32, name: &CStr| {
                let mut out: Sexp = std::ptr::null_mut();
                let mut e = Error {
                    code: [0; 64],
                    message: [0; 1024],
                };
                let status = r.value.unwrap()(r.context, n, kind, name.as_ptr(), &mut out, &mut e);
                let code = CStr::from_ptr(e.code.as_ptr())
                    .to_str()
                    .unwrap()
                    .to_string();
                (status, out, code)
            };
            let (status, out, _) = read(a, abi::VALUE_SUBTYPE, c"demo::A");
            assert_eq!((status, out.cast_const()), (abi::OK, a));
            for (n, kind, name, code) in [
                (a, abi::VALUE_IMPLEMENTOR, c"demo::A", "other_type"),
                (a, abi::VALUE_TYPE, c"demo::A", "other_type"),
                (a, 9, c"demo::A", "reader_value_kind_invalid"),
                (a, abi::VALUE_SUBTYPE, c"A", "type_name_invalid"),
                (a, abi::VALUE_SUBTYPE, c"demo::\xff", "type_name_not_utf8"),
                (
                    std::ptr::null(),
                    abi::VALUE_SUBTYPE,
                    c"demo::A",
                    "node_absent",
                ),
            ] {
                let (status, _, found) = read(n, kind, name);
                assert_eq!((status, found.as_str()), (abi::ERROR, code));
            }
            // A jump that the host holds is R8_UNWIND, as the R8Api functions
            // report it.
            let (status, _, code) = read(a, abi::VALUE_TYPE, c"demo::Jump");
            assert_eq!((status, code.as_str()), (abi::UNWIND, abi::CODE_UNWIND));
        }
    }

    #[test]
    fn reads_a_tree_through_the_table() {
        let t: Tree = serde_json::from_str(
            r#"{"a": [1.5, null, "Infinity"], "r": [1, null, 2.5], "n": [1, 2, null], "s": "x", "b": true}"#,
        )
        .unwrap();
        let reader = TreeReader::new(&Addresses, &Neutral);
        let r = reader.table();
        let root = node(&t);
        unsafe {
            let ctx = r.context;
            assert_eq!(r.kind.unwrap()(ctx, root), abi::NODE_OBJECT);
            let a = r.member.unwrap()(ctx, root, c"a".as_ptr());
            assert_eq!(r.length.unwrap()(ctx, a), 3);
            let mut out = [0.0; 3];
            assert_eq!(
                r.doubles.unwrap()(ctx, a, 0, 3, out.as_mut_ptr(), std::ptr::null_mut()),
                abi::OK
            );
            assert_eq!(out[0], 1.5);
            assert_eq!(out[1].to_bits(), abi::NA_DOUBLE_BITS);
            assert_eq!(out[2], f64::INFINITY);
            let run = r.member.unwrap()(ctx, root, c"r".as_ptr());
            assert_eq!(r.kind.unwrap()(ctx, run), abi::NODE_ARRAY);
            assert_eq!(
                r.doubles.unwrap()(ctx, run, 0, 3, out.as_mut_ptr(), std::ptr::null_mut()),
                abi::OK
            );
            assert_eq!((out[0], out[2]), (1.0, 2.5));
            assert_eq!(out[1].to_bits(), abi::NA_DOUBLE_BITS);
            let second = r.item.unwrap()(ctx, run, 2);
            let mut x = 0.0;
            assert_eq!(
                r.number.unwrap()(ctx, second, &mut x, std::ptr::null_mut()),
                abi::OK
            );
            assert_eq!(x, 2.5);
            assert_eq!(
                r.kind.unwrap()(ctx, r.item.unwrap()(ctx, run, 1)),
                abi::NODE_NULL
            );
            let n = r.member.unwrap()(ctx, root, c"n".as_ptr());
            let mut ints = [0; 3];
            assert_eq!(
                r.integers.unwrap()(ctx, n, 0, 3, ints.as_mut_ptr(), std::ptr::null_mut()),
                abi::OK
            );
            assert_eq!(ints, [1, 2, abi::NA_INTEGER]);
            assert_eq!(
                r.doubles.unwrap()(ctx, run, 2, 2, out.as_mut_ptr(), std::ptr::null_mut()),
                abi::ERROR
            );
            assert!(r.member.unwrap()(ctx, root, c"missing".as_ptr()).is_null());
            let s = r.member.unwrap()(ctx, root, c"s".as_ptr());
            let (mut p, mut len) = (std::ptr::null(), 0);
            assert_eq!(
                r.string.unwrap()(ctx, s, &mut p, &mut len, std::ptr::null_mut()),
                abi::OK
            );
            assert_eq!(std::slice::from_raw_parts(p.cast::<u8>(), len), b"x");
        }
    }

    /// `f -> "code: headline"`: the record that the read `f` fills, which
    /// `take_if_matches()` takes from its report.
    unsafe fn refusal(f: impl FnOnce(*mut Error) -> Status) -> String {
        let mut e = Error {
            code: [0; 64],
            message: [0; 1024],
        };
        assert_eq!(f(&mut e), abi::ERROR);
        let d = abi::take_if_matches(&e, &Neutral).expect("the reader keeps its record");
        format!("{}: {}", d.code, d.headline)
    }

    /// Each refusal of the reader is the record of its code, which a codec
    /// that returns the report unchanged has R8 raise.
    #[test]
    fn each_refusal_of_the_reader_is_its_record() {
        let json = r#"{"s": "x", "a": [1, "y"], "r": [1, 2.5], "b": [true]}"#;
        let t: Tree = serde_json::from_str(json).unwrap();
        let reader = TreeReader::new(&Addresses, &Neutral);
        let r = reader.table();
        let (cx, root, none): (_, _, Node) = (r.context, node(&t), std::ptr::null());
        let (mut x, mut ints, mut out) = (0.0, [0; 2], [0.0; 2]);
        let (mut p, mut len, mut v) = (std::ptr::null(), 0, std::ptr::null_mut());
        unsafe {
            let at = |name: &CStr| r.member.unwrap()(cx, root, name.as_ptr());
            let (s, a, run, b) = (at(c"s"), at(c"a"), at(c"r"), at(c"b"));
            let ints = ints.as_mut_ptr();
            let out = out.as_mut_ptr();
            let value = |cx, name: &CStr, kind, v| {
                refusal(|e| r.value.unwrap()(cx, root, kind, name.as_ptr(), v, e))
            };
            let found = [
                refusal(|e| r.number.unwrap()(cx, s, &mut x, e)),
                refusal(|e| r.logical.unwrap()(cx, root, ints, e)),
                refusal(|e| r.string.unwrap()(cx, a, &mut p, &mut len, e)),
                refusal(|e| r.doubles.unwrap()(cx, s, 0, 1, out, e)),
                refusal(|e| r.doubles.unwrap()(cx, a, 0, 2, out, e)),
                refusal(|e| r.integers.unwrap()(cx, run, 0, 2, ints, e)),
                refusal(|e| r.logicals.unwrap()(cx, b, 1, 1, ints, e)),
                refusal(|e| r.doubles.unwrap()(cx, run, 1, 2, out, e)),
                refusal(|e| r.number.unwrap()(cx, none, &mut x, e)),
                refusal(|e| r.integers.unwrap()(cx, none, 0, 1, ints, e)),
                refusal(|e| {
                    r.value.unwrap()(std::ptr::null_mut(), root, 0, std::ptr::null(), &mut v, e)
                }),
                value(cx, c"demo::A", 7, &mut v),
                value(cx, c"demo::\xff", abi::VALUE_TYPE, &mut v),
                value(cx, c"A", abi::VALUE_TYPE, &mut v),
            ];
            let expected = [
                "node_kind_mismatch: The codec reads a node as a number; the node is a string.",
                "node_kind_mismatch: The codec reads a node as a logical; the node is an object.",
                "node_kind_mismatch: The codec reads a node as a string; the node is an array.",
                "node_kind_mismatch: The codec reads a node as an array; the node is a string.",
                "node_kind_mismatch: The codec reads item 1 of an array as a number; the item is a string.",
                "node_kind_mismatch: The codec reads item 1 of an array as a whole number; the item is a number outside R's integers or with a fraction.",
                "node_block_out_of_range: The codec reads 1 item from index 1 of an array of 1 item, past its end.",
                "node_block_out_of_range: The codec reads 2 items from index 1 of an array of 2 items, past its end.",
                "node_absent: `R8Reader.number` received an absent node, a member or an item that the value does not hold.",
                "node_absent: `R8Reader.integers` received an absent node, a member or an item that the value does not hold.",
                "pointer_null: `R8Reader.value` received a null pointer for `context` or `name`.",
                "reader_value_kind_invalid: `R8Reader.value` received the kind 7, which is not an `R8_VALUE_*` constant.",
                "type_name_not_utf8: The type name given to `R8Reader.value` is not UTF-8 from its byte 6.",
                "type_name_invalid: A type name is an R8 name, such as \"pkg::Model\" (`A` is not a qualified name of the form `namespace::Name`).",
            ];
            assert_eq!(found, expected);
        }
    }
}
