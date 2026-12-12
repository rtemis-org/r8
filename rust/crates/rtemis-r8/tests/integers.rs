//! A whole number given for `type_integer()` beyond its range: the problem
//! `out_of_range`, whose value found is the number given, in every host. A
//! number that an `i64` holds is shown by its digits; a double that an `i64`
//! does not hold is shown as the double. The corpus cases are
//! `mtry-beyond-64-bits` and `mtry-negative-beyond-64-bits` in
//! `conformance/decode/svm.json`.
//! spec: R8/class-system#validation

use rtemis_r8::access::integer_of_double;
use rtemis_r8::ir::{IrDocument, check_document};
use rtemis_r8::name::QualifiedName;
use rtemis_r8::rules::Shown;
use rtemis_r8::validate::validate;
use serde_json::{Value, json};

fn document() -> IrDocument {
    let doc: IrDocument = rtemis_r8::ir::Mirrored::from_value(
        json!({
            "$ir": 1,
            "namespace": "ns",
            "types": [
                {
                    "kind": "struct", "name": "S", "description": "", "version": 1,
                    "fields": [
                        {"name": "n", "type": {"kind": "integer"}},
                        {"name": "v", "type": {"kind": "vec", "element": {"kind": "integer"}}}
                    ]
                }
            ]
        }),
        &rtemis_r8::rules::NoLookup,
    )
    .unwrap();
    assert_eq!(check_document(&doc), vec![]);
    doc
}

/// The code, the path, and the value found of each error of `v`.
fn errors(v: Value) -> Vec<(&'static str, String, Option<Shown>)> {
    let ty = QualifiedName::parse("ns::S").unwrap();
    validate(&v, &ty, &document())
        .into_iter()
        .map(|e| (e.code, e.path, e.found))
        .collect()
}

fn number(text: &str) -> Option<Shown> {
    Some(Shown::Number(text.to_string()))
}

#[test]
fn a_number_beyond_64_bits_is_out_of_range_and_shown_as_given() {
    for (x, shown) in [(json!(1e30), "1e+30"), (json!(-1e30), "-1e+30")] {
        assert_eq!(
            errors(json!({"n": x, "v": [1]})),
            vec![("out_of_range", "/n".to_string(), number(shown))]
        );
        assert_eq!(
            errors(json!({"n": 1, "v": [1, x]})),
            vec![("out_of_range", "/v/1".to_string(), number(shown))]
        );
    }
}

#[test]
fn a_number_of_64_bits_beyond_the_range_is_shown_by_its_digits() {
    for (x, shown) in [
        (json!(3_000_000_000_i64), "3000000000"),
        (json!(4_611_686_018_427_387_904_i64), "4611686018427387904"),
        (
            json!(-9_223_372_036_854_775_808_i64),
            "-9223372036854775808",
        ),
        // JSON's numbers are doubles: the nearest double of 2^53 + 1.
        (json!(9_007_199_254_740_993_i64), "9007199254740992"),
    ] {
        assert_eq!(
            errors(json!({"n": x, "v": [1]})),
            vec![("out_of_range", "/n".to_string(), number(shown))]
        );
    }
}

#[test]
fn a_double_reads_as_an_integer_where_an_i64_holds_it() {
    assert_eq!(integer_of_double(-0.0), Ok(0));
    assert_eq!(integer_of_double(2.0_f64.powi(62)), Ok(1 << 62));
    assert_eq!(integer_of_double(-(2.0_f64.powi(63))), Ok(i64::MIN));
    let code = |x: f64| integer_of_double(x).unwrap_err().code;
    assert_eq!(code(2.0_f64.powi(63)), "out_of_range");
    assert_eq!(code(-(2.0_f64.powi(64))), "out_of_range");
    assert_eq!(code(1.5), "not_integer");
    assert_eq!(code(f64::INFINITY), "not_integer");
    assert_eq!(code(f64::NAN), "not_integer");
}
