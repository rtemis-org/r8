//! A power beside missing cells with a library's `pow()` that gives a `NaN` for
//! each signaling `NaN`, as glibc's does: R's missing double is one. The host's
//! power function is that of the process, so this binary holds one test.

use rtemis_r8::abi::NA_DOUBLE_BITS;
use rtemis_r8::access::Json;
use rtemis_r8::ir::{IrDocument, Logic, TypeDef};
use rtemis_r8::math::set_host_power;
use rtemis_r8::name::QualifiedName;
use rtemis_r8::rules::calc::{Data, NoFunctions, Output, compute, compute_into};
use rtemis_r8::rules::{DocumentSet, NoLookup, TypeLookup};
use serde_json::{Value, json};

/// `pow()` of glibc: for a signaling `NaN`, the quiet one of the sum.
extern "C" fn power(x: f64, y: f64) -> f64 {
    let is_signaling = |v: f64| v.is_nan() && v.to_bits() & (1 << 51) == 0;
    if is_signaling(x) || is_signaling(y) {
        x + y
    } else {
        x.powf(y)
    }
}

/// A host's buffer for the one column.
struct Buffer(Vec<f64>);

impl Output for Buffer {
    fn doubles(&mut self, _: usize, n: usize) -> Option<&mut [f64]> {
        self.0 = vec![0.5; n];
        Some(&mut self.0)
    }
}

#[test]
fn a_power_with_a_missing_operand_is_missing() {
    set_host_power(power);
    assert!(power(1.0, f64::from_bits(NA_DOUBLE_BITS)).is_nan());
    let ir = json!({
        "$ir": 1,
        "namespace": "ns",
        "types": [{
            "kind": "table", "name": "T", "description": "", "version": 1,
            "columns": [
                {"name": "x", "type": {"kind": "double", "allow_missing": true}, "description": ""},
                {"name": "y", "type": {"kind": "double", "allow_missing": true}, "description": ""}
            ]
        }],
        "functions": []
    });
    let docs = DocumentSet::from(vec![
        IrDocument::from_json(&ir.to_string(), &NoLookup).unwrap(),
    ]);
    let q = QualifiedName::parse("ns::T").unwrap();
    let Some(TypeDef::Table(def)) = docs.find(&q).cloned() else {
        panic!("a table")
    };
    let input = json!({
        "$length": 7,
        "x": [1.0, null, 1.0, 2.0, null, 2.0, null],
        "y": [null, 0.0, 0.0, null, 1.7, 3.0, 3.0]
    });
    let (x, y) = (json!({"val": ["x"]}), json!({"val": ["y"]}));
    let one = Some(1.0);
    let cases: [(Value, [Option<f64>; 7]); 5] = [
        (
            json!({"^": [x, y]}),
            [None, None, one, None, None, Some(8.0), None],
        ),
        (json!({"^": [1, y]}), [None, one, one, None, one, one, one]),
        (json!({"^": [x, 0]}), [one, None, one, one, None, one, None]),
        (
            json!({"^": [x, 5]}),
            [one, None, one, Some(32.0), None, Some(32.0), None],
        ),
        // A power that is an operand is computed in a block.
        (
            json!({"-": [{"^": [x, y]}, 1]}),
            [None, None, Some(0.0), None, None, Some(7.0), None],
        ),
    ];
    for (e, expected) in cases {
        let bits = |v: &[f64]| v.iter().map(|v| v.to_bits()).collect::<Vec<_>>();
        let expected = expected.map(|v| v.map_or(NA_DOUBLE_BITS, f64::to_bits));
        let e = Logic::from_value(&e).unwrap();
        let table = Json::new(&input);
        let held = compute(table, &def, &[], &[&e], &[], &docs, &NoFunctions, false, 1).unwrap();
        let Some(Data::Double(held)) = &held.columns[0].data else {
            panic!("doubles")
        };
        assert_eq!(bits(held), expected, "{e:?}");
        let mut out = Buffer(Vec::new());
        compute_into(
            table,
            &def,
            &[],
            &[&e],
            &[],
            &docs,
            &NoFunctions,
            false,
            1,
            &mut out,
            None,
        )
        .unwrap();
        assert_eq!(bits(&out.0), expected, "{e:?}, in place");
    }
}
