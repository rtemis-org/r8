"""R8: the prototype of `proto/`, whose values live in Rust."""

import json
from copy import replace

import r8_proto
from checks import OBJECTIVE, WIDE


def _field(name, kind, **more):
    return {"name": name, "type": kind, "description": ""} | more


def _option(kind):
    return {"kind": "option", "inner": kind}


_fraction = {"kind": "double", "exclusive_min": 0.0, "max": 1.0}
_from_1 = {"kind": "integer", "min": 1}
_paths = [{"val": [n]} for n in ("early_stopping_rounds", "n_trees", "objective")]
_gbm = {
    "kind": "struct",
    "name": "GBM",
    "description": "",
    "version": 1,
    "fields": [
        _field("learning_rate", _fraction),
        _field("subsample", _fraction),
        _field("colsample", _fraction),
        _field("n_trees", _from_1),
        _field("max_depth", {"kind": "integer", "min": 1, "max": 32}),
        _field("objective", {"kind": "character", "pattern": OBJECTIVE}),
        _field("num_class", _option({"kind": "integer", "min": 2})),
        _field("early_stopping_rounds", _option(_from_1)),
        _field("seed", _option({"kind": "integer"})),
        _field("verbose", {"kind": "logical"}),
        _field("weights", {"kind": "vec", "element": {"kind": "double", "min": 0.0}}),
        _field("feature_idx", {"kind": "vec", "element": _from_1}),
    ],
    "rules": [
        {
            "id": "early_stop_below_trees",
            "invariant": {"<": _paths[:2]},
            "when": {"!": [{"is_null": [_paths[0]]}]},
            "description": "early_stopping_rounds is below n_trees.",
        },
        {
            "id": "num_class_iff_multiclass",
            "invariant": {
                "===": [
                    {"===": [_paths[2], "multiclass"]},
                    {"!": [{"is_null": [{"val": ["num_class"]}]}]},
                ]
            },
            "description": "num_class is present exactly when the objective is multiclass.",
        },
    ],
}
_unit = {"kind": "double", "min": 0.0, "max": 1.0}
_wide = {
    "kind": "struct",
    "name": "Wide20",
    "description": "",
    "version": 1,
    "fields": [_field(n, _unit, default=0.1) for n in WIDE],
}
_ir = json.dumps({"$ir": 1, "namespace": "bench", "types": [_gbm, _wide]})

NOTES = (
    "Lists the problems of every field and rule, and stops at the first name that is no "
    "field. Holds typed cells: numbers, the `str` given, and for each vector one object "
    "of its own numbers, an integer in 32 bits, which a read gives. Checks a default at "
    "the declaration, and again in a construction only where a rule reads one. A value "
    "does not change. A copy checks the field that changes and the rules that read it, "
    "and shares the other fields."
)
GBM = GBMArray = r8_proto.compile_type(_ir, "bench::GBM")
Wide20 = r8_proto.compile_type(_ir, "bench::Wide20")
USES = {
    "validate": r8_proto.validate,
    "replace": replace,
    "content_hash": r8_proto.content_hash,
}
WRITE = None
WRITE_WIDE = None
COPY = "replace(x, n_trees=200)"
VALIDATE = "validate(x)"
