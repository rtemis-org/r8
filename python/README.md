# rtemis-r8 for Python

The Python binding of [R8](https://github.com/rtemis-org/r8), a type system whose structs, enums, and tables R and Python share: one declaration, one check, and one file. It is in development, and its names can change. It needs Python 3.14 or later. The [guide](https://docs.rtemis.org/python/r8) shows each part.

A class of `r8.Struct` declares a type:

```python
from rtemis import r8
from rtemis.r8 import col


class GBM(
    r8.Struct, namespace="demo", rules=r8.rule(col.learning_rate <= 0.5, id="RATE")
):
    n_trees: int = r8.field(r8.type_integer(min=1), default=100)
    learning_rate: float = r8.type_double(exclusive_min=0)
    weights: r8.Vec[float] = r8.type_vec(r8.type_double(min=0))
```

The core checks the declaration, and `GBM(learning_rate=0.1, weights=[0.5, 1.0])` makes a value, checked against it. A class of `r8.Enum` declares an enum, whose variants are classes of `r8.Variant` within it. A class of `r8.Table` declares a table, and `r8.write()` and `r8.read()` write and read the `.r8d` file of a value or a table, which R reads as well. The notebook [visits.ipynb](https://github.com/rtemis-org/r8/blob/devel/python/examples/visits.ipynb) shows each step. The module `rtemis.r8._core` runs the Rust core on Python's own objects.

The binding checks declarations, validates values, and gives their canonical form, their content hash, and their `.r8d` file. The [conformance corpus](https://github.com/rtemis-org/r8/tree/devel/conformance) runs over it.

## Development

The build needs Python 3.14 or later, [`uv`](https://docs.astral.sh/uv/), Rust, and [`just`](https://just.systems).

```sh
just test       # build the module, and run the tests
just check      # rustfmt, clippy, ruff, and ty
just install    # build the release wheel into the activated environment
just bench short
```

| Directory | Contents |
|---|---|
| `src/` | The binding crate: the capture of a value, its reading by the core, and the objects of a value read |
| `rtemis/r8/` | The Python package and the types of its compiled module |
| `examples/` | Notebooks, whose output the tests compare with a run |
| `tests/` | The conformance corpus and the tests of Python's own objects |
| `bench/` | The time of a value against dataclasses, attrs, pydantic, and msgspec, on a prototype whose values live in Rust (`bench/proto/`) |
