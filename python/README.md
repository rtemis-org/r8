# rtemis-r8 for Python

The Python binding of R8, in development: the module `rtemis.r8._core` runs the Rust core on Python's objects, and the package exports no interface of its own yet. It is not on PyPI.

The binding checks declarations, validates values, and gives their canonical form, their content hash, and their `.r8d` file. The [conformance corpus](../conformance) runs over it.

## Development

The build needs Python 3.13 or later, [`uv`](https://docs.astral.sh/uv/), Rust, and [`just`](https://just.systems).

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
| `tests/` | The conformance corpus and the tests of Python's own objects |
| `bench/` | The time of a value against dataclasses, attrs, pydantic, and msgspec, on a prototype whose values live in Rust (`bench/proto/`) |
