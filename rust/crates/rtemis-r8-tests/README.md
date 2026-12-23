# rtemis-r8-tests

The integration tests of [`rtemis-r8`](../rtemis-r8), which read its public interface alone. The crate is not published, so that no published or vendored copy of `rtemis-r8` carries the tests; the unit tests are in the sources of `rtemis-r8`.

- **Corpus:** `tests/conformance.rs` runs the [conformance corpus](../../../conformance).
- **Fixtures:** `tests/fixtures/` and `tests/baseline/` hold the files that the tests compare with.

In `rust/`, a run, and the runs that write the compared files again:

```sh
cargo test -p rtemis-r8-tests
R8_UPDATE_CORPUS=1 cargo test -p rtemis-r8-tests --test conformance
R8_UPDATE_SCHEMA=1 cargo test -p rtemis-r8-tests --test schema
```
