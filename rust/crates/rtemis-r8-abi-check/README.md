# rtemis-r8-abi-check

Tests that the C header [`R8.h`](../../../r/inst/include/R8.h) and the Rust types of `rtemis_r8::abi` describe one interface. The crate is not published.

- **Structs:** the build script compiles `csrc/struct_offsets.c` against the header, and a test compares the size and the offsets of each struct, and the constants, with Rust's.
- **Functions:** `csrc/signatures.c` states the type of each function as the Rust types spell it. A header of another type fails the build.

A change of the interface changes the header and the Rust types together, and then writes the signatures again, in `rust/`:

```sh
R8_UPDATE_SIGNATURES=1 cargo test -p rtemis-r8-abi-check
```
