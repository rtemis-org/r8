//! The arguments of Emscripten's linker for the module, which `src/main.rs` exports.

/// The names of the C functions that `source` defines, as the linker writes them, so that the
/// module exports each of them.
fn exported(source: &str) -> Vec<String> {
    let defined = source.split("extern \"C\" fn ").skip(1);
    let names = defined.filter_map(|after| after.split('(').next());
    names.map(|name| format!("_{name}")).collect()
}

fn main() {
    println!("cargo::rerun-if-changed=src/imports.js");
    println!("cargo::rerun-if-changed=src/main.rs");
    if std::env::var("CARGO_CFG_TARGET_OS").as_deref() != Ok("emscripten") {
        return;
    }
    let imports = format!("--js-library={}/src/imports.js", env!("CARGO_MANIFEST_DIR"));
    let source = include_str!("src/main.rs");
    let exported = format!(
        "-sEXPORTED_FUNCTIONS=_main,_malloc,_free,{}",
        exported(source).join(",")
    );
    for argument in [
        &imports,
        &exported,
        "-sEXPORTED_RUNTIME_METHODS=FS,lengthBytesUTF8,stringToNewUTF8",
        "-sMODULARIZE",
        "-sEXPORT_ES6",
        "-sENVIRONMENT=web,worker,node",
        "-sFORCE_FILESYSTEM",
        // The memory grows to what 32 bits address.
        "-sALLOW_MEMORY_GROWTH",
        "-sMAXIMUM_MEMORY=4GB",
        "-sSTACK_SIZE=4MB",
        "-O2",
    ] {
        println!("cargo::rustc-link-arg-bins={argument}");
    }
}
