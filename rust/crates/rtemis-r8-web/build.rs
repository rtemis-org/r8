//! The arguments of Emscripten's linker for the module, which `src/main.rs` exports.

fn main() {
    println!("cargo::rerun-if-changed=src/imports.js");
    if std::env::var("CARGO_CFG_TARGET_OS").as_deref() != Ok("emscripten") {
        return;
    }
    let imports = format!("--js-library={}/src/imports.js", env!("CARGO_MANIFEST_DIR"));
    let exported = "-sEXPORTED_FUNCTIONS=_main,_malloc,_free,_r8_run,_r8_page,_r8_release,\
                    _r8_help,_r8_complete,_r8_call_help,_r8_is_complete,_r8_values,_r8_columns,_r8_remove,_r8_levels,\
                    _r8_describe,_r8_restarted,_r8_open,_r8_table,_r8_table_columns,_r8_filter,\
                    _r8_summarize,_r8_arrays";
    for argument in [
        &imports,
        exported,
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
