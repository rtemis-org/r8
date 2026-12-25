//! R's reader of R8's settings (`rtemis_r8::settings`): the value of a setting
//! that a call takes at that moment, read from R's sources in the order of the
//! core's list, and the texts of its message and of the table of `r8setting()`.
//! An option is read at each call; an environment variable gives the value that
//! R8 read when it loaded (`r8_read_environment()`), which each call checks
//! against the setting's type.
//!
//! spec: R8/class-system#settings

use std::cell::RefCell;
use std::ffi::CString;

use extendr_api::prelude::*;
use extendr_api::{Error, Result, SEXP};
use extendr_ffi::{Rf_install, SEXPTYPE};
use rtemis_r8::settings::{self, Builtin, Setting, Source};
use rtemis_r8::text::{ColorDepth, Facts, HostKind, OutputType, color_depth, determine};

use crate::rview::{is_null, list_member, sexptype, string_elt, xlen};

/// The environment variables of R8's settings, each with its value: `None`
/// for a variable that is unset or empty.
type EnvValues = Vec<(&'static str, Option<String>)>;

thread_local! {
    /// The environment variables of R8's settings ([`Source::Env`]), each with
    /// the value that R8 read when it loaded (`r8_read_environment()`). R runs
    /// R8 on one thread.
    static ENV: RefCell<Option<EnvValues>> = const { RefCell::new(None) };
    /// The last reading of the machine's memory that the built-in value of
    /// `memory_limit` gave, which its message states (`r8_setting_text()`).
    static READING: RefCell<Option<rtemis_r8::memory::Reading>> = const { RefCell::new(None) };
}

/// The environment variables of R8's settings, read from the process.
fn read_environment() -> EnvValues {
    settings::SETTINGS
        .iter()
        .flat_map(|s| s.r_sources.iter())
        .filter_map(|source| match source {
            Source::Env(name) => Some(*name),
            _ => None,
        })
        .map(|name| {
            let value = std::env::var_os(name)
                .filter(|v| !v.is_empty())
                .map(|v| v.to_string_lossy().into_owned());
            (name, value)
        })
        .collect()
}

/// `f` of the value of the environment variable `name` of a setting, as R8 read
/// it when it loaded, without a copy; the variables are read here where R8 has
/// not read them.
pub(crate) fn with_env_value<T>(name: &str, f: impl FnOnce(Option<&str>) -> T) -> T {
    ENV.with(|e| {
        let mut e = e.borrow_mut();
        let vars = e.get_or_insert_with(read_environment);
        f(vars
            .iter()
            .find(|(n, _)| *n == name)
            .and_then(|(_, v)| v.as_deref()))
    })
}

/// Reads the environment variables of R8's settings (`R8_OUTPUT_TYPE`,
/// `R8_STRING_WRITES`, `R8_MEMORY_LIMIT`), whose values every later call
/// takes: `.onLoad` reads them, and R8's tests read them again where they set
/// one.
/// @return `NULL`.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_read_environment() {
    let vars = read_environment();
    ENV.with(|e| *e.borrow_mut() = Some(vars));
}

/// The setting of the key `key`.
fn setting_of(key: &str) -> Result<&'static Setting> {
    settings::setting(key).ok_or_else(|| Error::Other(format!("R8 has no setting `{key}`")))
}

/// What a source of a setting holds.
enum Held {
    /// A value of the setting's type, in its stored form.
    Value(Robj),
    /// A value of another type: the source's name, such as `r8.table_style`,
    /// and the value.
    Refused(&'static str, Robj),
}

/// The value of the R option `name`, or `NULL`.
fn option_value(name: &str) -> Result<SEXP> {
    let c = CString::new(name).map_err(|e| Error::Other(e.to_string()))?;
    Ok(crate::rview::option(unsafe { Rf_install(c.as_ptr()) }))
}

/// The value of the environment variable `text` of `setting` as R holds it:
/// for a setting of a number of bytes, `memory_limit`, the number that the
/// text writes, such as `64e9` or `Inf`, where it writes one; otherwise the
/// text, which the setting's type checks.
fn env_robj(setting: &Setting, text: &str) -> Robj {
    if setting.argument == Some("bytes")
        && let Ok(x) = text.trim().parse::<f64>()
    {
        return Robj::from(x);
    }
    Robj::from(text)
}

/// `v`, the value of the source `name`, checked against the declared type of
/// `setting`, in its stored form; a theme is an object that
/// `crate::text::is_theme()` accepts. `None` for `NULL`.
fn check_value(setting: &Setting, name: &'static str, v: SEXP) -> Result<Option<Held>> {
    if is_null(v) {
        return Ok(None);
    }
    let x = unsafe { Robj::from_sexp(v) };
    let Some(ty) = setting.argument.and_then(rtemis_r8::arguments::field_type) else {
        return Ok(Some(if crate::text::is_theme(v) {
            Held::Value(x)
        } else {
            Held::Refused(name, x)
        }));
    };
    let docs = crate::declare::registry().snapshot();
    if !crate::signature::errors_of(v, &ty, &docs, Some(name)).is_empty() {
        return Ok(Some(Held::Refused(name, x)));
    }
    Ok(Some(Held::Value(
        crate::construct::normalize(v, &ty, &*docs)?.unwrap_or(x),
    )))
}

/// What the option or the environment variable `source` of `setting` holds,
/// the variable as R8 read it when it loaded, checked against the setting's
/// type; `None` for one without a value and for any other source.
fn given_value(setting: &Setting, source: Source) -> Result<Option<Held>> {
    match source {
        Source::Option(name) => check_value(setting, name, option_value(name)?),
        Source::Env(name) => match with_env_value(name, |v| v.map(|t| env_robj(setting, t))) {
            Some(v) => check_value(setting, name, unsafe { v.get() }),
            None => Ok(None),
        },
        Source::RunningPrint | Source::Detected | Source::Builtin => Ok(None),
    }
}

/// The facts of the session that R gathers (`output_facts()`): `no_color`,
/// `knitr`, `terminal`, and `truecolor`, logical; and `host`, `positron`,
/// `rstudio`, `rstudio_color`, `no_ansi_gui`, or `other`.
fn session_facts(facts: SEXP) -> Facts {
    let flag = |name: &str| {
        list_member(facts, name).is_some_and(|v| {
            sexptype(v) == SEXPTYPE::LGLSXP && xlen(v) == 1 && crate::rview::int_elt(v, 0) == 1
        })
    };
    let host = list_member(facts, "host").and_then(|v| string_elt(v, 0));
    let host = match host.as_deref() {
        Some("positron") => HostKind::Positron,
        Some("rstudio") => HostKind::RStudio {
            console_color: false,
        },
        Some("rstudio_color") => HostKind::RStudio {
            console_color: true,
        },
        Some("no_ansi_gui") => HostKind::NoAnsiGui,
        _ => HostKind::Other,
    };
    Facts {
        no_color: flag("no_color"),
        knitr: flag("knitr"),
        host,
        terminal: flag("terminal"),
        truecolor: flag("truecolor"),
    }
}

/// What the first of R's sources of `setting` that holds a value holds, with
/// its position among them (`rtemis_r8::settings::first()`). The running print
/// is `running` of `facts`, checked when the print began; an option and an
/// environment variable are checked against the setting's type
/// (`given_value()`); the session gives an output type from `facts`
/// (`session_facts()`); and the built-in value is the core's.
fn find_value(setting: &'static Setting, facts: SEXP) -> Result<(Held, usize)> {
    let value = |x: Robj| Ok(Some(Held::Value(x)));
    let read = |source: Source| match source {
        Source::RunningPrint => match list_member(facts, "running") {
            Some(v) if !is_null(v) => value(unsafe { Robj::from_sexp(v) }),
            _ => Ok(None),
        },
        Source::Option(_) | Source::Env(_) => given_value(setting, source),
        Source::Detected => value(Robj::from(determine(&session_facts(facts)).0.name())),
        Source::Builtin => value(match setting.builtin {
            Some(Builtin::Threads) => {
                Robj::from(i32::try_from(settings::builtin_threads()).unwrap_or(i32::MAX))
            }
            Some(Builtin::Text(t)) => Robj::from(t),
            Some(Builtin::Count(n)) => Robj::from(i32::try_from(n).unwrap_or(i32::MAX)),
            // The reading of the machine at this moment, `Inf` where it
            // gives none.
            Some(Builtin::Memory) => {
                let reading = rtemis_r8::memory::read();
                let limit = reading.limit().map_or(f64::INFINITY, |b| b as f64);
                READING.with(|r| *r.borrow_mut() = Some(reading));
                Robj::from(limit)
            }
            Some(Builtin::Theme) | None => Robj::from(()),
        }),
    };
    match settings::first(setting.r_sources, |s| read(s).transpose()) {
        Some((held, at)) => Ok((held?, at)),
        None => Err(Error::Other(format!(
            "no source of the setting `{}` holds a value",
            setting.key
        ))),
    }
}

/// The list of a source's value that is not of the setting's type: `name`,
/// the source's name; `value`; and `argument`, the key of the setting's type,
/// `NULL` for a theme.
fn refusal(setting: &Setting, name: &str, value: Robj) -> Result<Robj> {
    source_list(name, value, setting.argument)
}

/// The list of the value `value` of the source `name` that is not of the type
/// of the key `argument`: `refused`, of `name`, `value`, and `argument`,
/// `NULL` for a theme.
fn source_list(name: &str, value: Robj, argument: Option<&str>) -> Result<Robj> {
    let argument = argument.map_or_else(|| Robj::from(()), Robj::from);
    let r = List::from_names_and_values(
        ["name", "value", "argument"],
        [Robj::from(name), value, argument],
    )?;
    Ok(List::from_names_and_values(["refused"], [Robj::from(r)])?.into())
}

/// The refusal of the value `value` of the source `name`, such as the option
/// `r8.n_threads`, that is not of the type of the key `argument`: the list of
/// `source_list()`, of the class `r8_refused`, which R's `table_result()`
/// refuses (`refuse_source()`).
pub(crate) fn refused_source(name: &str, value: Robj, argument: Option<&str>) -> Result<Robj> {
    let mut r = source_list(name, value, argument)?;
    r.set_class(["r8_refused"])?;
    Ok(r)
}

/// The value of the setting `key` of the session that a call takes at that
/// moment, read from R's sources in order (`find_value()`): `Ok`, the value in
/// its stored form and the position of its source among R's sources; `Err`,
/// the list of a source's value that is not of the setting's type
/// (`refusal()`), of the class `r8_refused`, which R's `table_result()`
/// refuses (`refuse_source()`).
pub(crate) fn session_value(key: &str) -> Result<std::result::Result<(Robj, usize), Robj>> {
    let s = setting_of(key)?;
    match find_value(s, unsafe { extendr_ffi::R_NilValue })? {
        (Held::Value(v), at) => Ok(Ok((v, at))),
        (Held::Refused(name, v), _) => Ok(Err(refused_source(name, v, s.argument)?)),
    }
}

/// The setting `memory_limit` of a call (`rtemis_r8::memory::MemoryLimit`),
/// read from R's sources in order without reading the machine: the option
/// `r8.memory_limit`, the environment variable `R8_MEMORY_LIMIT` as R8 read it
/// when it loaded, and the built-in value, the memory available at the call,
/// which the core reads where the call's need reaches its floor. `Err` holds
/// the refusal of a source's value that is not a number of bytes, as
/// `session_value()` gives it.
pub(crate) fn memory_limit() -> Result<std::result::Result<rtemis_r8::memory::MemoryLimit, Robj>> {
    use rtemis_r8::memory::MemoryLimit;
    let s = setting_of("memory_limit")?;
    let first = settings::first(s.r_sources, |x| given_value(s, x).transpose());
    Ok(match first.map(|(held, _)| held).transpose()? {
        Some(Held::Value(v)) => Ok(v
            .as_real()
            .and_then(MemoryLimit::of_number)
            .unwrap_or_default()),
        Some(Held::Refused(name, v)) => Err(refused_source(name, v, s.argument)?),
        None => Ok(MemoryLimit::Available),
    })
}

/// The value of one of R8's settings that a call takes at that moment, read
/// from R's sources in the order of the core's list (`rtemis_r8::settings`):
/// the running `print()`, an option, an environment variable, the session, and
/// the built-in value.
/// @param key Character: The setting's key, which the caller checked.
/// @param facts List: `running`, the value of the running `print()` or
///   `NULL`; for `output_type`, also the facts of the session that
///   `output_facts()` gathers.
/// @return List: `value`, the value in its stored form, `NULL` for R8's theme;
///   and `source`, the position of its source among R's sources, from 1. A
///   source whose value is not of the setting's type gives `refused`: `name`,
///   `value`, and `argument`, the key of the setting's type, `NULL` for a theme.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_setting(key: &str, facts: Robj) -> Result<Robj> {
    let s = setting_of(key)?;
    match find_value(s, unsafe { facts.get() })? {
        (Held::Value(v), i) => Ok(List::from_names_and_values(
            ["value", "source"],
            [v, Robj::from(i as i32 + 1)],
        )?
        .into()),
        (Held::Refused(name, v), _) => refusal(s, name, v),
    }
}

/// The output type and color depth of `print()`: the type that the caller
/// names, or the setting `output_type` (`r8_setting()`). The depth is the
/// running print's, where it gives the type; the session's, where it does;
/// and that of `COLORTERM` otherwise.
/// @param explicit Optional character: The output type that the caller names,
///   which the caller checked.
/// @param facts List: As `r8_setting()` takes it for `output_type`, with
///   `running_depth`, the color depth of the running `print()`.
/// @return List: `type`, the output type; `depth`, `256` or `24bit`; and
///   `source`, the position of its source among R's sources of `output_type`,
///   from 1, or 0 for the caller's choice. A source whose value is not an
///   output type gives `refused`, as `r8_setting()` does.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_determine_output(explicit: Robj, facts: Robj) -> Result<Robj> {
    let s = setting_of("output_type")?;
    let f = unsafe { facts.get() };
    let session = session_facts(f);
    let depth_text = |d: ColorDepth| match d {
        ColorDepth::TrueColor => "24bit",
        ColorDepth::Colors256 => "256",
    };
    let (ty, depth, source) = match crate::utf8::one(&explicit) {
        Some(t) => (t, depth_text(color_depth(&session)).to_string(), 0),
        None => match find_value(s, f)? {
            (Held::Refused(name, v), _) => return refusal(s, name, v),
            (Held::Value(v), i) => {
                let t = crate::utf8::one(&v).unwrap_or_default();
                let depth = match s.r_sources[i] {
                    Source::RunningPrint => list_member(f, "running_depth")
                        .and_then(|d| string_elt(d, 0))
                        .map_or_else(
                            || depth_text(color_depth(&session)).to_string(),
                            |d| d.into_owned(),
                        ),
                    Source::Detected => depth_text(determine(&session).1).to_string(),
                    _ => depth_text(color_depth(&session)).to_string(),
                };
                (t, depth, i as i32 + 1)
            }
        },
    };
    debug_assert!(OutputType::from_name(&ty).is_some());
    Ok(List::from_names_and_values(
        ["type", "depth", "source"],
        [Robj::from(ty), Robj::from(depth), Robj::from(source)],
    )?
    .into())
}

/// The value of a setting as a message writes it: an integer as a number, a
/// number of bytes as `rtemis_r8::memory::limit_text()` writes it, a string
/// in quotes, and `None` for a theme.
fn value_text(v: SEXP) -> Option<String> {
    match sexptype(v) {
        SEXPTYPE::INTSXP if xlen(v) == 1 => {
            let n = crate::rview::int_elt(v, 0);
            Some(u64::try_from(n).map_or_else(|_| n.to_string(), rtemis_r8::message::group_digits))
        }
        SEXPTYPE::REALSXP if xlen(v) == 1 => Some(rtemis_r8::memory::limit_text(unsafe {
            extendr_ffi::REAL_ELT(v, 0)
        })),
        SEXPTYPE::STRSXP if xlen(v) == 1 => {
            string_elt(v, 0).map(|s| rtemis_r8::problem::r::r_string(&s))
        }
        _ => None,
    }
}

/// The texts of a setting's value: the message of `r8setting(key = )` and the
/// row of the table of `r8setting()`.
/// @param key Character: The setting's key.
/// @param value The value, as `r8_setting()` gives it.
/// @param source Integer: The position of its source among R's sources, from
///   1.
/// @return List: `message`, the record of the message (`setting_value`);
///   `type`, the notation of the declared type; `value`, the value as the
///   message writes it; `source`, the name of its source; and `rule`, R's
///   sources in order.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_setting_text(key: &str, value: Robj, source: i32) -> Result<Robj> {
    let s = setting_of(key)?;
    let at = usize::try_from(source - 1).map_err(|e| Error::Other(e.to_string()))?;
    let written = value_text(unsafe { value.get() });
    // The built-in limit of memory states the reading and where it was read.
    let note = (s.builtin == Some(Builtin::Memory)
        && s.r_sources.get(at) == Some(&Source::Builtin))
    .then(|| {
        READING
            .with(|r| r.borrow_mut().take())
            .unwrap_or_else(rtemis_r8::memory::read)
            .text()
            .unwrap_or_else(|| rtemis_r8::memory::NO_READING.to_string())
    });
    let d = settings::message_noted(s, written.as_deref(), at, note.as_deref());
    let from = s
        .r_sources
        .get(at)
        .map_or_else(String::new, |x| x.r_name(s));
    Ok(List::from_names_and_values(
        ["message", "type", "value", "source", "rule"],
        [
            Robj::from(crate::diagnostic::record_r(&d)),
            Robj::from(s.type_notation(&rtemis_r8::problem::RSyntax)),
            Robj::from(s.value_text(written.as_deref(), at)),
            Robj::from(from),
            Robj::from(s.r_rule()),
        ],
    )?
    .into())
}

/// The print of a table of `R8::Settings` (`rtemis_r8::settings::table_text()`).
/// @param x An `R8::Settings`.
/// @return List: The parts of an `r8_text`.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_settings_table_text(x: Robj) -> List {
    let column = |name: &str| {
        crate::rview::list_member(unsafe { x.get() }, name)
            .map(crate::rview::strings)
            .unwrap_or_default()
            .into_iter()
            .map(|s| s.map(|s| s.into_owned()).unwrap_or_default())
    };
    let rows: Vec<settings::SettingRow> = (column("key"))
        .zip(column("value"))
        .zip(column("source"))
        .map(|((key, value), source)| settings::SettingRow { key, value, source })
        .collect();
    crate::text::text_to_r(&settings::table_text(&rows, "R"))
}

/// The keys of R8's settings, in the order of the core's list.
/// @return Character.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_setting_keys() -> Vec<&'static str> {
    settings::KEYS.to_vec()
}

/// The built-in count of threads (`rtemis_r8::settings::builtin_threads()`):
/// the performance cores of a processor that also has efficiency cores,
/// otherwise half the logical cores, at least 1, at most 2 where `R CMD check`
/// limits the cores (`_R_CHECK_LIMIT_CORES_`), and at most `OMP_THREAD_LIMIT`.
/// @return Integer: The threads.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_builtin_threads() -> i32 {
    i32::try_from(settings::builtin_threads()).unwrap_or(i32::MAX)
}

#[cfg(test)]
mod tests {
    use rtemis_r8::settings::{SETTINGS, Source};

    /// The options that the binding reads through symbols installed once
    /// (`rview::sym_r8_n_threads()`) are the core's sources of the setting.
    #[test]
    fn the_threads_read_the_option_of_the_core_list() {
        let s = SETTINGS.iter().find(|s| s.key == "n_threads").unwrap();
        assert_eq!(
            s.r_sources,
            [Source::Option("r8.n_threads"), Source::Builtin]
        );
    }
}

/// The setting `memory_limit` as it is set, read from R's sources in order
/// without reading the machine (`memory_limit()`), for a package of R8's
/// runtime that passes it to its own core, such as a reader of files.
/// @return `NULL` for the built-in limit, the memory available at the call,
///   which the core reads; a double of bytes that the option or the
///   environment variable states; or `Inf`. A source whose value is not a
///   number of bytes gives the list of `refused_source()`, of the class
///   `r8_refused`.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_memory_limit() -> Result<Robj> {
    use rtemis_r8::memory::MemoryLimit;
    Ok(match memory_limit()? {
        Ok(MemoryLimit::Available) => Robj::from(()),
        Ok(MemoryLimit::Bytes(b)) => Robj::from(b as f64),
        Ok(MemoryLimit::Unlimited) => Robj::from(f64::INFINITY),
        Err(refused) => refused,
    })
}

extendr_module! {
    mod settings;
    fn r8_memory_limit;
    fn r8_read_environment;
    fn r8_setting;
    fn r8_determine_output;
    fn r8_setting_text;
    fn r8_settings_table_text;
    fn r8_setting_keys;
    fn r8_builtin_threads;
}
