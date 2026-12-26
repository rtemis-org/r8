//! R's vectors as the host of the core's gather of rows
//! ([`rtemis_r8::table::gather`]): the core reads the vectors that R holds as
//! arrays and writes the numbers of the new vectors, R's thread writes their
//! strings in the form of the call ([`crate::strings`]), and this host
//! gathers an ALTREP vector, which R holds in no array, through R's API.

use extendr_api::SEXP;
use extendr_api::prelude::*;
use extendr_ffi::{
    DATAPTR_OR_NULL, INTEGER, INTEGER_ELT, LOGICAL, LOGICAL_ELT, R_LevelsSymbol, R_xlen_t, REAL,
    REAL_ELT, Rf_allocVector, Rf_getAttrib, Rf_protect, Rf_setAttrib, Rf_unprotect, SET_STRING_ELT,
    SEXPTYPE, STRING_ELT,
};
use rtemis_r8::memory::MemoryRefusal;
use rtemis_r8::progress::tick_block;
use rtemis_r8::settings::StringWrites;
use rtemis_r8::table::NONE;
use rtemis_r8::table::gather::{
    CellStorage, Fill, FillValue, GatherColumn, GatherPositions, HostColumns, Unheld, UnheldTexts,
    gather,
};
use rtemis_r8::table::reshape::kernel::Layout;
use rtemis_r8::table::reshape::{Source, Unpivoted};

use super::{NewColumns, SHALLOW_DUPLICATE_ATTRIB, copy_region, threads};
use crate::rview::{sexptype, sym_class, xlen};
use crate::strings::Str;

/// A new vector of a gather, which [`RVectors`] allocates and protects, and,
/// for a character vector that the form `"direct"` writes, the array of its
/// strings and their count, read once at allocation, so that a write of
/// eight strings calls no function of R. The array is valid while the vector
/// is protected: R's collector moves no object, and frees one that no
/// protection holds. The form `"api"`, the default, writes each string
/// through `SET_STRING_ELT()`, R's write barrier, and keeps no array.
pub(super) struct NewVector(SEXP, *mut Str, usize);

/// The result of a gather at rows that the call holds, or of an unpivot, over
/// R's vectors, which gives no refusal of memory: R raises an error of its own
/// where it allocates no vector.
fn allocated<T>(result: Result<T, MemoryRefusal>) -> T {
    result.unwrap_or_else(|_| unreachable!())
}

/// R's vectors as the host of the core's gather: the new vectors, protected
/// until the list of the result is made ([`NewColumns`]), and the form of the
/// writes of their strings.
pub(super) struct RVectors {
    out: NewColumns,
    writes: StringWrites,
}

/// A list of the elements of each vector of `columns` at `at`, each within
/// its vector, with its attributes: the rows of an extract and the keys of a
/// summary ([`gather_columns()`]).
pub(super) fn gather_rows(columns: &[SEXP], at: &[u32], writes: StringWrites) -> Robj {
    let columns: Vec<GatherColumn<'_, RVectors>> = columns
        .iter()
        .map(|&from| GatherColumn {
            from,
            positions: GatherPositions::Rows(at),
            fill: None,
        })
        .collect();
    gather_columns(&columns, writes)
}

/// A list of the cells of each of `columns` at its positions, with the
/// attributes of its vector, in order, through the core's gather on the
/// call's threads, the strings written in the form `writes`. The positions
/// lie within the vectors, or are [`NONE`] in a column with a fill: a call
/// that gives another panics, which R raises as `compiled_panic`.
pub(super) fn gather_columns(columns: &[GatherColumn<'_, RVectors>], writes: StringWrites) -> Robj {
    allocated(RVectors::new(columns.len(), writes).gather(columns))
}

impl RVectors {
    /// The host of a gather of at most `columns` new vectors, whose strings
    /// are written in the form `writes`; before the gather, it reads the
    /// vectors of the call, such as for the core's choice of the columns to
    /// gather.
    pub(super) fn new(columns: usize, writes: StringWrites) -> Self {
        RVectors {
            out: NewColumns::with_capacity(columns),
            writes,
        }
    }

    /// Sets the form of the writes of the strings to `writes`.
    pub(super) fn set_writes(&mut self, writes: StringWrites) {
        self.writes = writes;
    }

    /// A list of the cells of each of `columns`, as [`gather_columns()`]
    /// gives it, or the refusal of the memory of the positions of a pivot's
    /// name.
    pub(super) fn gather(
        mut self,
        columns: &[GatherColumn<'_, RVectors>],
    ) -> std::result::Result<Robj, MemoryRefusal> {
        drop(gather(columns, &mut self, threads())?);
        Ok(self.out.into_list())
    }
}

/// A list of the columns of the unpivot `u` of the table whose columns are
/// `x`, in order, written by the core ([`Unpivoted::materialize()`]) on the
/// call's threads, the strings in the form `writes`. A column of `x` that R
/// holds in no array, an ALTREP vector such as `seq_len(n)`, is read from a
/// held copy ([`held_copy()`]), since the core's kernels read arrays; a call
/// with a copy of a character vector writes every string through
/// `SET_STRING_ELT()`, as R8 writes a column whose source is ALTREP.
pub(super) fn materialize_unpivoted(u: &Unpivoted, x: &[SEXP], writes: StringWrites) -> Robj {
    let mut copies = NewColumns::with_capacity(x.len());
    let mut writes = writes;
    let x: Vec<SEXP> = x
        .iter()
        .map(|&c| {
            if is_held(c) {
                return c;
            }
            if sexptype(c) == SEXPTYPE::STRSXP {
                writes = StringWrites::Api;
            }
            held_copy(c, &mut copies)
        })
        .collect();
    let mut host = RVectors {
        out: NewColumns::with_capacity(u.columns.len()),
        writes,
    };
    drop(allocated(u.materialize(&x, &mut host, threads())));
    drop(copies);
    host.out.into_list()
}

/// `x`, a vector of numbers or of strings, where R holds its elements as an
/// array, and otherwise a held copy ([`held_copy()`]), protected by `holder`:
/// a vector whose cells the core reads in place, such as the `fill` of a
/// pivot, which `as.character(0L)` gives as an ALTREP vector.
pub(super) fn held_or_copy(x: SEXP, holder: &mut NewColumns) -> SEXP {
    if is_held(x) { x } else { held_copy(x, holder) }
}

/// Whether R holds the elements of `x`, a vector of numbers or of strings,
/// as an array; any other vector is held, and the core refuses its storage.
fn is_held(x: SEXP) -> bool {
    match sexptype(x) {
        // SAFETY: a character vector of the call.
        SEXPTYPE::STRSXP => unsafe { crate::strings::held(x) }.is_some(),
        SEXPTYPE::REALSXP | SEXPTYPE::INTSXP | SEXPTYPE::LGLSXP => {
            !unsafe { DATAPTR_OR_NULL(x) }.is_null()
        }
        _ => true,
    }
}

/// A copy of `x`, an ALTREP vector of numbers or of strings, that R holds as
/// an array, with the attributes of `x`, protected by `holder`: the numbers
/// by runs through `*_GET_REGION()`, which the vector's class answers without
/// materializing it, and the strings element by element.
fn held_copy(x: SEXP, holder: &mut NewColumns) -> SEXP {
    let (t, n) = (sexptype(x), xlen(x));
    let v = holder.alloc(t, n);
    // SAFETY: on R's thread; `v` is a new vector of type `t` and of the
    // length of `x`.
    unsafe {
        match t {
            SEXPTYPE::STRSXP => {
                for i in 0..n {
                    if i % 1024 == 0 {
                        tick_block();
                    }
                    SET_STRING_ELT(v, i as R_xlen_t, STRING_ELT(x, i as R_xlen_t));
                }
            }
            _ => copy_region(x, v, t, 0, n, 0),
        }
        SHALLOW_DUPLICATE_ATTRIB(v, x);
    }
    v
}

/// R's missing element of each storage, the fill of the rows of a join that
/// a table fills.
pub(super) fn missing_fill() -> FillValue<Str> {
    FillValue {
        double: f64::from_bits(rtemis_r8::abi::NA_DOUBLE_BITS),
        integer: rtemis_r8::abi::NA_INTEGER,
        integer64: i64::MIN,
        text: crate::strings::na(),
    }
}

/// The elements of `x` as a slice, where R holds them as an array; `None`
/// for an ALTREP vector whose array would materialize.
///
/// # Safety
///
/// `x` is a vector of elements of type `T` that lives, unchanged, for `'a`.
unsafe fn array<'a, T>(x: SEXP) -> Option<&'a [T]> {
    let p = unsafe { DATAPTR_OR_NULL(x) };
    // SAFETY: the caller's; `p` is the array of `xlen(x)` elements.
    (!p.is_null()).then(|| unsafe { crate::rview::slice(p.cast::<T>(), xlen(x)) })
}

// The columns of a call are the vectors of its input values, which live,
// unchanged, until the call returns; its new vectors are those that
// `allocate()` gives, each written through one `NewVector`.
impl HostColumns for RVectors {
    type Column = SEXP;
    type NewColumn = NewVector;
    type Text = Str;

    /// The storage of `column` by its type, of an ALTREP vector as well.
    fn storage(&self, column: SEXP) -> CellStorage {
        match sexptype(column) {
            SEXPTYPE::REALSXP => CellStorage::Doubles,
            SEXPTYPE::INTSXP | SEXPTYPE::LGLSXP => CellStorage::Integers,
            SEXPTYPE::STRSXP => CellStorage::Texts,
            // A column of a table is an atomic vector of one of these types.
            _ => unreachable!(),
        }
    }

    fn f64_slice(&self, column: SEXP) -> Option<&[f64]> {
        match sexptype(column) {
            // SAFETY: a double vector of the call.
            SEXPTYPE::REALSXP => unsafe { array(column) },
            _ => None,
        }
    }

    fn i32_slice(&self, column: SEXP) -> Option<&[i32]> {
        match sexptype(column) {
            // SAFETY: an integer or a logical vector of the call.
            SEXPTYPE::INTSXP | SEXPTYPE::LGLSXP => unsafe { array(column) },
            _ => None,
        }
    }

    /// `None`: R's vectors hold no 64-bit integers.
    fn i64_slice(&self, _: SEXP) -> Option<&[i64]> {
        None
    }

    fn text_slice(&self, column: SEXP) -> Option<&[Str]> {
        match sexptype(column) {
            // SAFETY: a character vector of the call.
            SEXPTYPE::STRSXP => unsafe { crate::strings::held(column) },
            _ => None,
        }
    }

    fn text_cell(&self, column: SEXP, row: usize) -> Option<Str> {
        // SAFETY: on R's thread; `column` is a character vector of the call,
        // and `row` lies within it.
        (row < xlen(column)).then(|| Str(unsafe { STRING_ELT(column, row as R_xlen_t) }))
    }

    fn allocate(&mut self, like: SEXP, len: usize) -> Result<NewVector, MemoryRefusal> {
        let v = self.out.alloc(sexptype(like), len);
        if self.writes == StringWrites::Direct && sexptype(v) == SEXPTYPE::STRSXP {
            // SAFETY: a new character vector of this call, protected by
            // `self.out`, which only its `NewVector` writes.
            let to = unsafe { crate::strings::stores(v) };
            return Ok(NewVector(v, to.as_mut_ptr(), to.len()));
        }
        Ok(NewVector(v, std::ptr::null_mut(), 0))
    }

    fn allocate_codes(&mut self, len: usize) -> Result<NewVector, MemoryRefusal> {
        let v = self.out.alloc(SEXPTYPE::INTSXP, len);
        Ok(NewVector(v, std::ptr::null_mut(), 0))
    }

    fn f64_slice_mut<'n>(&self, new: &'n mut NewVector) -> Option<&'n mut [f64]> {
        let v = new.0;
        // SAFETY: a new double vector, which only `new` writes.
        (sexptype(v) == SEXPTYPE::REALSXP)
            .then(|| unsafe { crate::rview::slice_mut(REAL(v), xlen(v)) })
    }

    fn i32_slice_mut<'n>(&self, new: &'n mut NewVector) -> Option<&'n mut [i32]> {
        let v = new.0;
        // SAFETY: a new integer or logical vector, which only `new` writes.
        match sexptype(v) {
            SEXPTYPE::INTSXP => Some(unsafe { crate::rview::slice_mut(INTEGER(v), xlen(v)) }),
            SEXPTYPE::LGLSXP => Some(unsafe { crate::rview::slice_mut(LOGICAL(v), xlen(v)) }),
            _ => None,
        }
    }

    /// `None`: R's vectors hold no 64-bit integers.
    fn i64_slice_mut<'n>(&self, _: &'n mut NewVector) -> Option<&'n mut [i64]> {
        None
    }

    /// The array of `new`, a new character vector, under `"direct"`; `None`
    /// under `"api"`. The call counts the column once its cells are written
    /// ([`HostColumns::finish_unpivoted()`]).
    fn text_slice_mut<'n>(&self, new: &'n mut NewVector) -> Option<&'n mut [Str]> {
        // SAFETY: as for `write_texts()`; the core's threads write the
        // array while R's thread waits in the call, and call no function of
        // R.
        (!new.1.is_null()).then(|| unsafe { crate::rview::slice_mut(new.1, new.2) })
    }

    /// Writes `texts` in the form of the call, and counts the column at its
    /// first block.
    fn write_texts(&self, new: &mut NewVector, start: usize, texts: &[Str]) {
        if start == 0 {
            crate::strings::count(self.writes);
        }
        let v = new.0;
        match self.writes {
            StringWrites::Direct => {
                // SAFETY: `new.1` is the array of the `new.2` strings of `v`,
                // a protected new vector of this call, and every string
                // stored an element of an input column, `NA_STRING`, or the
                // element of an argument.
                let to = unsafe { crate::rview::slice_mut(new.1, new.2) };
                to[start..start + texts.len()].copy_from_slice(texts);
            }
            StringWrites::Api => {
                for (k, s) in texts.iter().enumerate() {
                    unsafe { SET_STRING_ELT(v, (start + k) as R_xlen_t, s.0) };
                }
            }
        }
    }

    /// Writes `texts` at `positions` in the form of the call, and counts the
    /// column at the call that writes its cell 0.
    fn scatter_texts(&self, new: &mut NewVector, positions: &[u32], texts: &[Str]) {
        assert_eq!(positions.len(), texts.len());
        if positions.first() == Some(&0) {
            crate::strings::count(self.writes);
        }
        let v = new.0;
        match self.writes {
            StringWrites::Direct => {
                // SAFETY: as for `write_texts()`.
                let to = unsafe { crate::rview::slice_mut(new.1, new.2) };
                for (&p, &s) in positions.iter().zip(texts) {
                    to[p as usize] = s;
                }
            }
            StringWrites::Api => {
                for (&p, s) in positions.iter().zip(texts) {
                    unsafe { SET_STRING_ELT(v, p as R_xlen_t, s.0) };
                }
            }
        }
    }

    /// Gathers each column that R holds in no array, an ALTREP vector, or whose
    /// fill's column R holds in none, on R's thread ([`gather_altrep()`]).
    fn gather_unheld(
        &self,
        columns: &mut [Unheld<'_, '_, Self>],
        _: usize,
    ) -> Result<(), MemoryRefusal> {
        let mut buf = Vec::new();
        for Unheld { new, column } in columns {
            let (from, fill) = (column.from, column.fill);
            column
                .positions
                .with(&mut buf, |at| gather_altrep(from, new, at, fill))?;
        }
        Ok(())
    }

    /// Panics: [`materialize_unpivoted()`] gives the core a held copy of each
    /// source that R holds in no array.
    fn unpivot_unheld(
        &self,
        _: &mut [UnheldTexts<'_, Self>],
        _: Layout<'_>,
        _: usize,
    ) -> Result<(), MemoryRefusal> {
        unreachable!()
    }

    fn missing_text(&self) -> Str {
        crate::strings::na()
    }

    /// Copies the attributes of the column's vector, such as its class and
    /// levels, and appends the level of a fill [`Fill::NewLevel`] after the
    /// levels.
    fn finish(&mut self, new: &mut NewVector, column: &GatherColumn<'_, Self>) {
        let v = new.0;
        // SAFETY: on R's thread; `v` is a new vector of this call, which
        // `self.out` protects, and `Rf_setAttrib()` protects the new vector
        // of levels, whose elements it holds.
        unsafe {
            SHALLOW_DUPLICATE_ATTRIB(v, column.from);
            if let Some(Fill::NewLevel { level, .. }) = column.fill {
                let levels = Rf_getAttrib(v, R_LevelsSymbol);
                let n = xlen(levels);
                let to = Rf_protect(Rf_allocVector(SEXPTYPE::STRSXP, (n + 1) as R_xlen_t));
                for i in 0..n as R_xlen_t {
                    SET_STRING_ELT(to, i, STRING_ELT(levels, i));
                }
                SET_STRING_ELT(to, n as R_xlen_t, crate::construct::mkchar(level));
                Rf_setAttrib(v, R_LevelsSymbol, to);
                Rf_unprotect(1);
            }
        }
    }

    /// Copies the attributes of the column's first source, such as its class
    /// and levels; makes the names column a factor of the levels of `u`; and
    /// gives a value column of combined levels those levels.
    fn finish_unpivoted(
        &mut self,
        new: &mut NewVector,
        from: Option<SEXP>,
        u: &Unpivoted,
        column: usize,
    ) {
        let v = new.0;
        if new.2 > 0 {
            // A column of texts that the core wrote through its array.
            crate::strings::count(StringWrites::Direct);
        }
        if let Some(from) = from {
            unsafe { SHALLOW_DUPLICATE_ATTRIB(v, from) };
        }
        let levels = match &u.columns[column].source {
            Source::Names => &u.levels,
            Source::Values(values) => match &values.recode {
                Some(recode) => &recode.levels,
                None => return,
            },
            Source::Repeated(_) => return,
        };
        let levels: Vec<&str> = levels.iter().map(String::as_str).collect();
        // SAFETY: on R's thread; `v` is a new vector of this call, which
        // `self.out` protects, and `Rf_setAttrib()` protects the vector of
        // levels.
        unsafe {
            Rf_setAttrib(v, R_LevelsSymbol, crate::value::strings(&levels));
            if from.is_none() {
                Rf_setAttrib(v, sym_class(), crate::value::strings(&["factor"]));
            }
        }
    }
}

/// Writes into `new` the cells of `from`, a vector that R holds in no array, or
/// whose fill's column R holds in none, at `positions`: the numbers by runs through
/// `*_GET_REGION()` ([`gather_regions()`]), and the strings element by
/// element through `SET_STRING_ELT()`, which the call counts. A position
/// [`NONE`] takes the fill's value, or the cell of the fill's column
/// ([`fill_from_column()`]).
fn gather_altrep(
    from: SEXP,
    new: &mut NewVector,
    positions: &[u32],
    fill: Option<Fill<'_, SEXP, Str>>,
) {
    if positions.is_empty() {
        return;
    }
    let len = xlen(from) as u64;
    assert!(
        positions
            .iter()
            .all(|&k| u64::from(k) < len || (k == NONE && fill.is_some()))
    );
    let (value, column) = match fill {
        Some(Fill::Value(f)) => (f, None),
        Some(Fill::NewLevel { code, .. }) => (
            FillValue {
                integer: code,
                ..missing_fill()
            },
            None,
        ),
        Some(Fill::Column { column, positions }) => (missing_fill(), Some((column, positions))),
        None => (missing_fill(), None),
    };
    let (v, t) = (new.0, sexptype(from));
    // SAFETY: on R's thread; `v` is a new vector of type `t` with one
    // element for each position, and every position lies within `from`.
    unsafe {
        match t {
            SEXPTYPE::REALSXP | SEXPTYPE::INTSXP | SEXPTYPE::LGLSXP => {
                gather_regions(from, v, t, positions, value)
            }
            _ => {
                crate::strings::count(StringWrites::Api);
                for (c, chunk) in positions.chunks(1024).enumerate() {
                    tick_block();
                    for (j, &k) in chunk.iter().enumerate() {
                        let e = if k == NONE {
                            value.text.0
                        } else {
                            STRING_ELT(from, k as R_xlen_t)
                        };
                        SET_STRING_ELT(v, (c * 1024 + j) as R_xlen_t, e);
                    }
                }
            }
        }
        if let Some((column, q)) = column {
            fill_from_column(v, t, positions, column, q);
        }
    }
}

/// Writes into `v`, the new vector of type `t` of a gather at the positions
/// `at`, the cell of `column` at `q[k]` at each index `k` where `at[k]` is
/// [`NONE`]: the key of a right and a full join at the rows that only `y` has,
/// from the key of `y`. `column` is of type `t`, and `q` has one position
/// within `column` for each [`NONE`] of `at`: a call that gives another
/// panics, which R raises as `compiled_panic`.
///
/// # Safety
///
/// On R's main thread; `v` has one element of type `t` for each position of
/// `at`.
unsafe fn fill_from_column(v: SEXP, t: SEXPTYPE, at: &[u32], column: SEXP, q: &[u32]) {
    assert_eq!(sexptype(column), t);
    assert_eq!(q.len(), at.len());
    let len = xlen(column) as u64;
    for (c, (at, q)) in at.chunks(1024).zip(q.chunks(1024)).enumerate() {
        tick_block();
        for (j, (&p, &r)) in at.iter().zip(q).enumerate() {
            if p != NONE {
                continue;
            }
            assert!(u64::from(r) < len);
            let (k, r) = (c * 1024 + j, r as R_xlen_t);
            unsafe {
                match t {
                    SEXPTYPE::REALSXP => *REAL(v).add(k) = REAL_ELT(column, r),
                    SEXPTYPE::INTSXP => *INTEGER(v).add(k) = INTEGER_ELT(column, r),
                    SEXPTYPE::LGLSXP => *LOGICAL(v).add(k) = LOGICAL_ELT(column, r),
                    _ => SET_STRING_ELT(v, k as R_xlen_t, STRING_ELT(column, r)),
                }
            }
        }
    }
}

/// The runs of consecutive positions at least this long are read from an ALTREP
/// vector of numbers as one region.
const REGION_RUN: usize = 8;

/// The elements `at` of `x`, an ALTREP vector of numbers (`t`), which R does not
/// hold as an array, written into `v`: each run of at least [`REGION_RUN`]
/// consecutive positions through one call of `*_GET_REGION()`, which the
/// vector's class answers without materializing it (a compact sequence computes
/// its elements), and the other positions element by element; a position
/// [`NONE`] takes the element of `fill`.
///
/// # Safety
///
/// On R's main thread; `v` has one element of type `t` for each position, and
/// every position lies within `x`.
unsafe fn gather_regions(x: SEXP, v: SEXP, t: SEXPTYPE, at: &[u32], fill: FillValue<Str>) {
    let mut i = 0usize;
    let mut since_tick = 0usize;
    while i < at.len() {
        let mut j = i + 1;
        while j < at.len() && at[j - 1] != NONE && at[j] == at[j - 1] + 1 {
            j += 1;
        }
        let (start, len) = (at[i] as R_xlen_t, j - i);
        unsafe {
            if len >= REGION_RUN {
                copy_region(x, v, t, start, len, i);
            } else {
                for (k, &p) in at.iter().enumerate().take(j).skip(i) {
                    if p == NONE {
                        match t {
                            SEXPTYPE::REALSXP => *REAL(v).add(k) = fill.double,
                            SEXPTYPE::INTSXP => *INTEGER(v).add(k) = fill.integer,
                            _ => *LOGICAL(v).add(k) = fill.integer,
                        }
                        continue;
                    }
                    let p = p as R_xlen_t;
                    match t {
                        SEXPTYPE::REALSXP => *REAL(v).add(k) = REAL_ELT(x, p),
                        SEXPTYPE::INTSXP => *INTEGER(v).add(k) = INTEGER_ELT(x, p),
                        _ => *LOGICAL(v).add(k) = LOGICAL_ELT(x, p),
                    }
                }
            }
        }
        since_tick += len;
        if since_tick >= 1024 {
            tick_block();
            since_tick = 0;
        }
        i = j;
    }
}
