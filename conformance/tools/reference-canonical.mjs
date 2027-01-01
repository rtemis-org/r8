// reference-canonical.mjs
// An independent implementation of R8's canonical JSON form, the identity of
// declarations (the tagged binary form of the IR and its hashes), the plan
// hash (R8PH), and the content hash (R8V2, with the digests R8C2, R8T2, R8M2,
// R8S2, and R8F1), written from the specification in
// rust/crates/rtemis-r8/src/canonical.rs, rust/crates/rtemis-r8/src/identity.rs,
// rust/crates/rtemis-r8/src/identity/workflow.rs,
// rust/crates/rtemis-r8/src/identity/reached.rs,
// rust/crates/rtemis-r8/src/plan/hash.rs, and rust/crates/rtemis-r8/src/hash.rs.
// It fills the `expect` of every `canonical`, `hash`, `identity`, and
// `plan_hash` case of the suites given, the `plan_hash` of the plan of each
// `plan` case and of each `join` case without an ordered match, the `hash` of
// each expected result table (`expect.value`), and, for each `document_read` case, the hashes of
// `$declarations` in its text and the hash of a valid case's value, which the
// runners then compare with their own results.
//
// A suite is read with JSON.parse. Where no declared type decides a number's
// kind, in a rule, an extension, or a value of `type_semi_structured()`, a plain number
// is a double and `{"$integer": n}` an integer (rust/crates/rtemis-r8/src/
// semi_structured.rs, `read_json_numbers()`). The suite is written back from a
// second reading that keeps each number's source text, so that a number keeps
// the text it was written with, such as `10.0`.
//
// Run: node conformance/tools/reference-canonical.mjs conformance/canonical/*.json conformance/hash/*.json conformance/identity/*.json conformance/plan/plan.json conformance/join/join.json conformance/table/*.json conformance/document/*.json
// Round trips: node conformance/tools/reference-canonical.mjs --round-trip

import { readdirSync, readFileSync, writeFileSync } from "node:fs";
import { basename, resolve, sep } from "node:path";
import { fileURLToPath } from "node:url";
import { createHash } from "node:crypto";

// RFC 8785: JSON.stringify for scalars, members sorted by UTF-16 code units.
const jcs = (v) => {
  if (Array.isArray(v)) return "[" + v.map(jcs).join(",") + "]";
  if (v !== null && typeof v === "object") {
    return "{" + Object.keys(v).sort().map((k) => JSON.stringify(k) + ":" + jcs(v[k])).join(",") + "}";
  }
  return JSON.stringify(v);
};
// The JSON form of an integer of `type_semi_structured()`: an object whose one member
// is `$integer`.
const isInteger = (v) => {
  const keys = Object.keys(v);
  return keys.length === 1 && keys[0] === "$integer";
};
const sha256 = (bytes) => "sha256:" + createHash("sha256").update(bytes).digest("hex");

class Bytes {
  constructor() { this.parts = []; }
  raw(arr) { this.parts.push(Buffer.from(arr)); }
  ascii(s) { this.parts.push(Buffer.from(s, "ascii")); }
  u8(x) { this.raw([x]); }
  u32(x) { const b = Buffer.alloc(4); b.writeUInt32LE(x); this.parts.push(b); }
  i32(x) { const b = Buffer.alloc(4); b.writeInt32LE(x); this.parts.push(b); }
  u64(x) { const b = Buffer.alloc(8); b.writeBigUInt64LE(BigInt(x)); this.parts.push(b); }
  i64(x) { const b = Buffer.alloc(8); b.writeBigInt64LE(BigInt(x)); this.parts.push(b); }
  f64(x) {
    const b = Buffer.alloc(8);
    if (Number.isNaN(x)) b.writeBigUInt64LE(0x7ff8000000000000n);
    else b.writeDoubleLE(x === 0 ? 0 : x);
    this.parts.push(b);
  }
  str(s) { const u = Buffer.from(s, "utf8"); this.u64(u.length); this.parts.push(u); }
  done() { return Buffer.concat(this.parts); }
}

// A number of the reading that writes the suite back: its value and its
// source text.
class Num {
  constructor(value, source) { this.value = value; this.source = source; }
}
const keepSource = (_k, v, ctx) => (typeof v === "number" ? new Num(v, ctx.source) : v);

const days = (s) => Math.round(Date.UTC(+s.slice(0, 4), +s.slice(5, 7) - 1, +s.slice(8, 10)) / 86400000);
const micros = (s) => {
  const secs = days(s) * 86400 + +s.slice(11, 13) * 3600 + +s.slice(14, 16) * 60 + +s.slice(17, 19);
  return BigInt(secs) * 1000000n + BigInt(+s.slice(20, 26));
};
const num = (v) => (v === "Infinity" ? Infinity : v === "-Infinity" ? -Infinity : v === "NaN" ? NaN : v);
const digest = (bytes) => createHash("sha256").update(bytes).digest();
const byUtf8 = (a, b) => Buffer.compare(Buffer.from(a, "utf8"), Buffer.from(b, "utf8"));

const unwrap = (t) => (t.kind === "option" ? t.inner : t);
const TAG = { logical: 1, integer: 2, double: 3, character: 4, date: 5, posixct: 6, posixct_open: 6, factor: 7, factor_open: 7, civil_datetime: 8, position: 9 };
// Whether one missing value stands for a whole value of the type `t`, and whether a value of
// it can be both absent and missing, so that a `null` is missing and an absent member is left out.
const missingWhole = (t) => t.allow_missing === true && !t.kind.startsWith("factor");
const holdsBoth = (t) => t.kind === "option" && missingWhole(t.inner);
const isMissing = (t, v) => v === null && (missingWhole(t) || holdsBoth(t));
const tagOf = (t) => TAG[unwrap(t).kind] ?? 0;
// The instants of `v`, a date-time of the open type `t` or several, which a
// document writes beside their zone; any other value as it is. The content hash
// reads the instants alone.
const instants = (t, v) => (unwrap(t).kind === "posixct_open" && v !== null ? v.instant ?? v.instants ?? v : v);

function bitmap(out, items) {
  const b = new Array(Math.ceil(items.length / 8)).fill(0);
  items.forEach((x, i) => { if (x !== null) b[i >> 3] |= 1 << (i & 7); });
  out.raw(b);
}

// A cell of a run; a missing cell writes the zeros of its width.
function cell(out, tag, v) {
  const present = v !== null;
  switch (tag) {
    case 1: out.u8(present && v === true ? 1 : 0); break;
    case 2: out.i32(present ? v : 0); break;
    case 3: out.f64(present ? num(v) : 0); break;
    case 4: out.str(present ? v : ""); break;
    case 5: out.i32(present ? days(v) : 0); break;
    case 6: out.i64(present ? micros(v) : 0n); break;
    case 7: out.i32(present ? v : 0); break;
    case 8: out.i64(present ? micros(v) : 0n); break;
    case 9: out.i32(present ? v : 0); break;
  }
}

// R8C2: the digest of a run of cells, in blocks of 65,536; `head` holds a
// factor's ordered flag and levels.
const BLOCK = 65536;
function runDigest(tag, cells, head) {
  const out = new Bytes();
  out.ascii("R8C2"); out.u8(tag); out.u64(cells.length);
  if (head) out.raw(head);
  for (let s = 0; s < cells.length; s += BLOCK) {
    const block = cells.slice(s, s + BLOCK), b = new Bytes();
    bitmap(b, block);
    block.forEach((x) => cell(b, tag, x));
    out.raw(digest(b.done()));
  }
  return digest(out.done());
}

// The run of a factor of the type `t`: labels against declared levels, or
// the levels and codes of an open factor.
function factorDigest(t, v) {
  const u = unwrap(t), declared = u.levels;
  const levels = Array.isArray(v) ? declared : v.levels;
  const codes = Array.isArray(v) ? v.map((x) => (x === null ? null : declared.indexOf(x) + 1)) : v.codes;
  const head = new Bytes();
  head.u8(u.ordered ? 1 : 0); head.u64(levels.length); levels.forEach((l) => head.str(l));
  return runDigest(7, codes, head.done());
}

// R8M2: a dense matrix or array.
function denseDigest(element, v) {
  const out = new Bytes(), tag = tagOf(element);
  out.ascii("R8M2"); out.u8(tag); out.u32(v.shape.length);
  v.shape.forEach((d) => out.u64(d));
  out.raw(runDigest(tag, instants(element, v.data)));
  dimnames(out, v);
  return digest(out.done());
}

// The names of the dimensions of a matrix or an array, of either form.
function dimnames(out, v) {
  v.shape.forEach((_, i) => {
    const names = v.dimnames?.[i];
    if (names) { out.u8(1); names.forEach((n) => out.str(n)); } else out.u8(0);
  });
}

// R8S2: a sparse matrix.
function sparseDigest(element, v) {
  const out = new Bytes(), tag = tagOf(element);
  out.ascii("R8S2"); out.u8(tag); out.u64(v.shape[0]); out.u64(v.shape[1]); out.u64(v.data.length);
  for (const ix of [v.indptr, v.indices]) {
    const b = new Bytes();
    ix.forEach((x) => b.u64(x));
    out.raw(digest(b.done()));
  }
  out.raw(runDigest(tag, instants(element, v.data)));
  dimnames(out, v);
  return digest(out.done());
}

// The 32 bytes of a digest written `sha256:<hex>`.
const digestBytes = (text) => Buffer.from(text.slice("sha256:".length), "hex");

// R8F1: the entries of a directory, by their paths in the normalization form C.
function directoryDigest(v) {
  const out = new Bytes();
  const entries = Object.entries(v.entries).map(([k, x]) => [k.normalize("NFC"), x]);
  entries.sort((a, b) => byUtf8(a[0], b[0]));
  out.ascii("R8F1"); out.u64(entries.length);
  for (const [path, x] of entries) {
    out.str(path);
    if (x.kind === "file") { out.u8(0); out.raw(digestBytes(x.digest)); } else out.u8(1);
  }
  return digest(out.done());
}

// The default type of each kind of column without its `allow_missing`, which a
// column does not store: a factor's type states its levels and has none.
const KIND_DEFAULT = {
  logical: { kind: "logical" },
  integer: { kind: "integer" },
  double: { kind: "double" },
  character: { kind: "character" },
  date: { kind: "date" },
  posixct: { kind: "posixct" },
  civil_datetime: { kind: "civil_datetime" },
};

// The type of each column of a table: the declared one, or the one listed in
// `$columns`.
const columnType = (columns, v, name) => columns.find((c) => c.name === name)?.type ?? v.$columns?.[name] ?? { kind: "semi_structured" };

// R8T2: a table, its columns in the order of the UTF-8 bytes of their names.
function tableDigest(columns, v) {
  const out = new Bytes();
  const names = Object.keys(v).filter((k) => !k.startsWith("$")).sort(byUtf8);
  out.ascii("R8T2"); out.u64(v.$length); out.u32(names.length);
  for (const name of names) {
    const t = columnType(columns, v, name), tag = tagOf(t);
    out.str(name);
    out.raw(tag === 7 ? factorDigest(t, v[name]) : runDigest(tag, instants(t, v[name])));
  }
  return digest(out.done());
}

// The types that the extra columns of a table store, by name: each type in
// `$columns` but the default of its kind.
function storedTypes(columns, v) {
  const out = [];
  for (const k of Object.keys(v)) {
    if (k.startsWith("$") || columns.some((c) => c.name === k)) continue;
    const t = v.$columns?.[k];
    if (t === undefined) continue;
    const { allow_missing: admits, ...present } = t;
    const d = KIND_DEFAULT[t.kind];
    if (admits && d && jcs(present) === jcs(d)) continue;
    out.push([k, t]);
  }
  return out.sort((a, b) => byUtf8(a[0], b[0]));
}

function makeLookup(docs) {
  return (q) => {
    const [ns, name] = q.split("::");
    return docs.find((d) => d.namespace === ns)?.types?.find((t) => t.name === name);
  };
}

// The value of the field `f` whose member of the document is `x`: the default
// where the document leaves the member out, `undefined` for an absent one whose type can be
// missing as well, and otherwise the member.
const given = (f, x) => (x === undefined ? f.default ?? (holdsBoth(f.type) ? undefined : null) : x);

// The normalized JSON form, which `canonical` cases state.
function normalizer(find) {
  const fields = (defs, v) => Object.fromEntries(defs.map((f) => {
    const x = given(f, v?.[f.name]);
    return [f.name, x === undefined ? x : val(f.type, x)];
  }).filter(([, x]) => x !== undefined));
  const named = (q, v) => {
    const t = find(q);
    if (t.kind === "struct") return fields(t.fields, v);
    if (t.kind === "table") {
      const extra = Object.keys(v).filter((k) => !k.startsWith("$") && !t.columns.some((c) => c.name === k));
      const order = v.$order ?? extra;
      return order.length > 1 ? { ...v, $order: order } : v;
    }
    if (t.variants.every((x) => x.kind === "unit")) return v;
    const tag = t.tag ?? "type", variant = t.variants.find((x) => x.name === v[tag]);
    const defs = variant.kind === "struct" ? variant.fields : variant.kind === "newtype" ? find(variant.of).fields : [];
    return { ...fields(defs, v), [tag]: v[tag] };
  };
  const val = (t, v) => {
    if (v === null) return null;
    switch (t.kind) {
      case "option": return val(t.inner, v);
      case "vec": return unwrap(t.element).kind === "posixct_open" ? v : v.map((x) => val(t.element, x));
      case "btree_map": return unwrap(t.value).kind === "posixct_open" ? v : Object.fromEntries(Object.entries(v).map(([k, x]) => [k, val(t.value, x)]));
      case "index_map": return v.map((p) => ({ name: p.name, value: val(t.value, p.value) }));
      case "named": return named(t.name, v);
      case "file": {
        const { path: _, ...own } = v;
        return { ...own, format: v.format ?? null, secondary_files: v.secondary_files ?? {} };
      }
      case "directory": { const { path: _, ...own } = v; return own; }
      default: return v;
    }
  };
  return named;
}

// R8V2: the value read in declared order, each value after its tag. `find`
// gives the declarations.
function hashWriter(find) {
  const out = new Bytes();
  const fields = (defs, v) => {
    out.u32(defs.length);
    defs.forEach((f) => {
      const x = v?.[f.name];
      value(f.type, given(f, x));
    });
  };
  const table = (columns, v, named) => {
    out.u8(16);
    out.raw(tableDigest(columns, v));
    const types = storedTypes(columns, v);
    out.u32(types.length);
    types.forEach(([k, t]) => { out.str(k); out.raw(typeDigest(t, find)); });
    const extra = Object.keys(v).filter((k) => !k.startsWith("$") && !columns.some((c) => c.name === k));
    const order = named ? v.$order ?? extra : [];
    out.u32(order.length);
    order.forEach((k) => out.str(k));
    const units = named ? order.filter((k) => v.$facts?.[k]?.unit).sort(byUtf8) : [];
    out.u32(units.length);
    units.forEach((k) => { out.str(k); out.str(v.$facts[k].unit); });
    const rules = v.$rules ?? [];
    out.u32(rules.length);
    rules.forEach((r) => out.raw(ruleDigest(r, find)));
  };
  const named = (q, v) => {
    const t = find(q);
    if (t.kind === "struct") { out.u8(17); fields(t.fields, v); return; }
    if (t.kind === "table") { table(t.columns, v, true); return; }
    const tag = t.tag ?? "type", name = typeof v === "string" ? v : v[tag];
    const k = t.variants.findIndex((x) => x.name === name), variant = t.variants[k];
    out.u8(18); out.u32(k);
    fields(variant.kind === "struct" ? variant.fields : variant.kind === "newtype" ? find(variant.of).fields : [], v);
  };
  const value = (t, v) => {
    if (unwrap(t).kind === "host_class") { out.u8(v === null ? 0 : 13); return; }
    if (isMissing(t, v)) { out.u8(24); return; }
    if (v === null || v === undefined) { out.u8(0); return; }
    switch (t.kind) {
      case "option": return value(t.inner, v);
      case "logical": out.u8(1); out.u8(v ? 1 : 0); return;
      case "integer": out.u8(2); out.i32(v); return;
      case "position": out.u8(21); out.i32(v); return;
      case "double": out.u8(3); out.f64(num(v)); return;
      case "character": out.u8(4); out.str(v); return;
      case "raw": { const b = Buffer.from(v, "base64"); out.u8(7); out.u64(b.length); out.raw(b); return; }
      case "date": out.u8(5); out.i32(days(v)); return;
      case "posixct": case "posixct_open": out.u8(6); out.i64(micros(instants(t, v))); return;
      case "civil_datetime": out.u8(20); out.i64(micros(v)); return;
      case "factor": case "factor_open": out.u8(8); out.raw(factorDigest(t, v)); return;
      case "vec": {
        const tag = tagOf(t.element);
        if ((tag >= 1 && tag <= 6) || tag === 8 || tag === 9) { out.u8(8); out.raw(runDigest(tag, instants(t.element, v))); return; }
        out.u8(9); out.u64(v.length);
        v.forEach((x) => value(t.element, x));
        return;
      }
      case "btree_map": {
        const of = instants(t.value, v), keys = Object.keys(of).sort(byUtf8);
        out.u8(10); out.u64(keys.length);
        keys.forEach((k) => { out.str(k); value(t.value, of[k]); });
        return;
      }
      case "index_map":
        out.u8(11); out.u64(v.length);
        v.forEach((p) => { out.str(p.name); value(t.value, p.value); });
        return;
      case "semi_structured": out.u8(12); semi(v); return;
      case "matrix": case "array": out.u8(14); out.raw(denseDigest(t.element, v)); return;
      case "matrix_of": out.u8(14); out.raw(denseDigest(find(t.of).fields[0].type, v)); return;
      case "sparse_matrix": out.u8(15); out.raw(sparseDigest(t.element, v)); return;
      case "file": {
        const beside = v.secondary_files ?? {}, endings = Object.keys(beside).sort(byUtf8);
        out.u8(22); out.u8(0); out.raw(digestBytes(v.digest)); out.u32(endings.length);
        endings.forEach((e) => { out.str(e); out.raw(digestBytes(beside[e].digest)); });
        return;
      }
      case "directory": out.u8(23); out.u8(0); out.raw(directoryDigest(v)); return;
      case "table": table(t.columns, v, false); return;
      case "table_of": table(find(t.of).fields, v, false); return;
      case "named": named(t.name, v); return;
      default: throw new Error(`no reference form of ${t.kind}`);
    }
  };
  // A node of a value of `type_semi_structured()`, after the tag that a typed value of
  // its kind takes: `{"$integer": n}` an integer, another number a double,
  // an array a list, and an object a map, its names in the order of their
  // UTF-8 bytes.
  const semi = (v) => {
    if (v === null) { out.u8(0); return; }
    if (typeof v === "boolean") { out.u8(1); out.u8(v ? 1 : 0); return; }
    if (typeof v === "number") { out.u8(3); out.f64(v); return; }
    if (typeof v === "string") { out.u8(4); out.str(v); return; }
    if (Array.isArray(v)) { out.u8(9); out.u64(v.length); v.forEach(semi); return; }
    if (isInteger(v)) { out.u8(2); out.i32(v.$integer); return; }
    const keys = Object.keys(v).sort(byUtf8);
    out.u8(10); out.u64(keys.length);
    keys.forEach((k) => { out.str(k); semi(v[k]); });
  };
  return (q, v) => {
    out.ascii("R8V2"); out.str(q);
    out.raw(digest(declarationPreimage(q, find, "declaration")));
    named(q, v);
    return sha256(out.done());
  };
}

// ---------------------------------------------------------------- identity
// The tagged binary form of the IR (identity.rs, "The form"). `strip` is
// "declaration" or "value"; `find` gives the declarations, for the literals of
// a named type.
class Form extends Bytes {
  constructor(magic, strip, find) { super(); this.ascii(magic); this.strip = strip; this.find = find; this.elements = []; }
  keeps() { return this.strip === "declaration"; }
  flag(b) { this.u8(b ? 1 : 0); }
  count(k) { this.u64(k); }
  // The bits of a double, `-0` and the quiet NaN as JavaScript holds them.
  bits(x) { const b = Buffer.alloc(8); b.writeDoubleLE(x); this.parts.push(b); }
  // A double of a constraint: `-0` as `+0`.
  constraint(x) { this.bits(x === 0 ? 0 : x); }
  opt(x, f) { if (x === undefined || x === null) this.u8(0); else { this.u8(1); f(x); } }
  seq(xs, f) { this.count(xs.length); xs.forEach((x) => f(x)); }
  strs(xs) { this.seq(xs, (s) => this.str(s)); }

  typeDef(t) {
    switch (t.kind) {
      case "struct":
        if (t.extends) throw new Error("no reference form of `extends`");
        this.u8(1); this.str(t.name); this.u32(t.version);
        this.seq(t.fields, (f) => this.field(f));
        this.seq(t.rules ?? [], (r) => this.rule(r));
        return;
      case "table":
        this.u8(2); this.str(t.name); this.u32(t.version); this.flag(t.open);
        this.seq(t.columns, (c) => this.column(c));
        this.seq(t.rules ?? [], (r) => this.rule(r));
        return;
      case "enum":
        this.u8(3); this.str(t.name); this.str(t.tag ?? "type"); this.u32(t.version);
        this.seq(t.variants, (v) => {
          this.str(v.name);
          if (v.kind === "unit") this.u8(0);
          else if (v.kind === "struct") {
            this.u8(1);
            this.seq(v.fields, (f) => this.field(f));
            this.seq(v.rules ?? [], (r) => this.rule(r));
          } else { this.u8(2); this.str(v.of); }
        });
        return;
    }
    throw new Error(`no reference form of the declaration kind ${t.kind}`);
  }

  // A field: a `null` default of an option is no default.
  field(f) {
    this.str(f.name);
    this.fieldType(f.type);
    if (this.keeps()) {
      const none = f.default === null && f.type.kind === "option";
      if (f.default === undefined || none) this.u8(0);
      else { this.u8(1); this.literal(f.type, f.default); }
      this.flag(f.sensitive);
    }
    this.opt(f.unit, (u) => this.str(u));
    if (!f.resolve) this.u8(0);
    else if (f.resolve.policy === "computed") { this.u8(1); this.logic(f.resolve.expr); }
    else this.u8(2);
  }

  column(c) { this.field(c); this.flag(c.unique); this.flag(c.required ?? true); }

  character(c) { this.opt(c?.pattern, (p) => this.str(p)); this.opt(c?.values, (v) => this.strs(v)); }

  bound(inclusive, exclusive) {
    this.opt(inclusive ?? exclusive, (x) => { this.constraint(Number(x)); this.flag(inclusive === undefined); });
  }

  fieldType(t) {
    const i32s = (xs) => this.seq(xs, (x) => this.i32(x));
    const dims = () => { this.opt(t.nrow, (x) => this.u32(x)); this.opt(t.ncol, (x) => this.u32(x)); };
    if (t.allow_missing) this.u8(30);
    switch (t.kind) {
      case "logical": return this.u8(1);
      case "integer":
        this.u8(2);
        this.opt(t.min, (x) => this.i32(x)); this.opt(t.max, (x) => this.i32(x));
        this.opt(t.values, i32s); return this.flag(t.whole_doubles);
      case "position": return this.u8(3);
      case "double":
        this.u8(4);
        this.bound(t.min, t.exclusive_min); this.bound(t.max, t.exclusive_max);
        this.opt(t.values, (xs) => this.seq(xs, (x) => this.constraint(x)));
        return this.flag(t.integers);
      case "character": this.u8(5); return this.character(t);
      case "raw": return this.u8(6);
      case "date": return this.u8(7);
      case "posixct": this.u8(8); this.opt(t.zone, (z) => this.str(z)); return this.flag(t.round_to_microsecond);
      case "posixct_open": this.u8(9); return this.flag(t.round_to_microsecond);
      case "civil_datetime": return this.u8(10);
      case "factor": this.u8(11); this.strs(t.levels); return this.flag(t.ordered);
      case "factor_open": this.u8(12); return this.flag(t.ordered);
      case "matrix": this.u8(13); this.fieldType(t.element); return dims();
      case "array":
        this.u8(14); this.fieldType(t.element);
        return this.opt(t.dim, (d) => this.seq(d, (x) => this.u32(x)));
      case "sparse_matrix": this.u8(15); this.fieldType(t.element); return dims();
      case "matrix_of": this.u8(16); return this.str(t.of);
      case "table":
        this.u8(17); this.flag(t.open);
        this.seq(t.columns, (c) => this.column(c));
        return this.seq(t.rules ?? [], (r) => this.rule(r));
      case "table_of": this.u8(18); return this.str(t.of);
      case "semi_structured": return this.u8(19);
      case "host_class":
        this.u8(20); this.str(t.host); this.str(t.package ?? ""); this.str(t.class);
        return this.u8({ s3: 0, s4: 1, implicit: 2, s7: 3 }[t.system]);
      case "vec":
        this.u8(21); this.fieldType(t.element);
        this.opt(t.min_length, (x) => this.u64(x)); this.opt(t.max_length, (x) => this.u64(x));
        return this.flag(t.unique);
      case "option": this.u8(22); return this.fieldType(t.inner);
      case "btree_map": this.u8(23); this.fieldType(t.value); return this.character(t.keys);
      case "index_map": this.u8(24); this.fieldType(t.value); return this.character(t.keys);
      case "named": this.u8(25); return this.str(t.name);
      case "dyn": this.u8(26); return this.str(t.trait);
      case "subtype": this.u8(27); return this.str(t.of);
      case "file":
        this.u8(28); this.flag(t.format !== undefined);
        if (t.format !== undefined) this.str(t.format);
        return this.strs(t.secondary_files ?? []);
      case "directory": this.u8(29); this.u8(0); return this.strs(t.must_contain ?? []);
    }
    throw new Error(`no reference form of the field type ${t.kind}`);
  }

  rule(r) {
    this.logic(r.invariant);
    this.opt(r.when, (w) => this.logic(w));
    if (this.keeps()) { this.opt(r.id, (x) => this.str(x)); this.opt(r.description, (x) => this.str(x)); }
  }

  // An expression: a plain number is a double held as a constant (`-0` as
  // `+0`), `{"$double": name}` NaN or an infinity, and `{"$integer": n}` an integer. The operands of `cor` leave out
  // `"pearson"`, the coefficient of a call that states none.
  logic(x) {
    if (x === null) return this.u8(0);
    if (typeof x === "boolean") { this.u8(1); return this.flag(x); }
    if (typeof x === "number") { this.u8(3); return this.bits(x === 0 ? 0 : x); }
    if (isInteger(x)) { this.u8(2); return this.i32(x.$integer); }
    if (typeof x === "string") { this.u8(4); return this.str(x); }
    if (Array.isArray(x)) { this.u8(5); return this.seq(x, (y) => this.logic(y)); }
    const [op] = Object.keys(x);
    // A double that JSON has no number for, by its name.
    if (op === "$double") { this.u8(3); return this.bits(Number(x.$double)); }
    if (op === "val") { this.u8(6); return this.strs(x.val); }
    // A function of an element, whose name is no part of the identity: the element is
    // the count of the functions between it and its own, and the names of a member.
    if (op === "closure") {
      const [name, body] = x.closure;
      this.u8(8);
      this.elements.push(name); this.logic(body); this.elements.pop();
      return;
    }
    if (op === "element") {
      const [name, ...members] = x.element;
      this.u8(9); this.u8(this.elements.length - 1 - this.elements.lastIndexOf(name));
      return this.strs(members);
    }
    const stated = (xs) => (xs.length === 3 && xs[2] === "pearson" ? xs.slice(0, 2) : xs);
    let operands = x[op];
    if (op === "cor") {
      const within = operands.length === 1 ? operands[0]?.na_rm : undefined;
      operands = within === undefined ? stated(operands) : [{ na_rm: stated(within) }];
    }
    this.u8(7); this.str(op);
    this.seq(operands, (y) => this.logic(y));
  }

  // The literal of `x`, read by its type `t`: 16 is its missing value, and 0 its absent one.
  literal(t, x) {
    if (isMissing(t, x)) return this.u8(16);
    if (x === null || x === undefined) return this.u8(0);
    switch (t.kind) {
      case "option": return this.literal(t.inner, x);
      case "logical": this.u8(1); return this.flag(x);
      case "integer": case "position": this.u8(2); return this.i32(x);
      // A double of a literal, such as a default: `-0` as `+0`.
      case "double": { const v = num(x); this.u8(3); return this.bits(v === 0 ? 0 : v); }
      case "character": this.u8(4); return this.str(x);
      case "raw": { const b = Buffer.from(x, "base64"); this.u8(5); this.count(b.length); return this.raw(b); }
      case "date": this.u8(6); return this.i32(days(x));
      case "factor":
        this.u8(10);
        return this.seq(x, (l) => { if (l === null) this.u8(16); else { this.u8(4); this.str(l); } });
      case "factor_open": this.u8(9); this.strs(x.levels); return this.seq(x.codes, (c) => this.i32(c));
      case "vec": this.u8(10); return this.seq(x, (y) => this.literal(t.element, y));
      case "btree_map": {
        const keys = Object.keys(x).sort(byUtf8);
        this.u8(14);
        return this.seq(keys, (k) => { this.str(k); this.literal(t.value, x[k]); });
      }
      case "index_map": this.u8(14); return this.seq(x, (p) => { this.str(p.name); this.literal(t.value, p.value); });
      case "semi_structured": return this.semiStructured(x);
      case "named": return this.named(t.name, x);
      // The arguments of the call that makes a file or a directory.
      case "file": case "directory": {
        const endings = [...(x.secondary_files ?? [])].sort(byUtf8);
        this.u8(12); this.count(endings.length ? 2 : 1);
        this.str("path"); this.u8(4); this.str(x.path);
        if (!endings.length) return;
        this.str("secondary_files"); this.u8(10);
        return this.seq(endings, (e) => { this.u8(4); this.str(e); });
      }
    }
    throw new Error(`no reference literal of ${t.kind}`);
  }

  // A value of `type_semi_structured()`: `{"$integer": n}` an integer, another number
  // a double held as a constant, and the names of each object in the order
  // of their UTF-8 bytes.
  semiStructured(x) {
    if (x === null) return this.u8(0);
    if (typeof x === "boolean") { this.u8(1); return this.flag(x); }
    if (typeof x === "number") { this.u8(3); return this.bits(x === 0 ? 0 : x); }
    if (isInteger(x)) { this.u8(2); return this.i32(x.$integer); }
    if (typeof x === "string") { this.u8(4); return this.str(x); }
    if (Array.isArray(x)) { this.u8(10); return this.seq(x, (y) => this.semiStructured(y)); }
    const keys = Object.keys(x).sort(byUtf8);
    this.u8(14);
    this.seq(keys, (k) => { this.str(k); this.semiStructured(x[k]); });
  }

  // A value of a struct or an enum: the members present, in declared order.
  named(q, x) {
    const t = this.find(q);
    if (!t) throw new Error(`no declaration of ${q}`);
    const members = (fields) => {
      const present = fields.filter((f) => x[f.name] !== undefined);
      this.seq(present, (f) => { this.str(f.name); this.literal(f.type, x[f.name]); });
    };
    if (t.kind === "struct") { this.u8(12); return members(t.fields); }
    if (t.kind !== "enum") throw new Error(`no reference literal of the table ${q}`);
    const name = typeof x === "string" ? x : x[t.tag ?? "type"];
    const v = t.variants.find((y) => y.name === name);
    this.u8(13); this.str(name);
    if (v.kind === "unit") return this.u8(0);
    if (v.kind === "struct") { this.u8(1); return members(v.fields); }
    this.u8(2); members(this.find(v.of).fields);
  }

  param(p) {
    if (typeof p === "string") { this.u8(0); return this.str(p); }
    const bare = !p.dispatch && p.type === undefined && p.default === undefined && p.host_default === undefined
      && p.compute === undefined && p.columns_of === undefined;
    if (bare) { this.u8(0); return this.str(p.name); }
    this.u8(1); this.str(p.name); this.flag(p.dispatch);
    this.opt(p.type, (t) => this.fieldType(t));
    // The one default of an option is its absent value.
    if (p.default === undefined) this.u8(0);
    else if (p.type?.kind === "option") { this.u8(1); this.u8(0); }
    else { this.u8(1); this.literal(p.type, p.default); }
    this.opt(p.host_default, (h) => { this.str(h.host); this.str(h.text); });
    this.opt(p.compute, (c) => this.logic(c));
    this.opt(p.columns_of, (c) => this.str(c));
  }

  returnType(r) {
    if (r === undefined) return this.u8(0);
    if (r === "Self") return this.u8(1);
    this.u8(2); this.fieldType(r);
  }

  function(f) {
    this.str(f.name);
    this.u32(f.version ?? 1);
    this.seq(f.params, (p) => this.param(p));
    this.opt(f.positional, (k) => this.count(k));
    this.returnType(f.return_type);
    this.seq(f.rules ?? [], (r) => this.rule(r));
    this.seq(f.ensures ?? [], (r) => this.rule(r));
    this.u8(f.typed === "strict" ? 1 : 0);
    this.flag(f.stochastic);
    this.opt(f.on, (q) => this.str(q));
  }

  method(m) {
    this.str(m.name);
    this.seq(m.params, (p) => this.param(p));
    this.opt(m.positional, (k) => this.count(k));
    this.returnType(m.return_type);
    this.flag(m.stochastic); this.flag(m.has_default_impl);
    this.seq(m.rules ?? [], (r) => this.rule(r));
    this.seq(m.ensures ?? [], (r) => this.rule(r));
  }

  trait(t) {
    this.str(t.name);
    this.seq(t.methods, (m) => this.method(m));
    this.seq(t.required_fields ?? [], (f) => { this.str(f.name); this.fieldType(f.type); });
    this.strs(t.supertraits ?? []);
    this.opt(t.tag, (x) => this.str(x));
    this.flag(t.generic);
    this.u8(t.extra_type_params ?? 0);
  }

  // A workflow (identity/workflow.rs, the module's layout).
  workflow(w) {
    this.str(w.name);
    this.seq(w.params ?? [], (p) => this.param(p));
    this.opt(w.positional, (k) => this.count(k));
    this.opt(w.return_type, (t) => this.fieldType(t));
    this.seq(w.rules ?? [], (r) => this.rule(r));
    this.seq(w.steps, (s) => {
      this.str(s.name);
      if (s.value.kind !== "if") { this.u8(0); return this.side(s.value); }
      this.u8(1); this.logic(s.value.condition); this.side(s.value.then);
      this.opt(s.value.otherwise, (x) => this.side(x));
    });
  }

  // An action, or a step before it.
  side(x) {
    switch (x.kind) {
      case "call":
        this.u8(0);
        this.u8({ function: 0, generic: 1, struct: 2, variant: 3 }[x.callee.kind]);
        this.str(x.callee.name);
        if (x.callee.kind === "variant") this.str(x.callee.variant);
        return this.args(x.args);
      case "question":
        this.u8(1); this.fieldType(x.type);
        this.opt(x.show, (p) => this.strs(p));
        return this.u8(0);
      case "earlier": this.u8(2); return this.strs(x.path);
    }
    throw new Error(`no reference form of the action ${x.kind}`);
  }

  args(xs) { this.seq(xs ?? [], (a) => { this.str(a.name); this.argument(a.value); }); }

  argument(a) {
    switch (a.kind) {
      case "source": this.u8(0); return this.strs(a.path);
      case "constant": this.u8(1); return this.constantOf(a.constant);
      case "function": this.u8(2); return this.str(a.name);
      case "named": this.u8(3); return this.args(a.args);
    }
    throw new Error(`no reference form of the argument ${a.kind}`);
  }

  constantOf(c) {
    switch (c.kind) {
      case "value": this.u8(0); this.fieldType(c.type); return this.literal(c.type, c.value);
      case "rule": this.u8(1); return this.rule(c.rule);
      case "calc":
        this.u8(2); this.logic(c.expr);
        this.opt(c.type, (t) => this.fieldType(t));
        return this.opt(c.names, (xs) => this.strs(xs));
      case "each": this.u8(3); return this.logic(c.expr);
      case "type": this.u8(4); return this.fieldType(c.type);
      case "list":
        this.u8(5);
        return this.seq(c.items, (i) => { this.opt(i.name, (n) => this.str(n)); this.constantOf(i.constant); });
    }
    throw new Error(`no reference form of the constant ${c.kind}`);
  }

  // A set of reached types: each qualified name, in the order of its UTF-8
  // bytes, then 0, or 1 and the type's own digest.
  reached(set) {
    const names = [...set.keys()].sort(byUtf8);
    this.count(names.length);
    names.forEach((q) => { this.str(q); this.opt(set.get(q), (d) => this.raw(d)); });
  }
}

const ownMagic = (strip) => (strip === "declaration" ? "R8TD" : "R8TV");

function ownPreimage(t, strip, find) {
  const w = new Form(ownMagic(strip), strip, find);
  w.typeDef(t);
  return w.done();
}

// The named types that a field type names, through vectors, matrices,
// arrays, options, maps, and the columns of a table.
function namedTypes(t, out) {
  switch (t.kind) {
    case "named": out.push(t.name); break;
    case "matrix_of": case "table_of": out.push(t.of); break;
    case "matrix": case "array": case "sparse_matrix": case "vec": namedTypes(t.element, out); break;
    case "option": namedTypes(t.inner, out); break;
    case "btree_map": case "index_map": namedTypes(t.value, out); break;
    case "table": t.columns.forEach((c) => namedTypes(c.type, out)); break;
  }
  return out;
}

// The types that `roots` reach through the fields of structs and the
// variants of enums, each with its own digest, or `null` outside `find`.
function reachedSet(roots, find, strip) {
  const seen = new Map();
  const walk = (q) => {
    if (seen.has(q)) return;
    const t = find(q);
    seen.set(q, t ? digest(ownPreimage(t, strip, find)) : null);
    if (!t) return;
    const names = [];
    if (t.kind === "struct") t.fields.forEach((f) => namedTypes(f.type, names));
    if (t.kind === "enum") t.variants.forEach((v) => {
      if (v.kind === "struct") v.fields.forEach((f) => namedTypes(f.type, names));
      if (v.kind === "newtype") names.push(v.of);
    });
    names.forEach(walk);
  };
  roots.forEach(walk);
  return seen;
}

function declarationPreimage(q, find, strip) {
  const w = new Form(strip === "declaration" ? "R8DH" : "R8VH", strip, find);
  w.reached(reachedSet([q], find, strip));
  return w.done();
}

function functionPreimage(f, find) {
  const names = [];
  f.params.forEach((p) => { if (typeof p !== "string" && p.type) namedTypes(p.type, names); });
  if (f.return_type !== undefined && f.return_type !== "Self") namedTypes(f.return_type, names);
  const w = new Form("R8FH", "declaration", find);
  w.function(f);
  w.reached(reachedSet(names, find, "declaration"));
  return w.done();
}

function traitPreimage(t, find) {
  const w = new Form("R8TH", "declaration", find);
  w.trait(t);
  return w.done();
}

// What a workflow reaches (identity/reached.rs), in the order of the hash:
// each entry its kind (0 a type, 1 a function, 2 a generic, 3 a trait), its
// qualified name, and its own digest, `null` where the documents do not declare it.
function workflowReached(w, find, docs) {
  const found = [new Map(), new Map(), new Map(), new Map()];
  const own = (magic, write) => { const f = new Form(magic, "declaration", find); write(f); return digest(f.done()); };
  const meet = (kind, q) => {
    if (found[kind].has(q)) return;
    found[kind].set(q, null);
    const [ns, name] = q.split("::");
    if (kind === 0) {
      const t = find(q);
      if (!t) return;
      found[0].set(q, digest(ownPreimage(t, "declaration", find)));
      [...(t.fields ?? []), ...(t.columns ?? [])].forEach((f) => type(f.type));
      (t.variants ?? []).forEach((v) => {
        (v.fields ?? []).forEach((f) => type(f.type));
        if (v.kind === "newtype") meet(0, v.of);
      });
      return;
    }
    if (kind === 3) {
      const t = declared(docs, "traits", q);
      if (!t) return;
      found[3].set(q, digest(traitPreimage(t, find)));
      (t.supertraits ?? []).forEach((s) => meet(3, s));
      (t.required_fields ?? []).forEach((f) => type(f.type));
      t.methods.forEach(signature);
      return;
    }
    const traits = docs.filter((d) => d.namespace === ns).flatMap((d) => d.traits ?? []);
    const def = kind === 1 ? declared(docs, "functions", q)
      : traits.flatMap((t) => t.methods).find((m) => m.name === name);
    if (!def) return;
    found[kind].set(q, kind === 1 ? own("R8FD", (f) => f.function(def)) : own("R8GD", (f) => { f.str(q); f.method(def); }));
    signature(def);
  };
  const type = (t) => {
    if (t === undefined || t === "Self") return;
    if (t.kind === "subtype") return meet(0, t.of);
    if (t.kind === "dyn") return meet(3, t.trait);
    if (t.kind === "table") return t.columns.forEach((c) => type(c.type));
    const inner = t.element ?? t.inner ?? t.value;
    if (inner) return type(inner);
    namedTypes(t, []).forEach((q) => meet(0, q));
  };
  const signature = (f) => { (f.params ?? []).forEach((p) => type(p.type)); type(f.return_type); };
  const logic = (x) => {
    if (Array.isArray(x)) return x.forEach(logic);
    if (x === null || typeof x !== "object" || isInteger(x) || x.val) return;
    if (x.call) meet(1, x.call[0]);
    Object.values(x).forEach(logic);
  };
  const rule = (r) => { logic(r.invariant); logic(r.when ?? null); };
  const constant = (c) => {
    if (c.type) type(c.type);
    if (c.expr !== undefined) logic(c.expr);
    if (c.rule) rule(c.rule);
    (c.items ?? []).forEach((i) => constant(i.constant));
  };
  const args = (xs) => (xs ?? []).forEach(({ value: a }) => {
    if (a.kind === "constant") constant(a.constant);
    if (a.kind === "function") meet(1, a.name);
    if (a.kind === "named") args(a.args);
  });
  const side = (x) => {
    if (x?.kind === "question") type(x.type);
    if (x?.kind !== "call") return;
    meet({ function: 1, generic: 2 }[x.callee.kind] ?? 0, x.callee.name);
    args(x.args);
  };
  signature(w);
  (w.rules ?? []).forEach(rule);
  w.steps.forEach(({ value: v }) => {
    if (v.kind !== "if") return side(v);
    logic(v.condition); side(v.then); side(v.otherwise);
  });
  return found.flatMap((m, kind) => [...m.keys()].sort(byUtf8).map((name) => ({ kind, name, digest: m.get(name) })));
}

// The expectation of an `identity` case of a workflow: the preimage of its
// digest (`R8WD`), what it reaches, and its hash (`R8WH`).
function workflowIdentity(w, find, docs) {
  const form = new Form("R8WD", "declaration", find);
  form.workflow(w);
  const preimage = form.done(), reached = workflowReached(w, find, docs);
  const h = new Form("R8WH", "declaration", find);
  h.raw(digest(preimage));
  h.seq(reached, (r) => { h.u8(r.kind); h.str(r.name); h.opt(r.digest, (d) => h.raw(d)); });
  return {
    preimage: preimage.toString("hex"),
    hash: sha256(h.done()),
    reached: reached.map((r) => ({
      kind: ["type", "function", "generic", "trait"][r.kind],
      name: r.name,
      digest: r.digest ? "sha256:" + r.digest.toString("hex") : null,
    })),
  };
}

function ruleDigest(r, find) {
  const w = new Form("R8RL", "declaration", find);
  w.rule(r);
  return digest(w.done());
}

function typeDigest(t, find) {
  const w = new Form("R8FT", "declaration", find);
  w.fieldType(t);
  return digest(w.done());
}

// The declaration of the qualified name `q` among the members `key`
// (`functions`, `traits`, `workflows`) of the documents `docs`.
function declared(docs, key, q) {
  const [ns, name] = q.split("::");
  return docs.find((d) => d.namespace === ns)?.[key]?.find((x) => x.name === name);
}

// The expectation of an `identity` case: the preimage of a type's own digest
// and its two declaration hashes, or the preimage and the hash of a function
// or a trait, or those of a workflow with what it reaches.
function identity(c, find, docs) {
  if (c.input?.function) {
    const p = functionPreimage(declared(docs, "functions", c.input.function), find);
    return { preimage: p.toString("hex"), hash: sha256(p) };
  }
  if (c.input?.trait) {
    const p = traitPreimage(declared(docs, "traits", c.input.trait), find);
    return { preimage: p.toString("hex"), hash: sha256(p) };
  }
  if (c.input?.workflow) return workflowIdentity(declared(docs, "workflows", c.input.workflow), find, docs);
  return {
    preimage: ownPreimage(find(c.type), "declaration", find).toString("hex"),
    hash: sha256(declarationPreimage(c.type, find, "declaration")),
    value_hash: sha256(declarationPreimage(c.type, find, "value")),
  };
}

// The plan format, `plan::FORMAT`.
const PLAN_FORMAT = 1;

// The preimage of the plan hash of the call that a `plan_hash` case's input
// states (`R8PH`, rust/crates/rtemis-r8/src/plan/hash.rs): the function's
// name, then a tag of the kind of call and its arguments, each list in the
// call's order and the typed functions a set in the order of their names'
// UTF-8 bytes, each with its hash or 0 where the documents declare it not.
function planPreimage(input, find, docs) {
  const w = new Form("R8PH", "declaration", find);
  w.u32(PLAN_FORMAT);
  w.str(input.function);
  const declaration = (q) => w.raw(digest(declarationPreimage(q, find, "declaration")));
  const functions = (qs) => {
    const names = [...new Set(qs)].sort(byUtf8);
    w.count(names.length);
    names.forEach((q) => {
      w.str(q);
      w.opt(declared(docs, "functions", q), (f) => w.raw(digest(functionPreimage(f, find))));
    });
  };
  const strs = (v) => w.strs(v);
  const str = (s) => w.str(s);
  switch (input.kind) {
    case "list":
      w.u8(1);
      functions([input.typed]);
      break;
    case "table":
      w.u8(2);
      declaration(input.table);
      w.strs(input.by);
      w.flag(input.summary);
      w.seq(input.expressions, (e) => { w.str(e.column); w.logic(e.expr); });
      functions(input.functions);
      break;
    case "join": {
      // 3 a join, 6 an as-of join, and 7 an overlap join: the join's members,
      // then the ordered match, `max_distance` with the tag of its kind as the
      // call gives it, 1 an integer, 2 a double, and 3 a duration.
      const o = input.ordered;
      w.u8(o === null ? 3 : o.match === "asof" ? 6 : 7);
      declaration(input.x);
      declaration(input.y);
      w.strs(input.by);
      w.strs(input.by_y);
      w.str(input.how);
      w.str(input.relationship);
      w.str(input.must_match);
      w.opt(input.suffix_y, str);
      if (o !== null && o.match === "asof") {
        w.str(o.x);
        w.str(o.y);
        w.flag(o.forward);
        w.flag(o.exact);
        w.opt(o.max_distance, (d) => {
          if (isInteger(d)) { w.u8(1); w.i32(d.$integer); }
          else if (typeof d === "number") { w.u8(2); w.constraint(d); }
          else { w.u8(3); w.constraint(d.value); w.str(d.unit); }
        });
      } else if (o !== null) {
        w.flag(o.point_in_y);
        w.strs(o.x);
        w.strs(o.y);
        w.str(o.bounds);
      }
      break;
    }
    case "pivot":
      w.u8(4);
      declaration(input.x);
      w.str(input.names_from);
      w.opt(input.values_from, strs);
      w.opt(input.aggregates, (a) => w.seq(a, (e) => {
        w.str(e.name);
        w.logic(e.expr);
        w.opt(e.type, (t) => w.fieldType(t));
      }));
      w.opt(input.by, strs);
      w.str(input.separator);
      functions(input.functions);
      break;
    case "unpivot":
      w.u8(5);
      declaration(input.x);
      w.seq(input.groups, (g) => { w.opt(g.name, str); w.strs(g.columns); });
      w.str(input.names_to);
      w.opt(input.values_to, str);
      w.opt(input.labels, strs);
      w.flag(input.drop_missing);
      w.str(input.row_order);
      break;
    default:
      throw new Error(`a plan_hash case of no kind of call: ${input.kind}`);
  }
  return w.done();
}

// The columns that the entries of a `plan` case compute, each its name and its
// expression: an entry with `each` of named columns computes one column for
// each, whose name it takes, and any other entry the column of its name.
function computed(entries) {
  const each = (e) => {
    if (Array.isArray(e)) return e.map(each).find((x) => x !== undefined);
    if (e === null || typeof e !== "object") return undefined;
    if (e.each !== undefined) return e.each;
    return each(Object.values(e));
  };
  const at = (e, column) => {
    if (Array.isArray(e)) return e.map((x) => at(x, column));
    if (e === null || typeof e !== "object") return e;
    if (e.each !== undefined) return { val: [column] };
    return Object.fromEntries(Object.entries(e).map(([k, x]) => [k, at(x, column)]));
  };
  return entries.flatMap(({ name, expr }) => {
    const selected = each(expr);
    if (selected === undefined) return [{ column: name, expr }];
    const [form, columns] = selected;
    if (form !== "names") throw new Error(`an \`each\` of the form ${form}`);
    return columns.map((c) => ({ column: c, expr: at(expr, c) }));
  });
}

// The typed functions that the expression `e` calls.
function called(e) {
  if (e === null || typeof e !== "object") return [];
  const inner = Object.values(e).flatMap(called);
  return e.call === undefined ? inner : [e.call[0], ...inner];
}

// The input of the plan hash of the call that a `plan` or a `join` case
// states, with the defaults of its options (conformance/README.md); `null`
// for a join with an ordered match.
function planInput(c, docs) {
  const o = c.options;
  if (c.op === "plan" && o.typed !== undefined) return { function: o.function, kind: "list", typed: o.typed };
  if (c.op === "plan") {
    const expressions = computed(o.entries);
    return {
      function: o.function, kind: "table", table: c.type, by: o.by ?? [], summary: o.summary ?? true,
      expressions, functions: expressions.flatMap((e) => called(e.expr)),
    };
  }
  if (["asof", "point", "point_y", "endpoints", "endpoints_y", "bounds"].some((k) => o[k] !== undefined)) return null;
  const names = (q) => declared(docs, "types", q).columns.map((x) => x.name);
  const by = o.by ?? names(c.type).filter((n) => names(o.type_y).includes(n));
  return {
    function: "R8::join", kind: "join", x: c.type, y: o.type_y, by, by_y: o.by_y ?? by,
    how: o.how ?? "left", relationship: o.relationship ?? "many_to_one", must_match: o.must_match ?? "none",
    suffix_y: o.suffix_y ?? null, ordered: null,
  };
}

// The plans within the expectation `v`: each object with `plan_hash`.
const plansOf = (v) => v === null || typeof v !== "object" ? []
  : [...(v.plan_hash === undefined ? [] : [v]), ...Object.values(v).flatMap(plansOf)];

// ------------------------------------------------------------------ files

// JSON.stringify(v, null, 2), each `Num` written as its source text.
function pretty(v, indent = "") {
  if (v instanceof Num) return v.source;
  const inner = indent + "  ";
  if (Array.isArray(v)) {
    if (v.length === 0) return "[]";
    return "[\n" + v.map((x) => inner + (x === undefined ? "null" : pretty(x, inner))).join(",\n") + "\n" + indent + "]";
  }
  if (v !== null && typeof v === "object") {
    const keys = Object.keys(v).filter((k) => v[k] !== undefined);
    if (keys.length === 0) return "{}";
    return "{\n" + keys.map((k) => inner + JSON.stringify(k) + ": " + pretty(v[k], inner)).join(",\n") + "\n" + indent + "}";
  }
  return JSON.stringify(v);
}

const documents = (ir) => (ir === undefined ? [] : Array.isArray(ir) ? ir : [ir]);

// A member of a text whose value is a digest: the text before the value, and
// the member's name.
const DIGEST_MEMBER = /("((?:[^"\\]|\\.)*)"\s*:\s*)"sha256:[0-9a-f]{64}"/g;

// The text and the expectation of a `document_read` case. Each member of the
// text whose value is a digest, as in `$declarations`, takes the `R8VH` of the
// type it names in the declarations of `options.made`, or of the suite's `ir`
// where the case gives none; any other text stays as written. A valid case
// expects the hash of the value read, the document without its envelope.
function documentRead(c, find, hash) {
  const made = c.options?.made === undefined ? find : makeLookup(documents(c.options.made));
  const text = c.input.text.replace(DIGEST_MEMBER, (member, before, name) =>
    made(name) ? before + JSON.stringify(sha256(declarationPreimage(name, made, "value"))) : member);
  if (!c.expect.valid) return { text, expect: c.expect };
  const v = JSON.parse(text);
  for (const k of ["$type", "$types", "$declarations", "$ir"]) delete v[k];
  return { text, expect: { valid: true, hash: hash()(c.type, v) } };
}

// --round-trip: for each suite of the corpus (every `.json` file under
// conformance/ but corpus.schema.json and hosts.json), and each set of IR
// documents in it (the suite's `ir`, and the input of each case of `declare`,
// `refine`, and `update`, in that order), writes the text of each document as
// JSON.stringify writes it after JSON.parse reads it, and writes one line of
// conformance/node-round-trip.tsv for the suite: its path, the number of its
// sets, and the SHA-256 of its sets, each its place, a newline, the number of
// its documents, a newline, and each text followed by a newline. The crate's
// runner computes the same digest from its emulation of JSON.stringify on
// every run (tests/conformance/round_trip.rs).
if (process.argv[2] === "--round-trip") {
  const root = fileURLToPath(new URL("../", import.meta.url));
  const paths = readdirSync(root, { recursive: true })
    .map((p) => p.split(sep).join("/"))
    .filter((p) => p.endsWith(".json") && !["corpus.schema.json", "hosts.json"].includes(basename(p)))
    .sort((a, b) => (a < b ? -1 : a > b ? 1 : 0));
  const lines = [];
  for (const name of paths) {
    const suite = JSON.parse(readFileSync(resolve(root, name), "utf8"));
    const sets = suite.ir === undefined ? [] : [["ir", suite.ir]];
    for (const c of suite.cases) {
      if (["declare", "refine", "update"].includes(c.op)) sets.push(["case:" + c.id, c.input]);
    }
    const digest = createHash("sha256");
    for (const [place, ir] of sets) {
      const texts = documents(ir).map((d) => JSON.stringify(d));
      digest.update(place + "\n" + texts.length + "\n" + texts.map((t) => t + "\n").join(""));
    }
    lines.push([name, sets.length, digest.digest("hex")].join("\t"));
  }
  writeFileSync(resolve(root, "node-round-trip.tsv"), lines.join("\n") + "\n");
  console.log(lines.length, "suites");
  process.exit(0);
}

for (const path of process.argv.slice(2)) {
  const text = readFileSync(path, "utf8");
  const suite = JSON.parse(text), exact = JSON.parse(text, keepSource);
  const docs = documents(suite.ir);
  const find = makeLookup(docs);
  const hash = () => hashWriter(find);
  suite.cases.forEach((c, i) => {
    const e = exact.cases[i];
    if (c.op === "canonical") e.expect = { json: jcs(normalizer(find)(c.type, c.input)) };
    if (c.op === "hash") e.expect = { hash: hash()(c.type, c.input) };
    if (c.op === "identity") e.expect = identity(c, find, docs);
    if (c.op === "plan_hash") {
      const p = planPreimage(c.input, find, docs);
      e.expect = { preimage: p.toString("hex"), hash: sha256(p) };
    }
    if (c.op === "plan" || c.op === "join") {
      const input = plansOf(c.expect).length > 0 ? planInput(c, docs) : null;
      if (input !== null) {
        const h = sha256(planPreimage(input, find, docs));
        plansOf(e.expect).forEach((p) => { p.plan_hash = h; });
      }
    }
    if (c.op === "document_read") {
      const { text, expect } = documentRead(c, find, hash);
      e.input.text = text;
      e.expect = expect;
    }
    const v = c.expect && c.expect.value;
    // The result of a `declared_again` case is of the declarations of the case.
    const declared = c.op === "declared_again" ? makeLookup(documents(c.options.declared)) : () => undefined;
    const now = (q) => declared(q) ?? find(q);
    if (v && v.document !== undefined) e.expect.value.hash = hashWriter(now)(v.type, v.document);
  });
  writeFileSync(path, pretty(exact) + "\n");
  console.log(path, suite.cases.length, "cases");
}
