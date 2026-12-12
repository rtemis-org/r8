// reference-canonical.mjs
// An independent implementation of R8's canonical JSON form, declaration hash,
// and content hash (R8V1, with the digests R8C2, R8T2, R8M2, and R8S2), written
// from the specification in rust/crates/rtemis-r8/src/canonical.rs and
// rust/crates/rtemis-r8/src/hash.rs. It fills the `expect` of every `canonical` and
// `hash` case of the suites given, and the `hash` of each expected result table
// (`expect.value`), which the runners then compare with their own results.
//
// Run: node conformance/tools/reference-canonical.mjs conformance/canonical/*.json conformance/hash/*.json conformance/table/*.json

import { readFileSync, writeFileSync } from "node:fs";
import { createHash } from "node:crypto";

// RFC 8785: JSON.stringify for scalars, members sorted by UTF-16 code units.
const jcs = (v) => {
  if (Array.isArray(v)) return "[" + v.map(jcs).join(",") + "]";
  if (v !== null && typeof v === "object") {
    return "{" + Object.keys(v).sort().map((k) => JSON.stringify(k) + ":" + jcs(v[k])).join(",") + "}";
  }
  return JSON.stringify(v);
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
const tagOf = (t) => TAG[unwrap(t).kind] ?? 0;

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
  out.raw(runDigest(tag, v.data));
  v.shape.forEach((_, i) => {
    const names = v.dimnames?.[i];
    if (names) { out.u8(1); names.forEach((n) => out.str(n)); } else out.u8(0);
  });
  return digest(out.done());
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
  out.raw(runDigest(tag, v.data));
  return digest(out.done());
}

// The default type of each kind of column inside `option`, which a column
// does not store: a factor's type states its levels and has none.
const KIND_DEFAULT = {
  logical: { kind: "logical" },
  integer: { kind: "integer" },
  double: { kind: "double", infinite: true, nan: true },
  character: { kind: "character" },
  date: { kind: "date" },
  posixct: { kind: "posixct" },
  civil_datetime: { kind: "civil_datetime" },
};

// The type of each column of a table: the declared one, or the one listed in
// `$columns`.
const columnType = (columns, v, name) => columns.find((c) => c.name === name)?.type ?? v.$columns?.[name] ?? { kind: "json" };

// R8T2: a table, its columns in the order of the UTF-8 bytes of their names.
function tableDigest(columns, v) {
  const out = new Bytes();
  const names = Object.keys(v).filter((k) => !k.startsWith("$")).sort(byUtf8);
  out.ascii("R8T2"); out.u64(v.$length); out.u32(names.length);
  for (const name of names) {
    const t = columnType(columns, v, name), tag = tagOf(t);
    out.str(name);
    out.raw(tag === 7 ? factorDigest(t, v[name]) : runDigest(tag, v[name]));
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
    const d = KIND_DEFAULT[t.inner?.kind];
    if (t.kind === "option" && d && jcs(t.inner) === jcs(d)) continue;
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
// where the document leaves the member out, and otherwise the member, whose
// `null`, valid at an option, is the missing value.
const given = (f, x) => (x === undefined ? f.default ?? null : x);

// The normalized JSON form, which `canonical` cases state.
function normalizer(find) {
  const fields = (defs, v) => Object.fromEntries(defs.map((f) => {
    const x = v?.[f.name];
    return [f.name, val(f.type, given(f, x))];
  }));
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
      case "vec": return v.map((x) => val(t.element, x));
      case "btree_map": return Object.fromEntries(Object.entries(v).map(([k, x]) => [k, val(t.value, x)]));
      case "index_map": return v.map((p) => ({ name: p.name, value: val(t.value, p.value) }));
      case "named": return named(t.name, v);
      default: return v;
    }
  };
  return named;
}

// R8V1: the value read in declared order, each value after its tag.
function hashWriter(find, declarationHash) {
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
    types.forEach(([k, t]) => { out.str(k); out.str(jcs(t)); });
    const extra = Object.keys(v).filter((k) => !k.startsWith("$") && !columns.some((c) => c.name === k));
    const order = named ? v.$order ?? extra : [];
    out.u32(order.length);
    order.forEach((k) => out.str(k));
    const units = named ? order.filter((k) => v.$facts?.[k]?.unit).sort(byUtf8) : [];
    out.u32(units.length);
    units.forEach((k) => { out.str(k); out.str(v.$facts[k].unit); });
    const rules = v.$rules ?? [];
    out.u32(rules.length);
    rules.forEach((r) => out.str(jcs(r)));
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
    if (v === null) { out.u8(0); return; }
    switch (t.kind) {
      case "option": return value(t.inner, v);
      case "logical": out.u8(1); out.u8(v ? 1 : 0); return;
      case "integer": out.u8(2); out.i32(v); return;
      case "position": out.u8(21); out.i32(v); return;
      case "double": out.u8(3); out.f64(num(v)); return;
      case "character": out.u8(4); out.str(v); return;
      case "raw": { const b = Buffer.from(v, "base64"); out.u8(7); out.u64(b.length); out.raw(b); return; }
      case "date": out.u8(5); out.i32(days(v)); return;
      case "posixct": case "posixct_open": out.u8(6); out.i64(micros(v)); return;
      case "civil_datetime": out.u8(20); out.i64(micros(v)); return;
      case "factor": case "factor_open": out.u8(8); out.raw(factorDigest(t, v)); return;
      case "vec": {
        const tag = tagOf(t.element);
        if ((tag >= 1 && tag <= 6) || tag === 8 || tag === 9) { out.u8(8); out.raw(runDigest(tag, v)); return; }
        out.u8(9); out.u64(v.length);
        v.forEach((x) => value(t.element, x));
        return;
      }
      case "btree_map": {
        const keys = Object.keys(v).sort(byUtf8);
        out.u8(10); out.u64(keys.length);
        keys.forEach((k) => { out.str(k); value(t.value, v[k]); });
        return;
      }
      case "index_map":
        out.u8(11); out.u64(v.length);
        v.forEach((p) => { out.str(p.name); value(t.value, p.value); });
        return;
      case "json": out.u8(12); out.str(jcs(v)); return;
      case "matrix": case "array": out.u8(14); out.raw(denseDigest(t.element, v)); return;
      case "matrix_of": out.u8(14); out.raw(denseDigest(find(t.of).fields[0].type, v)); return;
      case "sparse_matrix": out.u8(15); out.raw(sparseDigest(t.element, v)); return;
      case "table": table(t.columns, v, false); return;
      case "table_of": table(find(t.of).fields, v, false); return;
      case "named": named(t.name, v); return;
      default: throw new Error(`no reference form of ${t.kind}`);
    }
  };
  return (q, v) => {
    out.ascii("R8V1"); out.str(q);
    out.raw(Buffer.from(declarationHash(q, find).slice("sha256:".length), "hex"));
    named(q, v);
    return sha256(out.done());
  };
}

// Declaration hash: every reachable named type, descriptions emptied and
// extensions removed, in the IR's canonical form.
function declarationHash(q, find) {
  const seen = {};
  const strip = (fs) => fs.forEach((f) => {
    if ("description" in f) f.description = "";
    delete f.extensions;
    const t = f.type.kind === "option" ? f.type.inner : f.type;
    if (t.kind === "table") strip(t.columns);
  });
  const reach = (name) => {
    if (name in seen) return;
    const t = find(name);
    if (!t) { seen[name] = null; return; }
    const c = structuredClone(t);
    if ("description" in c) c.description = "";
    delete c.extensions;
    if (c.kind === "struct") strip(c.fields);
    else if (c.kind === "table") strip(c.columns);
    else c.variants.forEach((x) => { if ("description" in x) x.description = ""; if (x.kind === "struct") strip(x.fields); });
    seen[name] = c;
    const refs = [];
    const walk = (ty) => {
      switch (ty.kind) {
        case "named": refs.push(ty.name); break;
        case "matrix_of": case "table_of": refs.push(ty.of); break;
        case "option": walk(ty.inner); break;
        case "vec": case "matrix": case "array": case "sparse_matrix": walk(ty.element); break;
        case "btree_map": case "index_map": walk(ty.value); break;
        case "table": ty.columns.forEach((col) => walk(col.type)); break;
      }
    };
    if (t.kind === "struct") t.fields.forEach((f) => walk(f.type));
    else if (t.kind === "enum") t.variants.forEach((x) => { if (x.kind === "struct") x.fields.forEach((f) => walk(f.type)); if (x.kind === "newtype") refs.push(x.of); });
    refs.forEach(reach);
  };
  reach(q);
  return sha256(jcs(seen));
}

for (const path of process.argv.slice(2)) {
  const suite = JSON.parse(readFileSync(path, "utf8"));
  const docs = Array.isArray(suite.ir) ? suite.ir : [suite.ir];
  const find = makeLookup(docs);
  for (const c of suite.cases) {
    if (c.op === "canonical") c.expect = { json: jcs(normalizer(find)(c.type, c.input)) };
    if (c.op === "hash") c.expect = { hash: hashWriter(find, declarationHash)(c.type, c.input) };
    const v = c.expect && c.expect.value;
    if (v && v.document !== undefined) v.hash = hashWriter(find, declarationHash)(v.type, v.document);
  }
  writeFileSync(path, JSON.stringify(suite, null, 2) + "\n");
  console.log(path, suite.cases.length, "cases");
}
