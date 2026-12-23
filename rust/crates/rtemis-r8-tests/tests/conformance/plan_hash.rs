//! The runner of `plan_hash` cases: the golden preimage of the plan hash of a
//! call (`R8PH`) and the hash, each compared with what the corpus states. A
//! case's `input` names the function called, the kind of call, and every
//! argument that the kind's hash reads.

use rtemis_r8::identity::{Digest, hex};
use rtemis_r8::ir::{FieldType, Logic};
use rtemis_r8::name::QualifiedName;
use rtemis_r8::plan::hash::{Arguments, Distance, OrderedMatch, preimage};
use rtemis_r8::rules::DocumentSet;
use serde_json::{Value, json};

/// Runs one `plan_hash` case.
pub fn run(ir: Option<&DocumentSet>, case: &Value) -> Option<String> {
    let Some(docs) = ir else {
        return Some("a plan_hash case needs the suite's `ir`".to_string());
    };
    let input = &case["input"];
    let Some(function) = input["function"].as_str() else {
        return Some("a plan_hash case names its `function`".to_string());
    };
    let read = match Read::of(input) {
        Ok(r) => r,
        Err(m) => return Some(m),
    };
    let bytes = preimage(function, &read.arguments(), docs);
    let got = json!({ "preimage": hex(&bytes), "hash": Digest::of(&bytes).to_string() });
    (got != case["expect"]).then(|| format!("plan_hash {got}, expected {}", case["expect"]))
}

/// A case's arguments read from its JSON, which [`Read::arguments`] lends.
enum Read<'a> {
    List(QualifiedName),
    Table {
        table: QualifiedName,
        by: Vec<&'a str>,
        summary: bool,
        expressions: Vec<(&'a str, Logic)>,
        functions: Vec<QualifiedName>,
    },
    Join {
        x: QualifiedName,
        y: QualifiedName,
        by: Vec<String>,
        by_y: Vec<String>,
        how: &'a str,
        relationship: &'a str,
        must_match: &'a str,
        suffix_y: Option<&'a str>,
        ordered: Option<ReadOrdered<'a>>,
    },
    Pivot {
        x: QualifiedName,
        names_from: &'a str,
        values_from: Option<Vec<&'a str>>,
        aggregates: Option<Vec<(&'a str, Logic, Option<FieldType>)>>,
        by: Option<Vec<&'a str>>,
        separator: &'a str,
        functions: Vec<QualifiedName>,
    },
    Unpivot {
        x: QualifiedName,
        groups: Vec<(Option<&'a str>, Vec<&'a str>)>,
        names_to: &'a str,
        values_to: Option<&'a str>,
        labels: Option<Vec<&'a str>>,
        drop_missing: bool,
        row_order: &'a str,
    },
}

/// The ordered match of a join case: `{"match": "asof", ...}` or
/// `{"match": "overlap", ...}`.
enum ReadOrdered<'a> {
    AsOf {
        x: &'a str,
        y: &'a str,
        forward: bool,
        exact: bool,
        max_distance: Option<Distance<'a>>,
    },
    Overlap {
        point_in_y: bool,
        x: Vec<&'a str>,
        y: Vec<&'a str>,
        bounds: &'a str,
    },
}

impl<'a> ReadOrdered<'a> {
    fn of(v: &'a Value) -> Result<Option<ReadOrdered<'a>>, String> {
        if v.is_null() {
            return Ok(None);
        }
        let o = Input(v);
        Ok(Some(match o.str("match")? {
            "asof" => ReadOrdered::AsOf {
                x: o.str("x")?,
                y: o.str("y")?,
                forward: o.flag("forward")?,
                exact: o.flag("exact")?,
                max_distance: distance(o.member("max_distance")?)?,
            },
            "overlap" => ReadOrdered::Overlap {
                point_in_y: o.flag("point_in_y")?,
                x: o.strs("x")?,
                y: o.strs("y")?,
                bounds: o.str("bounds")?,
            },
            other => return Err(format!("no ordered match `{other}`")),
        }))
    }

    fn arguments(&self) -> OrderedMatch<'_> {
        match self {
            ReadOrdered::AsOf {
                x,
                y,
                forward,
                exact,
                max_distance,
            } => OrderedMatch::AsOf {
                x,
                y,
                forward: *forward,
                exact: *exact,
                max_distance: *max_distance,
            },
            ReadOrdered::Overlap {
                point_in_y,
                x,
                y,
                bounds,
            } => OrderedMatch::Overlap {
                point_in_y: *point_in_y,
                x,
                y,
                bounds,
            },
        }
    }
}

/// `max_distance` in R8's JSON form: `null` for none, a plain number a
/// double, `{"$integer": n}` an integer, and `{"value", "unit"}` a duration.
fn distance(v: &Value) -> Result<Option<Distance<'_>>, String> {
    let integer = v
        .get("$integer")
        .and_then(Value::as_i64)
        .and_then(|n| i32::try_from(n).ok());
    Ok(match v {
        Value::Null => None,
        Value::Number(n) => Some(Distance::Double(
            n.as_f64().ok_or_else(|| format!("{v} is no double"))?,
        )),
        _ if integer.is_some() => integer.map(Distance::Integer),
        _ => {
            let d = Input(v);
            Some(Distance::Duration {
                value: d
                    .member("value")?
                    .as_f64()
                    .ok_or_else(|| format!("{v} has no number `value`"))?,
                unit: d.str("unit")?,
            })
        }
    })
}

/// The members of one case's `input`, each required.
struct Input<'a>(&'a Value);

impl<'a> Input<'a> {
    fn member(&self, key: &str) -> Result<&'a Value, String> {
        self.0
            .get(key)
            .ok_or_else(|| format!("the input lacks `{key}`"))
    }

    fn str(&self, key: &str) -> Result<&'a str, String> {
        self.member(key)?
            .as_str()
            .ok_or_else(|| format!("`{key}` is no string"))
    }

    fn optional_str(&self, key: &str) -> Result<Option<&'a str>, String> {
        match self.member(key)? {
            Value::Null => Ok(None),
            v => v
                .as_str()
                .map(Some)
                .ok_or_else(|| format!("`{key}` is no string")),
        }
    }

    fn flag(&self, key: &str) -> Result<bool, String> {
        self.member(key)?
            .as_bool()
            .ok_or_else(|| format!("`{key}` is no flag"))
    }

    fn name(&self, key: &str) -> Result<QualifiedName, String> {
        qualified(self.member(key)?)
    }

    fn strs(&self, key: &str) -> Result<Vec<&'a str>, String> {
        strings(self.member(key)?).ok_or_else(|| format!("`{key}` is no array of strings"))
    }

    fn optional_strs(&self, key: &str) -> Result<Option<Vec<&'a str>>, String> {
        match self.member(key)? {
            Value::Null => Ok(None),
            v => strings(v)
                .map(Some)
                .ok_or_else(|| format!("`{key}` is no array of strings")),
        }
    }

    fn array(&self, key: &str) -> Result<&'a Vec<Value>, String> {
        self.member(key)?
            .as_array()
            .ok_or_else(|| format!("`{key}` is no array"))
    }

    fn functions(&self) -> Result<Vec<QualifiedName>, String> {
        self.array("functions")?.iter().map(qualified).collect()
    }
}

fn strings(v: &Value) -> Option<Vec<&str>> {
    v.as_array()?.iter().map(Value::as_str).collect()
}

fn qualified(v: &Value) -> Result<QualifiedName, String> {
    v.as_str()
        .and_then(|s| QualifiedName::parse(s).ok())
        .ok_or_else(|| format!("{v} is no qualified name"))
}

fn expression(v: &Value) -> Result<Logic, String> {
    Logic::from_value(v).map_err(|e| format!("the expression {v} does not read: {e:?}"))
}

fn column_type(v: &Value) -> Result<Option<FieldType>, String> {
    match v {
        Value::Null => Ok(None),
        t => serde_json::from_value(t.clone())
            .map(Some)
            .map_err(|m| format!("the type {t} does not read: {m}")),
    }
}

impl<'a> Read<'a> {
    fn of(v: &'a Value) -> Result<Read<'a>, String> {
        let input = Input(v);
        let owned = |key: &str| -> Result<Vec<String>, String> {
            Ok(input.strs(key)?.into_iter().map(str::to_string).collect())
        };
        Ok(match input.str("kind")? {
            "list" => Read::List(input.name("typed")?),
            "table" => Read::Table {
                table: input.name("table")?,
                by: input.strs("by")?,
                summary: input.flag("summary")?,
                expressions: input
                    .array("expressions")?
                    .iter()
                    .map(|e| {
                        let e = Input(e);
                        Ok((e.str("column")?, expression(e.member("expr")?)?))
                    })
                    .collect::<Result<_, String>>()?,
                functions: input.functions()?,
            },
            "join" => Read::Join {
                x: input.name("x")?,
                y: input.name("y")?,
                by: owned("by")?,
                by_y: owned("by_y")?,
                how: input.str("how")?,
                relationship: input.str("relationship")?,
                must_match: input.str("must_match")?,
                suffix_y: input.optional_str("suffix_y")?,
                ordered: ReadOrdered::of(input.member("ordered")?)?,
            },
            "pivot" => Read::Pivot {
                x: input.name("x")?,
                names_from: input.str("names_from")?,
                values_from: input.optional_strs("values_from")?,
                aggregates: match input.member("aggregates")? {
                    Value::Null => None,
                    _ => Some(
                        input
                            .array("aggregates")?
                            .iter()
                            .map(|e| {
                                let e = Input(e);
                                Ok((
                                    e.str("name")?,
                                    expression(e.member("expr")?)?,
                                    column_type(e.member("type")?)?,
                                ))
                            })
                            .collect::<Result<_, String>>()?,
                    ),
                },
                by: input.optional_strs("by")?,
                separator: input.str("separator")?,
                functions: input.functions()?,
            },
            "unpivot" => Read::Unpivot {
                x: input.name("x")?,
                groups: input
                    .array("groups")?
                    .iter()
                    .map(|g| {
                        let g = Input(g);
                        Ok((g.optional_str("name")?, g.strs("columns")?))
                    })
                    .collect::<Result<_, String>>()?,
                names_to: input.str("names_to")?,
                values_to: input.optional_str("values_to")?,
                labels: input.optional_strs("labels")?,
                drop_missing: input.flag("drop_missing")?,
                row_order: input.str("row_order")?,
            },
            other => return Err(format!("no kind of call `{other}`")),
        })
    }

    fn arguments(&self) -> Arguments<'_> {
        match self {
            Read::List(typed) => Arguments::List { typed },
            Read::Table {
                table,
                by,
                summary,
                expressions,
                functions,
            } => Arguments::Table {
                table,
                by,
                summary: *summary,
                expressions: expressions.iter().map(|(c, e)| (*c, e)).collect(),
                functions,
            },
            Read::Join {
                x,
                y,
                by,
                by_y,
                how,
                relationship,
                must_match,
                suffix_y,
                ordered,
            } => Arguments::Join {
                x,
                y,
                by,
                by_y,
                how,
                relationship,
                must_match,
                suffix_y: *suffix_y,
                ordered: ordered.as_ref().map(ReadOrdered::arguments),
            },
            Read::Pivot {
                x,
                names_from,
                values_from,
                aggregates,
                by,
                separator,
                functions,
            } => Arguments::Pivot {
                x,
                names_from,
                values_from: values_from.as_deref(),
                aggregates: aggregates
                    .as_ref()
                    .map(|a| a.iter().map(|(n, e, t)| (*n, e, t.as_ref())).collect()),
                by: by.as_deref(),
                separator,
                functions,
            },
            Read::Unpivot {
                x,
                groups,
                names_to,
                values_to,
                labels,
                drop_missing,
                row_order,
            } => Arguments::Unpivot {
                x,
                groups: groups.iter().map(|(n, c)| (*n, c.as_slice())).collect(),
                names_to,
                values_to: *values_to,
                labels: labels.as_deref(),
                drop_missing: *drop_missing,
                row_order,
            },
        }
    }
}
