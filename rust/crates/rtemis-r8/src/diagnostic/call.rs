//! Call documents in a suggestion, and the writer of their text in a host's
//! syntax.
//!
//! A call document is the form that `r8call_to_json()` writes, `{"$function":
//! "ns::f", "arguments": {...}}`, the arguments by parameter name in their
//! order. Inside a suggestion, an argument's value is the JSON form of a value
//! or one of these objects:
//!
//! - `{"$function": ..., "arguments": {...}}`, a call, whose result is the value;
//! - `{"$ref": "x"}`, the value of the argument `x` of the failed call;
//! - `{"$hole": "value"}`, a value for the caller to fill, described in words;
//! - `{"$type": "ns::T"}`, the type object of a declared type;
//! - in a call, `"$splice": v` in place of `"arguments"`: the elements of the
//!   list `v` as the arguments.
//!
//! A member named `...` of an object stands for further members that the
//! document does not write.
//!
//! A function of R8 is named in the namespace `R8` by its name in the shell,
//! such as `R8::to_raven`, `R8::double`, and `R8::Raven`; each host writes its
//! own spelling of it. The argument `x`, or `type` in a call without `x`, the
//! subject of R8's functions and of its type constructors, is written first and
//! by position, and every other argument by name in its order, so that a
//! document in the canonical form of RFC 8785, whose members are sorted, reads
//! as the same call.
//!
//! spec: R8/class-system#declaring-types-in-r

/// The JSON values of a call document, for a host's [`Writer`].
pub use serde_json::{Map, Number, Value};

/// A call of the function `function` with `arguments`, by name, in their
/// order.
pub fn call(function: &str, arguments: &[(&str, Value)]) -> Value {
    let mut args = Map::new();
    for (k, v) in arguments {
        args.insert((*k).to_string(), v.clone());
    }
    serde_json::json!({"$function": function, "arguments": args})
}

/// The value of the argument `name` of the failed call.
pub fn reference(name: &str) -> Value {
    serde_json::json!({"$ref": name})
}

/// A value for the caller to fill, described by `what`.
pub fn hole(what: &str) -> Value {
    serde_json::json!({"$hole": what})
}

/// The type object of the declared type `qualified`.
pub fn type_object(qualified: &str) -> Value {
    serde_json::json!({"$type": qualified})
}

/// A call of `function` whose arguments are the elements of `list`.
pub fn splice(function: &str, list: Value) -> Value {
    serde_json::json!({"$function": function, "$splice": list})
}

/// Whether `v` is written as one element of a host's vector: a string, a
/// number, a logical value, null, or a hole.
pub fn is_scalar(v: &Value) -> bool {
    match v {
        Value::Object(m) => m.contains_key("$hole"),
        Value::Array(_) => false,
        _ => true,
    }
}

/// The name of a function without its namespace.
pub fn short_name(qualified: &str) -> &str {
    qualified.rsplit("::").next().unwrap_or(qualified)
}

/// How a host writes the parts of a call document; [`Writer::write`] writes a
/// whole document from them.
pub trait Writer {
    /// The name of the function `qualified`, as the host calls it.
    fn function(&self, qualified: &str) -> String;
    /// A name of the call: an argument's name or the name of a value.
    fn symbol(&self, name: &str) -> String;
    /// A string literal.
    fn string(&self, s: &str) -> String;
    /// A number literal.
    fn number(&self, n: &Number) -> String {
        n.as_f64()
            .map_or_else(|| n.to_string(), crate::emit::number_text)
    }
    /// A logical literal.
    fn boolean(&self, b: bool) -> String;
    /// The null literal.
    fn null(&self) -> String;
    /// A hole for the caller to fill, described by `what`.
    fn hole(&self, what: &str) -> String;
    /// The type object of the declared type `qualified`.
    fn type_object(&self, qualified: &str) -> String {
        short_name(qualified).to_string()
    }
    /// A vector or a list of `items`.
    fn array(&self, items: &[Value]) -> String;
    /// A record of `members`; a member named `...` stands for the members
    /// not written.
    fn record(&self, members: &Map<String, Value>) -> String;
    /// A call of `function`, already written, with the elements of the list
    /// `list`, already written, as its arguments.
    fn splice(&self, function: &str, list: &str) -> String;

    /// The text of `doc`: a call, or a value of one.
    fn write(&self, doc: &Value) -> String {
        match doc {
            Value::Null => self.null(),
            Value::Bool(b) => self.boolean(*b),
            Value::Number(n) => self.number(n),
            Value::String(s) => self.string(s),
            Value::Array(items) => self.array(items),
            Value::Object(m) => {
                if let Some(f) = m.get("$function").and_then(Value::as_str) {
                    let name = self.function(f);
                    if let Some(list) = m.get("$splice") {
                        return self.splice(&name, &self.write(list));
                    }
                    let args: Vec<(&String, &Value)> = m
                        .get("arguments")
                        .and_then(Value::as_object)
                        .into_iter()
                        .flatten()
                        .collect();
                    let subject = ["x", "type"]
                        .into_iter()
                        .find(|s| args.iter().any(|(k, _)| k.as_str() == *s));
                    let mut written: Vec<String> = Vec::new();
                    if let Some((_, v)) = args.iter().find(|(k, _)| Some(k.as_str()) == subject) {
                        written.push(self.write(v));
                    }
                    for (k, v) in &args {
                        if Some(k.as_str()) != subject {
                            written.push(format!("{} = {}", self.symbol(k), self.write(v)));
                        }
                    }
                    return format!("{name}({})", written.join(", "));
                }
                if let Some(r) = m.get("$ref").and_then(Value::as_str) {
                    return self.symbol(r);
                }
                if let Some(h) = m.get("$hole") {
                    return self.hole(h.as_str().unwrap_or_default());
                }
                if let Some(t) = m.get("$type").and_then(Value::as_str) {
                    return self.type_object(t);
                }
                self.record(m)
            }
        }
    }
}

/// Whether `n` is an identifier of the neutral syntax: a letter or an
/// underscore, then letters, digits, and underscores.
fn identifier(n: &str) -> bool {
    let mut c = n.chars();
    c.next()
        .is_some_and(|f| f.is_ascii_alphabetic() || f == '_')
        && c.all(|ch| ch.is_ascii_alphanumeric() || ch == '_')
}

/// The neutral syntax of calls, the shell's typed calls: `to_raven(x, types =
/// {ratio: double(infinite = true, nan = true)})`. Literals are JSON, a record
/// is `{name: value}`, a hole is `?`, and a spliced list is `f(...x)`.
impl Writer for crate::problem::Neutral {
    fn function(&self, qualified: &str) -> String {
        short_name(qualified).to_string()
    }
    fn symbol(&self, name: &str) -> String {
        if identifier(name) {
            name.to_string()
        } else {
            format!("`{}`", name.replace('`', "\\`"))
        }
    }
    fn string(&self, s: &str) -> String {
        Value::String(s.to_string()).to_string()
    }
    fn boolean(&self, b: bool) -> String {
        b.to_string()
    }
    fn null(&self) -> String {
        "null".to_string()
    }
    fn hole(&self, _what: &str) -> String {
        "?".to_string()
    }
    fn array(&self, items: &[Value]) -> String {
        let items: Vec<String> = items.iter().map(|v| self.write(v)).collect();
        format!("[{}]", items.join(", "))
    }
    fn record(&self, members: &Map<String, Value>) -> String {
        let items: Vec<String> = members
            .iter()
            .map(|(k, v)| {
                if k == "..." {
                    "...".to_string()
                } else if identifier(k) {
                    format!("{k}: {}", self.write(v))
                } else {
                    format!("{}: {}", self.string(k), self.write(v))
                }
            })
            .collect();
        format!("{{{}}}", items.join(", "))
    }
    fn splice(&self, function: &str, list: &str) -> String {
        format!("{function}(...{list})")
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::problem::{Neutral, Syntax};
    use serde_json::json;

    #[test]
    fn writes_the_shells_typed_calls() {
        let doc = call(
            "R8::to_raven",
            &[
                ("x", reference("x")),
                (
                    "types",
                    json!({"ratio": call("R8::double", &[("infinite", json!(true)), ("nan", json!(true))])}),
                ),
            ],
        );
        assert_eq!(
            Neutral.call(&doc),
            "to_raven(x, types = {ratio: double(infinite = true, nan = true)})"
        );
        assert_eq!(
            Neutral.call(&json!({"Sepal.Length": [1, 2.5], "...": true})),
            "{\"Sepal.Length\": [1, 2.5], ...}"
        );
        assert_eq!(
            Neutral.call(&call("R8::option", &[("type", call("R8::double", &[]))])),
            "option(double())"
        );
        assert_eq!(
            Neutral.call(&splice("R8::Raven", reference("x"))),
            "Raven(...x)"
        );
        assert_eq!(
            Neutral.call(&call(
                "R8::convert",
                &[("x", reference("x")), ("type", type_object("demo::Vitals"))]
            )),
            "convert(x, type = Vitals)"
        );
        assert_eq!(Neutral.call(&json!({"a": hole("value")})), "{a: ?}");
    }
}
