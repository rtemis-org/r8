//! The typed IR of a node of a value's tree ([`crate::access::Node`]): a
//! deserializer over the node's own reads, so that the column types and the
//! rules that a table document lists are read from any host's tree with no
//! intermediate `serde_json::Value`.
//! spec: R8/class-system#table-metadata

use serde::de::value::{BorrowedStrDeserializer, Error, MapDeserializer, SeqDeserializer};
use serde::de::{self, Deserializer, IntoDeserializer, Unexpected, Visitor};

use crate::access::Node;

/// `node -> T`: the value of type `T` that the node `n` holds in the form of
/// the IR, such as a [`crate::ir::FieldType`] or a [`crate::ir::RuleDef`].
/// The node is a document: every number without a declared type reads in
/// R8's JSON form ([`crate::semi_structured::in_json_form`]), inside a host's
/// deserialization as well.
pub(crate) fn from_node<'de, T: serde::Deserialize<'de>, N: Node<'de>>(n: N) -> Result<T, Error> {
    crate::semi_structured::in_json_form(|| T::deserialize(NodeDeserializer(n)))
}

/// A deserializer that reads the node `N`: a number is the integer it holds
/// where the node holds one ([`Node::as_u64`], [`Node::as_i64`]), otherwise
/// a finite double; a struct is an object, and an identifier, such as the
/// `kind` that tags a type, is a string.
struct NodeDeserializer<N>(N);

impl<'de, N: Node<'de>> IntoDeserializer<'de, Error> for NodeDeserializer<N> {
    type Deserializer = Self;

    fn into_deserializer(self) -> Self {
        self
    }
}

/// The refusal of a node of the kind `kind` where `expected` is read.
fn refused(kind: &'static str, expected: &dyn de::Expected) -> Error {
    de::Error::invalid_type(Unexpected::Other(kind), expected)
}

impl<'de, N: Node<'de>> NodeDeserializer<N> {
    /// The members of the object node `n`, in order, each read whole.
    fn members<V: Visitor<'de>>(n: N, visitor: V) -> Result<V::Value, Error> {
        let entries = n.entries().unwrap_or_default();
        let mut members = MapDeserializer::new(
            entries
                .into_iter()
                .map(|(k, v)| (BorrowedStrDeserializer::new(k), Self(v))),
        );
        let v = visitor.visit_map(&mut members)?;
        members.end()?;
        Ok(v)
    }
}

impl<'de, N: Node<'de>> Deserializer<'de> for NodeDeserializer<N> {
    type Error = Error;

    /// A document of the IR writes an integer constant of a rule as
    /// `{"$integer": n}` and a whole double as a plain number, the form that
    /// `Logic` reads where the deserializer is human-readable.
    fn is_human_readable(&self) -> bool {
        true
    }

    fn deserialize_any<V: Visitor<'de>>(self, visitor: V) -> Result<V::Value, Error> {
        let n = self.0;
        if n.is_null() {
            return visitor.visit_unit();
        }
        if let Some(b) = n.as_bool() {
            return visitor.visit_bool(b);
        }
        if let Some(u) = n.as_u64() {
            return visitor.visit_u64(u);
        }
        if let Some(i) = n.as_i64() {
            return visitor.visit_i64(i);
        }
        if let Some(x) = n.number() {
            return if x.is_finite() {
                visitor.visit_f64(x)
            } else {
                Err(de::Error::custom("a declaration holds finite numbers only"))
            };
        }
        if let Some(s) = n.as_str() {
            return visitor.visit_borrowed_str(s);
        }
        if let Some(len) = n.array_len() {
            let mut items = SeqDeserializer::new((0..len).filter_map(|i| n.item(i)).map(Self));
            let v = visitor.visit_seq(&mut items)?;
            items.end()?;
            return Ok(v);
        }
        if n.object_len().is_some() {
            return Self::members(n, visitor);
        }
        Err(refused(n.kind(), &visitor))
    }

    fn deserialize_option<V: Visitor<'de>>(self, visitor: V) -> Result<V::Value, Error> {
        if self.0.is_null() {
            visitor.visit_none()
        } else {
            visitor.visit_some(self)
        }
    }

    fn deserialize_newtype_struct<V: Visitor<'de>>(
        self,
        _name: &'static str,
        visitor: V,
    ) -> Result<V::Value, Error> {
        visitor.visit_newtype_struct(self)
    }

    /// A struct is an object: a sequence of its members by position, which
    /// serde's derived visitors would read, is refused.
    fn deserialize_struct<V: Visitor<'de>>(
        self,
        _name: &'static str,
        _fields: &'static [&'static str],
        visitor: V,
    ) -> Result<V::Value, Error> {
        if self.0.object_len().is_some() {
            Self::members(self.0, visitor)
        } else {
            Err(refused(self.0.kind(), &visitor))
        }
    }

    /// An identifier is a string: an integer, which serde's derived visitors
    /// would read as the position of a variant or a field, is refused.
    fn deserialize_identifier<V: Visitor<'de>>(self, visitor: V) -> Result<V::Value, Error> {
        match self.0.as_str() {
            Some(s) => visitor.visit_borrowed_str(s),
            None => Err(refused(self.0.kind(), &visitor)),
        }
    }

    /// An enum of the IR that no member tags is a unit variant, written as
    /// its name.
    fn deserialize_enum<V: Visitor<'de>>(
        self,
        _name: &'static str,
        _variants: &'static [&'static str],
        visitor: V,
    ) -> Result<V::Value, Error> {
        match self.0.as_str() {
            Some(s) => visitor.visit_enum(s.into_deserializer()),
            None => Err(refused(self.0.kind(), &"the name of a variant")),
        }
    }

    serde::forward_to_deserialize_any! {
        bool i8 i16 i32 i64 i128 u8 u16 u32 u64 u128 f32 f64 char str string
        bytes byte_buf unit unit_struct seq tuple tuple_struct map ignored_any
    }
}

#[cfg(test)]
mod tests {
    use super::from_node;
    use crate::ir::{FieldType, Number, RuleDef};
    use crate::tree::{Tree, TreeRef};
    use serde_json::json;

    /// Column types and rules read from a node equal those that serde_json
    /// reads from the same document, over a `Value` and over the core's tree.
    #[test]
    fn a_node_reads_the_typed_ir_as_its_document_states_it() {
        let types = [
            json!({"kind": "double", "min": 0, "max": 1.5, "values": [0, 1.5]}),
            json!({"kind": "integer", "min": -3}),
            json!({"kind": "factor", "levels": ["a", "b"], "ordered": true}),
            json!({"kind": "option", "inner": {"kind": "character"}}),
            json!({"kind": "posixct", "zone": "UTC"}),
        ];
        for t in types {
            let expected: FieldType = serde_json::from_value(t.clone()).expect("a type");
            assert_eq!(
                from_node::<FieldType, _>(&t).expect("a type"),
                expected,
                "{t}"
            );
            let tree = crate::ir::json::test_support::tree(&t);
            let read: FieldType = from_node(TreeRef::new(&tree)).expect("a type");
            assert_eq!(read, expected, "{t}");
        }
        let rule = json!({"id": "r", "invariant": {"<": [{"val": ["a"]}, {"$integer": 10}]},
            "when": {"==": [{"val": ["k"]}, "x"]}, "description": "A bound."});
        let expected: RuleDef = serde_json::from_value(rule.clone()).expect("a rule");
        assert_eq!(from_node::<RuleDef, _>(&rule).expect("a rule"), expected);
        let tree = crate::ir::json::test_support::tree(&rule);
        let read: RuleDef = from_node(TreeRef::new(&tree)).expect("a rule");
        assert_eq!(read, expected);
    }

    /// A tag is a string: a number that serde's derived visitors would read
    /// as the position of a variant is refused, and so is an unknown tag.
    #[test]
    fn a_tag_that_is_no_string_is_refused() {
        for t in [json!({"kind": 0}), json!({"kind": "quaternion"})] {
            let e = from_node::<FieldType, _>(&t).expect_err("a refusal");
            assert!(!e.to_string().is_empty(), "{t}");
        }
    }

    /// A rule is an object: a sequence of its members by position is refused,
    /// with an item after the last member as well, and so is a member that
    /// the rule does not declare.
    #[test]
    fn a_rule_reads_from_an_object_alone() {
        let invariant = json!({"<": [{"val": ["a"]}, 10]});
        for r in [
            json!([null, invariant, null, null, null]),
            json!([null, invariant, null, null, null, "discarded"]),
            json!({"invariant": invariant, "extra": 1}),
        ] {
            assert!(from_node::<RuleDef, _>(&r).is_err(), "{r}");
        }
    }

    /// A number that is not finite is refused in the core's words, in a
    /// listed double's values, in a bound, and in a rule's constant.
    #[test]
    fn a_number_that_is_not_finite_is_refused() {
        let kind = || (Box::from("kind"), Tree::Str("double".into()));
        let cases = [
            Tree::Object(
                [
                    kind(),
                    ("values".into(), Tree::Doubles([1.0, f64::NAN].into())),
                ]
                .into(),
            ),
            Tree::Object(
                [
                    kind(),
                    ("max".into(), Tree::Num(Number::of_f64(f64::INFINITY))),
                ]
                .into(),
            ),
        ];
        for t in &cases {
            let e = from_node::<FieldType, _>(TreeRef::new(t)).expect_err("a refusal");
            assert_eq!(e.to_string(), "a declaration holds finite numbers only");
        }
        let finite =
            Tree::Object([kind(), ("values".into(), Tree::Doubles([1.0, 2.5].into()))].into());
        assert!(from_node::<FieldType, _>(TreeRef::new(&finite)).is_ok());
        let rule = Tree::Object(
            [(
                "invariant".into(),
                Tree::Object(
                    [(
                        "<".into(),
                        Tree::Array(
                            [
                                crate::ir::json::test_support::tree(&json!({"val": ["a"]})),
                                Tree::Num(Number::of_f64(f64::NAN)),
                            ]
                            .into(),
                        ),
                    )]
                    .into(),
                ),
            )]
            .into(),
        );
        let e = from_node::<RuleDef, _>(TreeRef::new(&rule)).expect_err("a refusal");
        assert!(e.to_string().contains("finite"), "{e}");
    }
}
