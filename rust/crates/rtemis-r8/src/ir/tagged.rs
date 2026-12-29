//! The forms of the IR read from objects alone, and the tag of an
//! internally tagged form read as a string alone.
//!
//! serde reads the members of an internally tagged enum, such as a type's
//! form, which `kind` tags, into a buffer, and reads a tag from that buffer
//! as an identifier, which also takes an integer as the position of a
//! variant: `{"kind": "option", "inner": {"kind": 0}}` would read as an
//! option of the first variant. [`TagIsText`] is the deserializer that each
//! such form reads through: an object alone, its tag's value as a string.
//! It reads the members of the form's own object alone, so that a nested
//! form is checked by its own read and a free-form value, such as a
//! column's default, is read as given. serde's derived visitor of a struct
//! also reads a sequence of its members by position, so that `["a",
//! {"kind": "double"}, ""]` would read as a field; [`MapOnly`] is the
//! deserializer that each struct form reads through: an object alone.

use std::cell::Cell;
use std::fmt;

use serde::de::value::{BorrowedStrDeserializer, StringDeserializer};
use serde::de::{self, DeserializeSeed, Deserializer, MapAccess, Visitor};

/// The deserializer `de` of an internally tagged form whose tag is the
/// member `tag`: the form is an object, and the tag's value a string.
pub(crate) struct TagIsText<'f, D> {
    de: D,
    tag: &'static str,
    flag: Option<Flag<'f>>,
}

/// A logical member of a tagged form that its derive does not name: its name, and the place
/// that takes its value.
#[derive(Clone, Copy)]
struct Flag<'f> {
    name: &'static str,
    value: &'f Cell<Option<bool>>,
}

impl<'f, D> TagIsText<'f, D> {
    /// The deserializer `de` of a form tagged by its member `tag`.
    pub(crate) fn new(de: D, tag: &'static str) -> Self {
        TagIsText {
            de,
            tag,
            flag: None,
        }
    }

    /// The deserializer `de` of a form tagged by its member `tag`, which gives `value` the
    /// logical of the form's own member `name`, and the derive the other members.
    pub(crate) fn with_flag(
        de: D,
        tag: &'static str,
        name: &'static str,
        value: &'f Cell<Option<bool>>,
    ) -> Self {
        let flag = Some(Flag { name, value });
        TagIsText { de, tag, flag }
    }
}

impl<'de, D: Deserializer<'de>> Deserializer<'de> for TagIsText<'_, D> {
    type Error = D::Error;

    fn is_human_readable(&self) -> bool {
        self.de.is_human_readable()
    }

    fn deserialize_any<V: Visitor<'de>>(self, visitor: V) -> Result<V::Value, D::Error> {
        let (tag, flag) = (Some(self.tag), self.flag);
        self.de.deserialize_any(Object { visitor, tag, flag })
    }

    serde::forward_to_deserialize_any! {
        bool i8 i16 i32 i64 i128 u8 u16 u32 u64 u128 f32 f64 char str string
        bytes byte_buf option unit unit_struct newtype_struct seq tuple
        tuple_struct map struct enum identifier ignored_any
    }
}

/// The deserializer of a struct form: the form is an object, whose members
/// the derive reads as given.
pub(crate) struct MapOnly<D>(pub(crate) D);

impl<'de, D: Deserializer<'de>> Deserializer<'de> for MapOnly<D> {
    type Error = D::Error;

    fn is_human_readable(&self) -> bool {
        self.0.is_human_readable()
    }

    fn deserialize_any<V: Visitor<'de>>(self, visitor: V) -> Result<V::Value, D::Error> {
        self.0.deserialize_any(Object::of_struct(visitor))
    }

    fn deserialize_struct<V: Visitor<'de>>(
        self,
        name: &'static str,
        fields: &'static [&'static str],
        visitor: V,
    ) -> Result<V::Value, D::Error> {
        self.0
            .deserialize_struct(name, fields, Object::of_struct(visitor))
    }

    serde::forward_to_deserialize_any! {
        bool i8 i16 i32 i64 i128 u8 u16 u32 u64 u128 f32 f64 char str string
        bytes byte_buf option unit unit_struct newtype_struct seq tuple
        tuple_struct map enum identifier ignored_any
    }
}

/// The visitor of a form: an object, whose members the form reads, through
/// [`Members`] where the form is tagged by its member `tag`; any other value,
/// a sequence of the members included, is refused.
struct Object<'f, V> {
    visitor: V,
    tag: Option<&'static str>,
    flag: Option<Flag<'f>>,
}

impl<V> Object<'_, V> {
    /// The visitor of a struct form, which has no tag.
    fn of_struct(visitor: V) -> Self {
        Object {
            visitor,
            tag: None,
            flag: None,
        }
    }
}

impl<'de, V: Visitor<'de>> Visitor<'de> for Object<'_, V> {
    type Value = V::Value;

    fn expecting(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        self.visitor.expecting(f)
    }

    fn visit_map<A: MapAccess<'de>>(self, map: A) -> Result<V::Value, A::Error> {
        match self.tag {
            None => self.visitor.visit_map(map),
            Some(tag) => self.visitor.visit_map(Members {
                map,
                tag,
                flag: self.flag,
                at_tag: false,
            }),
        }
    }
}

/// The members of a form's object, each name read as text, and the value of
/// the tag read as a string.
struct Members<'f, A> {
    map: A,
    tag: &'static str,
    flag: Option<Flag<'f>>,
    at_tag: bool,
}

impl<'de, A: MapAccess<'de>> MapAccess<'de> for Members<'_, A> {
    type Error = A::Error;

    fn next_key_seed<K: DeserializeSeed<'de>>(
        &mut self,
        seed: K,
    ) -> Result<Option<K::Value>, A::Error> {
        let name = loop {
            let Some(name) = self.map.next_key::<Text<'de>>()? else {
                return Ok(None);
            };
            let Some(flag) = self.flag.filter(|f| f.name == name.as_str()) else {
                break name;
            };
            if flag.value.replace(Some(self.map.next_value()?)).is_some() {
                return Err(de::Error::duplicate_field(flag.name));
            }
        };
        self.at_tag = name.as_str() == self.tag;
        name.read(seed).map(Some)
    }

    fn next_value_seed<T: DeserializeSeed<'de>>(&mut self, seed: T) -> Result<T::Value, A::Error> {
        if std::mem::take(&mut self.at_tag) {
            self.map.next_value::<Text<'de>>()?.read(seed)
        } else {
            self.map.next_value_seed(seed)
        }
    }

    fn size_hint(&self) -> Option<usize> {
        self.map.size_hint()
    }
}

/// A string: a member's name, or the value of a tag.
enum Text<'de> {
    Borrowed(&'de str),
    Owned(String),
}

impl<'de> Text<'de> {
    fn as_str(&self) -> &str {
        match self {
            Text::Borrowed(s) => s,
            Text::Owned(s) => s,
        }
    }

    /// The string as `seed` reads it.
    fn read<T: DeserializeSeed<'de>, E: de::Error>(self, seed: T) -> Result<T::Value, E> {
        match self {
            Text::Borrowed(s) => seed.deserialize(BorrowedStrDeserializer::new(s)),
            Text::Owned(s) => seed.deserialize(StringDeserializer::new(s)),
        }
    }
}

impl<'de> serde::Deserialize<'de> for Text<'de> {
    fn deserialize<D: Deserializer<'de>>(d: D) -> Result<Self, D::Error> {
        d.deserialize_str(TextVisitor)
    }
}

struct TextVisitor;

impl<'de> Visitor<'de> for TextVisitor {
    type Value = Text<'de>;

    fn expecting(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        f.write_str("a string")
    }

    fn visit_borrowed_str<E: de::Error>(self, s: &'de str) -> Result<Text<'de>, E> {
        Ok(Text::Borrowed(s))
    }

    fn visit_str<E: de::Error>(self, s: &str) -> Result<Text<'de>, E> {
        Ok(Text::Owned(s.to_owned()))
    }

    fn visit_string<E: de::Error>(self, s: String) -> Result<Text<'de>, E> {
        Ok(Text::Owned(s))
    }
}

/// The impls of `Serialize` and `Deserialize` of the internally tagged form
/// `$form`, tagged by its member `$tag`, whose derives carry
/// `#[serde(remote = "Self")]`: the serializer is the derive's, and the
/// deserializer the derive's through [`TagIsText`].
macro_rules! text_tagged {
    ($form:ty, $tag:literal) => {
        impl serde::Serialize for $form {
            fn serialize<S: serde::Serializer>(&self, s: S) -> Result<S::Ok, S::Error> {
                <$form>::serialize(self, s)
            }
        }

        impl<'de> serde::Deserialize<'de> for $form {
            fn deserialize<D: serde::Deserializer<'de>>(d: D) -> Result<Self, D::Error> {
                <$form>::deserialize($crate::ir::tagged::TagIsText::new(d, $tag))
            }
        }
    };
}

pub(crate) use text_tagged;

/// The impls of `Serialize` and `Deserialize` of the struct form `$form`,
/// whose derives carry `#[serde(remote = "Self")]`: the serializer is the
/// derive's, and the deserializer the derive's through [`MapOnly`].
macro_rules! map_only {
    ($($form:ty),+ $(,)?) => {$(
        impl serde::Serialize for $form {
            fn serialize<S: serde::Serializer>(&self, s: S) -> Result<S::Ok, S::Error> {
                <$form>::serialize(self, s)
            }
        }

        impl<'de> serde::Deserialize<'de> for $form {
            fn deserialize<D: serde::Deserializer<'de>>(d: D) -> Result<Self, D::Error> {
                <$form>::deserialize($crate::ir::tagged::MapOnly(d))
            }
        }
    )+};
}

pub(crate) use map_only;

#[cfg(test)]
mod tests {
    use crate::ir::json::forms::TypeForm;
    use crate::ir::{FieldType, IrDocument, TypeRef};
    use crate::node_de::from_node;
    use crate::rules::NoLookup;
    use crate::tree::TreeRef;
    use serde_json::{Value, json};

    /// A document of the namespace `ns` of the struct `ns::A`, whose field `a`
    /// is of the type `ty` and of the default `default`, and of `impls`.
    fn document(ty: &Value, default: Option<Value>, impls: Value) -> String {
        let mut field = json!({"name": "a", "type": ty, "description": ""});
        if let Some(d) = default {
            field["default"] = d;
        }
        let a = json!({"kind": "struct", "name": "A", "description": "", "version": 1,
            "fields": [field]});
        let t = json!({"name": "T", "description": "", "methods": [{"name": "m",
            "description": "", "params": [{"name": "x", "dispatch": true}]}]});
        json!({"$ir": 1, "namespace": "ns", "types": [a], "traits": [t], "impls": impls})
            .to_string()
    }

    fn read<T: serde::de::DeserializeOwned>(v: &Value) -> [bool; 2] {
        [
            serde_json::from_value::<T>(v.clone()).is_ok(),
            from_node::<T, _>(TreeRef::new(&crate::ir::json::test_support::tree(v))).is_ok(),
        ]
    }

    /// A field type, read through serde_json, through a host's node, and in a
    /// document: a tag that is no string is refused at every level, and so is
    /// a type written as a sequence.
    #[test]
    fn a_field_type_reads_its_tag_as_a_string_at_every_level() {
        let zero = json!({"kind": 0});
        let column = |ty: &Value| json!({"name": "c", "type": ty, "description": ""});
        let nest = |ty: &Value| {
            [
                ty.clone(),
                json!({"kind": "option", "inner": ty}),
                json!({"kind": "vec", "element": ty}),
                json!({"kind": "btree_map", "value": ty}),
                json!({"kind": "table", "columns": [column(ty)], "open": true}),
            ]
        };
        let none = json!([]);
        for ty in nest(&zero).iter().chain([&json!(["logical"])]) {
            let doc = document(ty, None, none.clone());
            assert_eq!(read::<FieldType>(ty), [false; 2], "{ty}");
            assert!(IrDocument::from_json(&doc, &NoLookup).is_err(), "{ty}");
        }
        for ty in nest(&json!({"kind": "double"})) {
            let doc = document(&ty, None, none.clone());
            assert_eq!(read::<FieldType>(&ty), [true; 2], "{ty}");
            IrDocument::from_json(&doc, &NoLookup).expect("a document");
        }
    }

    /// A type and an impl's type read their tags as strings, and a default
    /// that holds a member `kind` of a number is read as given.
    #[test]
    fn a_type_and_an_impls_type_read_their_tags_as_strings() {
        let free = json!({"kind": "semi_structured"});
        let doc = document(&free, Some(json!({"kind": 0})), json!([]));
        IrDocument::from_json(&doc, &NoLookup).expect("a default of a number `kind`");
        let ty: Value = serde_json::from_str::<Value>(&doc).unwrap()["types"][0].clone();
        assert_eq!(read::<TypeForm>(&ty), [true; 2]);
        let mut numbered = ty;
        numbered["kind"] = json!(0);
        assert_eq!(read::<TypeForm>(&numbered), [false; 2]);
        let impl_of = |target: Value| json!([{"trait": "ns::T", "target": target, "methods": []}]);
        let named = json!({"kind": "named", "name": "ns::A"});
        assert_eq!(read::<TypeRef>(&named), [true; 2]);
        IrDocument::from_json(&document(&free, None, impl_of(named)), &NoLookup).expect("an impl");
        let zero = json!({"kind": 0, "name": "ns::A"});
        assert_eq!(read::<TypeRef>(&zero), [false; 2]);
        assert!(IrDocument::from_json(&document(&free, None, impl_of(zero)), &NoLookup).is_err());
    }

    /// An enum's variant kind and a field's resolution read their tags as
    /// strings, through serde_json, a host's node, and a document.
    #[test]
    fn a_variants_kind_and_a_fields_policy_read_their_tags_as_strings() {
        use crate::ir::json::forms::VariantKindForm;
        use crate::ir::types::Resolve;
        for (kind, reads) in [(json!("unit"), true), (json!(0), false)] {
            assert_eq!(read::<VariantKindForm>(&json!({"kind": kind})), [reads; 2]);
            let variants = json!([{"name": "L", "kind": kind},
                {"name": "R", "kind": "struct", "fields": [{"name": "g", "type": {"kind": "double"}}]}]);
            let doc = json!({"$ir": 1, "namespace": "ns", "types": [{"kind": "enum", "name": "K",
                "version": 1, "variants": variants}]});
            let read = IrDocument::from_json(&doc.to_string(), &NoLookup);
            assert_eq!(read.is_ok(), reads, "{doc}");
        }
        for (policy, reads) in [(json!("context"), true), (json!(0), false)] {
            assert_eq!(read::<Resolve>(&json!({"policy": policy})), [reads; 2]);
            let ty = json!({"kind": "option", "inner": {"kind": "host_class", "host": "r",
                "class": "lm", "system": "s3"}});
            let doc = json!({"$ir": 1, "namespace": "ns", "types": [{"kind": "struct", "name": "T",
                "version": 1, "fields": [{"name": "model", "type": ty,
                "resolve": {"policy": policy}}]}]});
            let read = IrDocument::from_json(&doc.to_string(), &NoLookup);
            assert_eq!(read.is_ok(), reads, "{doc}");
        }
    }

    /// A struct form reads from an object alone: a sequence of its members in
    /// declaration order is refused through serde_json, a host's node, and a
    /// document, at the top level, as a struct's field, as a method's
    /// parameter, and as a column of a table type nested in a field.
    #[test]
    fn a_struct_form_reads_from_an_object_alone() {
        use crate::ir::ReadError;
        use crate::ir::json::forms::{ColumnForm, DocumentForm, FieldForm, ParamForm};
        let refused = |doc: &Value| {
            let read = IrDocument::from_json(&doc.to_string(), &NoLookup);
            assert!(matches!(read, Err(ReadError::Json(_))), "{doc}");
        };
        let double = json!({"kind": "double"});
        let free = json!({"kind": "semi_structured"});
        let doc: Value = serde_json::from_str(&document(&free, None, json!([]))).unwrap();
        assert_eq!(read::<DocumentForm>(&doc), [true; 2]);
        IrDocument::from_json(&doc.to_string(), &NoLookup).expect("a document");
        let listed = json!([1, "ns", doc["types"], doc["traits"]]);
        assert_eq!(read::<DocumentForm>(&listed), [false; 2]);
        refused(&listed);

        let field = json!({"name": "a", "type": double});
        assert_eq!(read::<FieldForm>(&field), [true; 2]);
        let listed = json!(["a", double, ""]);
        assert_eq!(read::<FieldForm>(&listed), [false; 2]);
        let mut fields = doc.clone();
        fields["types"][0]["fields"] = json!([listed]);
        refused(&fields);

        let param = json!({"name": "x", "dispatch": true});
        assert_eq!(read::<ParamForm>(&param), [true; 2]);
        let listed = json!(["x", true]);
        assert_eq!(read::<ParamForm>(&listed), [false; 2]);
        let mut params = doc.clone();
        params["traits"][0]["methods"][0]["params"] = json!([listed]);
        refused(&params);

        let column = json!({"name": "c", "type": double, "description": ""});
        assert_eq!(read::<ColumnForm>(&column), [true; 2]);
        let listed = json!(["c", double, null, ""]);
        assert_eq!(read::<ColumnForm>(&listed), [false; 2]);
        for (c, reads) in [(column, true), (listed, false)] {
            let table = json!({"kind": "table", "columns": [c], "open": true});
            let doc: Value = serde_json::from_str(&document(&table, None, json!([]))).unwrap();
            assert_eq!(read::<FieldType>(&table), [reads; 2], "{table}");
            match reads {
                true => drop(IrDocument::from_json(&doc.to_string(), &NoLookup).expect("a table")),
                false => refused(&doc),
            }
        }
    }
}
