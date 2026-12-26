//! The JSON document of a value or a table, and the value that a document holds.

use super::{Cell, OwnedValue, Refused, Within};
use crate::access::JsonOf;
use crate::canonical::{ReadOptions, document_unless_sensitive, read_tree_with};
use crate::emit::Sensitive;
use crate::identity::value_declaration_hash;
use crate::name::QualifiedName;
use crate::table::owned::{OwnedView, Table};
use crate::tree::TreeRef;
use crate::validate::RuleCache;

/// What a document holds beside the plain content of a value.
#[derive(Debug, Clone, Copy, Default)]
pub struct JsonContent {
    /// The declarations of the value's types, as IR documents.
    pub declarations: bool,
    /// The content of the sensitive fields, which are otherwise refused.
    pub sensitive: bool,
}

impl OwnedValue {
    /// `(value, content) -> document`: the JSON document of the value, which
    /// [`Cell::from_document()`] and every host read, or the sensitive content for which
    /// it is refused ([`document_unless_sensitive()`]).
    pub fn to_document(&self, holds: JsonContent) -> Result<String, Sensitive> {
        let (view, docs) = (OwnedView::of_value(self), &self.definitions());
        let hash = |q: &QualifiedName| value_declaration_hash(q, docs);
        let holds = (holds.declarations, holds.sensitive);
        document_unless_sensitive(view, self.value_type().name(), docs, holds, &hash)
    }
}

impl Table {
    /// `(table, content) -> document`: the JSON document of the table, as
    /// [`OwnedValue::to_document()`] writes that of a value. A table with a sensitive
    /// column is refused.
    pub fn to_document(&self, holds: JsonContent) -> Result<String, Sensitive> {
        let (view, ty) = (OwnedView::new(self), self.table_type());
        let hash = |q: &QualifiedName| value_declaration_hash(q, ty);
        let holds = (holds.declarations, holds.sensitive);
        document_unless_sensitive(view, ty.name(), ty, holds, &hash)
    }
}

impl Cell {
    /// `(document, type, any, declarations) -> value`: the value or the table of the type
    /// `name` that the JSON document `text` holds, checked whole under the definitions of
    /// `within`. A field that the document leaves out takes its default.
    ///
    /// A document that records other declarations than those of `within` is refused unless
    /// it holds them and its fields mean the same, or `any` is true. The refusals are the
    /// problems of the document and of the value, and the memory of its columns.
    pub fn from_document(
        text: &str,
        name: &QualifiedName,
        any: bool,
        within: &Within<'_>,
    ) -> Result<Cell, Refused> {
        let hash = |q: &QualifiedName| value_declaration_hash(q, within);
        let options = ReadOptions {
            any_declaration: any,
            hash: &hash,
        };
        let read = read_tree_with(text, name, within, &mut RuleCache::new(), options);
        let tree = read.map_err(Refused::Invalid)?;
        Cell::of_named(JsonOf::of(TreeRef::new(&tree)), name, within)
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::access::Json;
    use crate::hash::{HashOptions, content_hash};
    use crate::ir::IrDocument;
    use crate::rules::NoLookup;

    const TYPES: &str = r#"{"$ir": 1, "namespace": "t", "types": [
        {"kind": "struct", "name": "Key", "description": "", "version": 1, "fields": [
            {"name": "text", "type": {"kind": "option", "inner": {"kind": "character"}},
             "sensitive": true, "description": ""}]},
        {"kind": "enum", "name": "Access", "description": "", "tag": "type", "version": 1,
         "variants": [
            {"name": "Open", "description": "", "kind": "unit"},
            {"name": "Token", "description": "", "kind": "struct", "fields": [
                {"name": "code", "type": {"kind": "integer"}, "sensitive": true,
                 "description": ""}]}]},
        {"kind": "table", "name": "Visits", "description": "", "version": 1, "columns": [
            {"name": "mrn", "type": {"kind": "character"}, "sensitive": true,
             "description": ""}]},
        {"kind": "struct", "name": "Site", "description": "", "version": 1, "fields": [
            {"name": "keys", "type": {"kind": "index_map",
                "value": {"kind": "named", "name": "t::Key"}}, "description": ""},
            {"name": "access", "type": {"kind": "named", "name": "t::Access"},
             "description": ""},
            {"name": "visits", "type": {"kind": "option",
                "inner": {"kind": "named", "name": "t::Visits"}}, "description": ""}]}]}"#;

    /// What withholds `value` of `t::Site`, with the content of its sensitive fields
    /// allowed or not.
    fn withheld(value: &serde_json::Value, sensitive: bool) -> Option<Sensitive> {
        let docs = IrDocument::from_json(TYPES, &NoLookup).unwrap();
        let name = QualifiedName::parse("t::Site").unwrap();
        let problems = crate::validate::validate(value, &name, &docs);
        assert!(problems.is_empty(), "{problems:?}");
        let hash = |q: &QualifiedName| value_declaration_hash(q, &docs);
        let of = Json::new(value);
        // A hash is withheld with the document, and names the first content alone.
        let hashed = content_hash(of, &name, &docs, &HashOptions::default()).err();
        let found = document_unless_sensitive(of, &name, &docs, (false, false), &hash).err();
        assert_eq!(hashed.is_some(), found.is_some());
        if let (Some(hashed), Some(found)) = (hashed, found) {
            let first = Sensitive {
                field: found.field.clone(),
                ..Sensitive::default()
            };
            let columns = Sensitive {
                field: None,
                ..found
            };
            assert!(hashed == first || hashed == columns, "{hashed:?}");
        }
        document_unless_sensitive(of, &name, &docs, (false, sensitive), &hash).err()
    }

    fn field(type_name: &str, name: &str) -> Option<(String, String)> {
        Some((type_name.to_string(), name.to_string()))
    }

    #[test]
    fn a_sensitive_field_at_any_depth_withholds_the_document() {
        let open = serde_json::json!({"type": "Open"});
        let mut x = serde_json::json!({"keys": [], "access": open, "visits": null});
        assert_eq!(withheld(&x, false), None);
        x["keys"] = serde_json::json!([{"name": "a", "value": {"text": "s"}}]);
        assert_eq!(withheld(&x, false).unwrap().field, field("t::Key", "text"));
        // A field without content counts, so that the refusal states nothing of it.
        x["keys"][0]["value"]["text"] = serde_json::Value::Null;
        assert_eq!(withheld(&x, false).unwrap().field, field("t::Key", "text"));
        assert_eq!(withheld(&x, true), None);
        x["keys"] = serde_json::json!([]);
        x["access"] = serde_json::json!({"type": "Token", "code": 1});
        let found = withheld(&x, false).unwrap().field;
        assert_eq!(found, field("t::Access@Token", "code"));
    }

    #[test]
    fn a_sensitive_column_withholds_the_document_whatever_the_call_allows() {
        let x = serde_json::json!({
            "keys": [], "access": {"type": "Open"}, "visits": {"$length": 1, "mrn": ["a"]}
        });
        for sensitive in [false, true] {
            assert_eq!(withheld(&x, sensitive).unwrap().columns, ["mrn"]);
        }
    }

    /// A matrix and a data frame of the fields of a struct whose field a later declaration
    /// marks.
    #[test]
    fn a_matrix_and_a_data_frame_of_a_struct_reach_its_marks() {
        let of = |kind: &str| {
            let types = format!(
                r#"{{"$ir": 1, "namespace": "t", "types": [
                {{"kind": "struct", "name": "Dose", "description": "", "version": 1, "fields": [
                    {{"name": "mg", "type": {{"kind": "double"}}, "sensitive": true,
                     "description": ""}}]}},
                {{"kind": "struct", "name": "Trial", "description": "", "version": 1, "fields": [
                    {{"name": "doses", "type": {{"kind": "{kind}", "of": "t::Dose"}},
                     "description": ""}}]}}]}}"#
            );
            IrDocument::from_json(&types, &NoLookup).unwrap()
        };
        let name = QualifiedName::parse("t::Trial").unwrap();
        let withheld = |kind: &str, doses: serde_json::Value| {
            let (docs, x) = (of(kind), serde_json::json!({ "doses": doses }));
            let of = Json::new(&x);
            let hash = |q: &QualifiedName| value_declaration_hash(q, &docs);
            let written = document_unless_sensitive(of, &name, &docs, (false, false), &hash);
            let hashed = content_hash(of, &name, &docs, &HashOptions::default());
            assert_eq!(written.as_ref().err(), hashed.as_ref().err());
            hashed.unwrap_err()
        };
        let matrix = serde_json::json!({"shape": [1, 1], "data": [2.5]});
        assert_eq!(withheld("matrix_of", matrix).field, field("t::Dose", "mg"));
        let table = serde_json::json!({"$length": 1, "mg": [2.5]});
        assert_eq!(withheld("table_of", table).columns, ["mg"]);
    }
}
