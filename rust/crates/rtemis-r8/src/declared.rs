//! What a read of a table's cells takes of each declared column: its base
//! type, its levels, its zone, whether its cells may be missing, and the facts
//! that the declaration states. A table type gives them ([`of_columns()`]),
//! and a table's descriptor gives them with the levels and the zones that its
//! notes hold ([`crate::r8d::Descriptor::declared_columns()`]).

use crate::ir::{ColumnDef, FieldType};
use crate::metadata::ColumnKind;

/// A declared column of a table, which borrows its declaration.
#[derive(Debug, Clone, PartialEq)]
pub struct DeclaredColumn<'a> {
    /// The name.
    pub name: &'a str,
    /// The type, an option where cells may be missing.
    pub ty: &'a FieldType,
    /// The kind of the cells, with a factor's ordered flag.
    pub kind: ColumnKind,
    /// Whether a value states what the type leaves open: the levels of
    /// `type_factor_open()`, or the zone of `type_posixct_open()`. `false`
    /// where a descriptor's note states it.
    pub open: bool,
    /// Whether cells may be missing.
    pub optional: bool,
    /// Whether every table has the column.
    pub required: bool,
    /// A factor's levels, in order; empty for an open factor and for a column
    /// of another kind.
    pub levels: Vec<&'a str>,
    /// The zone that a date-time states; `None` for an unset or an open zone
    /// and for a column of another kind.
    pub zone: Option<&'a str>,
    /// Whether R8's messages withhold the column's values.
    pub sensitive: bool,
    /// Whether no two present cells of the column hold one value.
    pub unique: bool,
    /// The unit.
    pub unit: Option<&'a str>,
    /// The description, `None` for an empty one.
    pub description: Option<&'a str>,
}

impl<'a> DeclaredColumn<'a> {
    /// The column `name` of the type `ty`, required, and without facts; `None`
    /// for a type of no column ([`ColumnKind::of()`]).
    pub fn new(name: &'a str, ty: &'a FieldType) -> Option<DeclaredColumn<'a>> {
        let kind = ColumnKind::of(ty)?;
        let (inner, option) = match ty {
            FieldType::Option { inner } => (&**inner, true),
            other => (other, false),
        };
        let mut column = DeclaredColumn {
            name,
            ty,
            kind,
            open: false,
            optional: option,
            required: true,
            levels: Vec::new(),
            zone: None,
            sensitive: false,
            unique: false,
            unit: None,
            description: None,
        };
        match inner {
            FieldType::Factor {
                levels, missing, ..
            } => {
                column.levels = levels.iter().map(|l| &**l).collect();
                column.optional |= missing;
            }
            FieldType::FactorOpen { missing, .. } => {
                column.open = true;
                column.optional |= missing;
            }
            FieldType::Posixct { zone, .. } => column.zone = zone.as_deref(),
            FieldType::PosixctOpen { .. } => column.open = true,
            _ => {}
        }
        Some(column)
    }

    /// The name of the column's kind: its base type
    /// ([`ColumnKind::base_type()`]), followed by `_open` where a value states
    /// the levels or the zone.
    pub fn kind_name(&self) -> &'static str {
        match (self.kind, self.open) {
            (ColumnKind::Factor { .. }, true) => "factor_open",
            (ColumnKind::DateTime, true) => "posixct_open",
            (kind, _) => kind.base_type(),
        }
    }

    /// Whether the column is an ordered factor.
    pub fn ordered(&self) -> bool {
        self.kind == ColumnKind::Factor { ordered: true }
    }
}

/// The columns `columns` of a table type, in their order. A declaration that
/// R8 has checked holds column types alone
/// ([`crate::ir::is_column_type`]), so each gives a column.
pub fn of_columns(columns: &[ColumnDef]) -> impl Iterator<Item = DeclaredColumn<'_>> {
    columns.iter().filter_map(|c| {
        Some(DeclaredColumn {
            required: c.required,
            sensitive: c.sensitive,
            unique: c.unique,
            unit: c.unit.as_deref().filter(|u| !u.is_empty()),
            description: Some(&*c.description).filter(|d| !d.is_empty()),
            ..DeclaredColumn::new(c.name.as_str(), &c.ty)?
        })
    })
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::ir::FieldDef;
    use crate::name::Name;

    fn option(inner: FieldType) -> FieldType {
        FieldType::Option {
            inner: Box::new(inner),
        }
    }

    fn factor(ordered: bool) -> FieldType {
        FieldType::Factor {
            levels: ["lo", "hi"].map(Into::into).into(),
            ordered,
            missing: false,
        }
    }

    #[test]
    fn each_column_type_gives_its_kind_levels_and_zone() {
        let posixct = |zone: Option<&str>| FieldType::Posixct {
            zone: zone.map(Into::into),
            round_to_microsecond: false,
        };
        let open_time = FieldType::PosixctOpen {
            round_to_microsecond: false,
        };
        let open_factor = FieldType::FactorOpen {
            ordered: true,
            missing: false,
        };
        // The type, its kind's name, whether cells may be missing, its levels,
        // whether it is an ordered factor, and its zone.
        type Case<'a> = (
            FieldType,
            &'a str,
            bool,
            &'a [&'a str],
            bool,
            Option<&'a str>,
        );
        let cases: [Case; 13] = [
            (FieldType::Logical, "logical", false, &[], false, None),
            (
                FieldType::Integer(Default::default()),
                "integer",
                false,
                &[],
                false,
                None,
            ),
            (
                option(FieldType::Double(Default::default())),
                "double",
                true,
                &[],
                false,
                None,
            ),
            (
                FieldType::Character(Default::default()),
                "character",
                false,
                &[],
                false,
                None,
            ),
            (option(FieldType::Date), "date", true, &[], false, None),
            (
                FieldType::CivilDatetime,
                "civil_datetime",
                false,
                &[],
                false,
                None,
            ),
            (posixct(None), "posixct", false, &[], false, None),
            (
                option(posixct(Some("UTC"))),
                "posixct",
                true,
                &[],
                false,
                Some("UTC"),
            ),
            (open_time, "posixct_open", false, &[], false, None),
            (factor(false), "factor", false, &["lo", "hi"], false, None),
            (
                option(factor(true)),
                "factor",
                true,
                &["lo", "hi"],
                true,
                None,
            ),
            (open_factor.clone(), "factor_open", false, &[], true, None),
            (option(open_factor), "factor_open", true, &[], true, None),
        ];
        for (ty, kind, optional, levels, ordered, zone) in &cases {
            let c = DeclaredColumn::new("x", ty).expect("a column type");
            assert_eq!(c.kind_name(), *kind);
            assert_eq!(c.optional, *optional, "{kind}");
            assert_eq!(c.levels, *levels, "{kind}");
            assert_eq!(c.ordered(), *ordered, "{kind}");
            assert_eq!(c.zone, *zone, "{kind}");
        }
        assert_eq!(DeclaredColumn::new("x", &FieldType::Raw), None);
    }

    #[test]
    fn a_table_type_gives_the_facts_that_each_column_states() {
        let field = |name: &str| FieldDef::new(Name::column(name).expect("a name"), factor(false));
        let columns = [
            ColumnDef::new(field("a")),
            ColumnDef {
                required: false,
                ..ColumnDef::new(FieldDef {
                    description: "The dose.".into(),
                    unit: Some("mg".into()),
                    sensitive: true,
                    ..field("b")
                })
            },
        ];
        let got: Vec<DeclaredColumn> = of_columns(&columns).collect();
        assert_eq!(got.len(), 2);
        assert_eq!(
            (got[0].name, got[0].required, got[0].sensitive),
            ("a", true, false)
        );
        assert_eq!((got[0].unit, got[0].description), (None, None));
        assert_eq!(
            (got[1].name, got[1].required, got[1].sensitive),
            ("b", false, true)
        );
        assert_eq!(
            (got[1].unit, got[1].description),
            (Some("mg"), Some("The dose."))
        );
    }
}
