//! The columns of a file, and those that a read takes.

use rtemis_r8::diagnostic::tables::{IndexRefusal, Part};
use rtemis_r8::diagnostic::{Object, Received};
use rtemis_r8::index::by_name;
use rtemis_r8::ir::Logic;
use rtemis_r8::rules;

/// The names of the columns of a file, in its order, and the columns that a read takes:
/// every one, or those that `choose()` names.
#[derive(Debug, Clone, Default)]
pub struct Header {
    of_file: Vec<String>,
    chosen: Option<Chosen>,
}

/// The columns that a read takes: the place of each in the file, and its name.
#[derive(Debug, Clone)]
struct Chosen {
    places: Vec<usize>,
    names: Vec<String>,
}

impl Header {
    /// The header of a file of the columns `names`, of which a read takes every one.
    pub fn new(names: Vec<String>) -> Header {
        Header {
            of_file: names,
            chosen: None,
        }
    }

    /// The names of every column of the file.
    pub fn of_file(&self) -> &[String] {
        &self.of_file
    }

    /// The names of the columns that a read takes.
    pub fn names(&self) -> &[String] {
        self.chosen.as_ref().map_or(&self.of_file, |c| &c.names)
    }

    /// The place in the file of the column `k` of [`Header::names()`].
    pub fn place(&self, k: usize) -> usize {
        self.chosen.as_ref().map_or(k, |c| c.places[k])
    }

    /// Whether a read takes the columns of a choice.
    pub fn is_chosen(&self) -> bool {
        self.chosen.is_some()
    }

    /// `(header, columns, argument) -> ()`: a read also takes the columns of the file that
    /// `columns` names, after the others, for the condition of the argument `argument`. A
    /// name that no column has is left out, for the refusal of the condition that reads it.
    /// The refusal is that of a name that two columns of the file have.
    fn also(&mut self, columns: &[String], argument: &str) -> Result<(), Box<IndexRefusal>> {
        let Some(chosen) = &mut self.chosen else {
            return Ok(());
        };
        let more = columns.iter().filter(|c| !chosen.names.contains(c));
        let more: Vec<String> = more.filter(|c| self.of_file.contains(c)).cloned().collect();
        let mut others = Header::new(self.of_file.clone());
        others.choose(&more).map_err(|mut refused| {
            refused.argument = argument.to_string();
            refused
        })?;
        let others = others.chosen.expect("the columns chosen");
        chosen.places.extend(others.places);
        chosen.names.extend(others.names);
        Ok(())
    }

    /// [`Header::also()`] for the columns that `condition` reads.
    pub(crate) fn for_condition(
        &mut self,
        condition: Option<&Logic>,
    ) -> Result<(), Box<IndexRefusal>> {
        let columns = condition.map_or_else(Vec::new, rules::reads);
        self.also(&columns, "filter")
    }

    /// The header of a read of the columns at `columns` of [`Header::names()`] alone. Every
    /// column in order gives this header, so that a read of a file without a choice looks up
    /// no place for a cell.
    pub fn only(&self, columns: &[usize]) -> Header {
        if columns.iter().copied().eq(0..self.names().len()) {
            return self.clone();
        }
        Header {
            of_file: self.of_file.clone(),
            chosen: Some(Chosen {
                places: columns.iter().map(|&k| self.place(k)).collect(),
                names: columns.iter().map(|&k| self.names()[k].clone()).collect(),
            }),
        }
    }

    /// `(header, columns) -> ()`: a read takes the columns that `columns` names, in the
    /// order given. The refusals: a name that no column has, with the names near it;
    /// a name that two columns of the file have; and a name given twice.
    pub(crate) fn choose(&mut self, columns: &[String]) -> Result<(), Box<IndexRefusal>> {
        let asked: Vec<Option<&str>> = columns.iter().map(|c| Some(&**c)).collect();
        let found = by_name(&asked, &self.of_file).map_err(|fault| {
            Box::new(IndexRefusal {
                argument: "columns".to_string(),
                part: Part::Column,
                count: self.of_file.len() as u64,
                fault,
                index: Received::elements(Object::Text, columns.len() as u64),
                names: self.of_file.clone(),
                one: false,
            })
        })?;
        let places: Vec<usize> = found.into_iter().map(|p| p as usize).collect();
        self.chosen = Some(Chosen {
            names: places.iter().map(|&p| self.of_file[p].clone()).collect(),
            places,
        });
        Ok(())
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn every_column_in_order_is_no_choice() {
        let names = ["a", "b"].map(String::from).to_vec();
        let header = Header::new(names);
        assert!(!header.only(&[0, 1]).is_chosen());
        let turned = header.only(&[1, 0]);
        assert_eq!(
            (turned.names(), turned.place(0)),
            (&["b", "a"].map(String::from)[..], 1)
        );
        assert!(turned.only(&[0, 1]).is_chosen());
        assert_eq!(header.only(&[1]).names(), ["b"]);
    }
}
