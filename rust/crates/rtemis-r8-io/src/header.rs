//! The columns of a file, and those that a read takes.

use rtemis_r8::diagnostic::tables::{IndexRefusal, Part};
use rtemis_r8::diagnostic::{Object, Received};
use rtemis_r8::index::by_name;

/// The names of the columns of a file, in its order, and the columns that a read takes:
/// every one, or those of [`Header::choose()`].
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
