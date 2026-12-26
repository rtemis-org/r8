//! The charts of a notebook. JupyterLab and Quarto draw them with a script that the page
//! holds once, in the output of one cell.

use rtemis_r8::chart::Chart;
use rtemis_r8_shell::chart_element;
use serde_json::{Value as Json, json};

use super::message::random_id;

/// The type of a chart's document, which the r8 extension of VS Code draws.
const DOCUMENT: &str = "application/vnd.r8.chart+json";

/// What stands in the place of a chart where the page runs no script of the notebook, or the
/// output with the script is gone.
const UNDRAWN: &str = "This chart is not drawn. Run the notebook again to draw it.";

/// The charts that a kernel gave.
pub struct Charts {
    /// Tells the charts of this kernel from those that a notebook keeps of an earlier one.
    kernel: String,
    count: u64,
    /// The cell whose output holds the script, `null` where the front end names no cells;
    /// `None` where no output holds it.
    script_in: Option<Json>,
}

impl Default for Charts {
    fn default() -> Charts {
        Charts {
            kernel: random_id(),
            count: 0,
            script_in: None,
        }
    }
}

impl Charts {
    /// Takes the metadata of a cell that is asked to run, in which JupyterLab names the cell
    /// and those that the user deleted. The outputs of both are gone from the notebook, and
    /// where the script was in one of them, the next chart holds it.
    pub fn begin(&mut self, metadata: &Json) {
        let is_gone = |cell: &Json| {
            let deleted = metadata["deletedCells"].as_array();
            cell.is_string()
                && (metadata["cellId"] == *cell || deleted.is_some_and(|d| d.contains(cell)))
        };
        if self.script_in.as_ref().is_some_and(is_gone) {
            self.script_in = None;
        }
    }

    /// `(chart, metadata) -> data`: the forms of `chart` in the output of the cell with
    /// `metadata`: its document, HTML, and one line of text.
    pub fn data(&mut self, chart: &Chart, metadata: &Json) -> Json {
        self.count += 1;
        let id = format!("r8-chart-{}-{}", self.kernel, self.count);
        let document = chart.document();
        let with_script = self.script_in.is_none();
        if with_script {
            self.script_in = Some(metadata["cellId"].clone());
        }
        let mut data = json!({
            "text/plain": chart.to_string(),
            "text/html": chart_element(&id, &document, UNDRAWN, with_script),
        });
        // A notebook stores a type that ends in `+json` as JSON, and no text of it.
        if let Ok(document) = serde_json::from_str(&document) {
            data[DOCUMENT] = document;
        }
        data
    }
}
