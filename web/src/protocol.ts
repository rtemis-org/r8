/** The functions of the module, whose names there begin with `r8_`. */
export type FunctionName =
  | "apply_recipe"
  | "arrays"
  | "banner"
  | "bind"
  | "bind_rows"
  | "call_help"
  | "columns"
  | "complete"
  | "condition_text"
  | "deduplicate"
  | "describe"
  | "distributions"
  | "drop"
  | "editor"
  | "filter"
  | "hash"
  | "help"
  | "is_complete"
  | "layout"
  | "levels"
  | "omit_missing"
  | "open"
  | "page"
  | "pairwise_cor"
  | "read"
  | "recipe_calls"
  | "release"
  | "relevel"
  | "remove"
  | "rename"
  | "rename_recipe"
  | "require_nonmissing"
  | "restarted"
  | "role_styles"
  | "rows_at_extremes"
  | "run"
  | "run_with_arguments"
  | "sample"
  | "select"
  | "set"
  | "slice"
  | "sort"
  | "summarize"
  | "table"
  | "table_columns"
  | "table_from_arrays"
  | "unpivot"
  | "unread_columns"
  | "values"
  | "viewer"
  | "whole_files"
  | "write"
  | "write_cells"
  | "write_table";

/** What a session asks of its worker, one question at a time. */
export type Question =
  /** Loads the module. `flag` is shared memory whose first number asks to stop. */
  | { ask: "start"; flag: SharedArrayBuffer | null }
  /**
   * Calls an exported function, with a text before its numbers where it takes one. `bytes`
   * holds the arrays that the text names.
   */
  | { ask: "call"; name: FunctionName; text?: string; numbers?: number[]; bytes?: Blob }
  | { ask: "write"; name: string; content: Blob }
  | { ask: "read"; name: string }
  | { ask: "remove"; name: string }
  | { ask: "rename"; from: string; to: string }
  | { ask: "files" };

export type StoredFile = { name: string; size: number };

/** What the worker answers: documents as they come, then one of the others. */
export type Answer =
  /** `bytes` are those of the arrays of a call. */
  | { document: string; bytes?: ArrayBuffer }
  | { done: Blob | StoredFile[] | null }
  /** The question failed, and the module goes on. */
  | { failed: string }
  /** The module has ended, and answers nothing more. */
  | { lost: string };
