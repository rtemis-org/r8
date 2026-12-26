/** What a session asks of its worker, one question at a time. */
export type Question =
  /** Loads the module. `flag` is shared memory whose first number asks to stop. */
  | { ask: "start"; flag: SharedArrayBuffer | null }
  /** Calls an exported function, with a text before its numbers where it takes one. */
  | { ask: "call"; name: string; text?: string; numbers?: number[] }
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
