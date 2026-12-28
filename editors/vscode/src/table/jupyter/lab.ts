// The parts of JupyterLab and of Notebook that the viewer uses, by the names of their packages.

import type { OfTable } from "../outputs.ts";

export type Signal<T> = { connect(slot: (sender: unknown, args: T) => void): void };

export type Comm = {
  onMsg: (message: { content: { data: unknown } }) => void;
  onClose: (message: { content: { data?: unknown } }) => void;
  isDisposed: boolean;
  open(data: object): unknown;
  send(data: object): unknown;
  close(): unknown;
};

export type Kernel = { name: string; createComm(target: string): Comm };

type Output = { metadata: { r8?: OfTable } };

export type Cell = {
  node: HTMLElement;
  model: { outputs?: { length: number; get(at: number): Output } };
  /** The widgets of its outputs, in their order. */
  outputArea?: { widgets: { node: HTMLElement }[] };
};

export type Panel = {
  id: string;
  content: { widgets: Cell[] };
  sessionContext: { session: { kernel: Kernel | null } | null };
};

export type Tracker = { currentWidget: Panel | null; find(is: (panel: Panel) => boolean): Panel | undefined };

export type Widget = {
  id: string;
  title: { label: string; caption: string; closable: boolean };
  node: HTMLElement;
  isAttached: boolean;
  isDisposed: boolean;
  disposed: Signal<void>;
};

export type App = {
  name: string;
  shell: {
    add(widget: Widget, area: string, options?: object): void;
    activateById(id: string): void;
    expandDown?(id?: string): void;
  };
};

export type Actions = {
  executed: Signal<{ notebook: Panel["content"]; cell: Cell; success: boolean }>;
  insertBelow(notebook: Panel["content"]): void;
};

/** The modules that JupyterLab shares with its extensions. */
export type Modules = {
  "@jupyterlab/notebook": { INotebookTracker: unknown; NotebookActions: Actions };
  "@lumino/widgets": { Widget: new () => Widget };
};
