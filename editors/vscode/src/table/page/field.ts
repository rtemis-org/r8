// The field of a condition: its colors, the list of completions under it, and the closing
// halves of brackets and quotes. r8 states all three for each text, as at its prompt.

import type { Completion, Condition } from "../messages.ts";
import { completionEdit, type Edit, type Keys, keysAfter, pairEdit, recolored } from "./edits.ts";

export class Field {
  /** Whether r8 states nothing of the text, which the field then draws itself. */
  isPlain = false;
  readonly #input: HTMLInputElement;
  readonly #layer: HTMLElement;
  readonly #list: HTMLElement;
  readonly #ask: (text: string, cursor: number, number: number) => void;
  #parts: Condition["parts"] = [];
  /** What r8 said of the keys at the cursor, or what follows from it until r8 answers. */
  #keys: Keys | undefined;
  /** The completions of the open list. */
  #completions: Completion[] = [];
  /** The text and the cursor as the last event left them. */
  #seen = { text: "", cursor: 0 };
  /** The text and the cursor asked for last, the number of the question, and whether its
   * answer opens the list: for a word that is typed, or for every completion of the place. */
  #asked = { text: "", cursor: 0 };
  #number = 0;
  #opens: "no" | "word" | "all" = "no";
  #isWaiting = false;
  /** The completion chosen in the open list, or -1 for none. */
  #chosen = -1;

  /** `ask` asks r8 for a text and a cursor by a number, and `enter` and `leave` are what Enter
   * and Escape do without a list. */
  constructor(
    [input, layer, list]: [HTMLInputElement, HTMLElement, HTMLElement],
    ask: (text: string, cursor: number, number: number) => void,
    enter: () => void,
    leave: () => void,
  ) {
    [this.#input, this.#layer, this.#list, this.#ask] = [input, layer, list, ask];
    input.addEventListener("keydown", (e) => {
      // The Enter that ends the input of a character by several keys is no order.
      if (e.isComposing || this.#listKey(e)) {
        return;
      }
      if (e.key === "Enter") {
        this.#close();
        enter();
      } else if (e.key === "Escape") {
        leave();
      }
    });
    input.addEventListener("beforeinput", (e) => {
      const [from, to] = this.#selection();
      const keys = from === to && !e.isComposing ? this.#keys : undefined;
      this.#keys = undefined;
      if (keys === undefined) {
        return;
      }
      const edit = pairEdit(keys, from, e.inputType, e.data);
      if (edit !== undefined) {
        e.preventDefault();
        this.#edit(edit);
      }
      if (e.inputType === "insertText") {
        const [, cursor] = this.#selection();
        this.#keys = keysAfter(keys, e.data, this.#input.value.charAt(cursor));
      }
      if (edit !== undefined) {
        this.#question("no");
      }
    });
    input.addEventListener("input", (e) => {
      const isTyped = (e as InputEvent).inputType === "insertText";
      this.#question(isTyped || this.#isOpen ? "word" : "no");
    });
    document.addEventListener("selectionchange", () => {
      if (document.activeElement === input && this.#differs(this.#seen)) {
        this.#keys = undefined;
        this.#question("no");
      }
    });
    input.addEventListener("scroll", () => this.#follow());
    input.addEventListener("blur", () => this.#close());
    list.addEventListener("mousedown", (e) => {
      e.preventDefault();
      const at = (e.target as HTMLElement).closest<HTMLElement>("[data-at]");
      if (at !== null) {
        this.#take(Number(at.dataset["at"]));
      }
    });
  }

  /** Puts `text` in place of the field's. */
  write(text: string): void {
    this.#input.value = text;
    this.#question("no");
  }

  /** Takes what r8 said of the question `number`; `null` where it gave no answer. An answer to
   * a text that has changed is dropped. */
  take(condition: Condition | null, number: number): void {
    if (number !== this.#number) {
      return;
    }
    this.#isWaiting = false;
    if (this.#differs(this.#asked)) {
      this.#question(this.#opens);
      return;
    }
    if (condition === null) {
      return;
    }
    this.#keys = condition;
    this.#parts = condition.parts;
    this.#paint();
    const first = condition.completions[0];
    const isWord = first !== undefined && first.at[0] < this.#asked.cursor;
    if (first !== undefined && (this.#opens === "all" || (this.#opens === "word" && isWord))) {
      this.#open(condition.completions);
    } else {
      this.#close();
    }
  }

  get #isOpen(): boolean {
    return !this.#list.hidden;
  }

  /** Whether the field has another text or cursor than `of`. */
  #differs(of: { text: string; cursor: number }): boolean {
    return this.#input.value !== of.text || this.#selection()[1] !== of.cursor;
  }

  #selection(): [number, number] {
    const { selectionStart, selectionEnd, value } = this.#input;
    return [selectionStart ?? value.length, selectionEnd ?? value.length];
  }

  /** Asks r8 for the text as it is, one question at a time. */
  #question(opens: "no" | "word" | "all"): void {
    if (this.isPlain) {
      return;
    }
    this.#opens = opens;
    this.#seen = { text: this.#input.value, cursor: this.#selection()[1] };
    if (opens === "no") {
      this.#close();
    }
    this.#parts = recolored(this.#parts, this.#input.value);
    this.#paint();
    if (!this.#isWaiting) {
      this.#isWaiting = true;
      this.#number += 1;
      this.#asked = this.#seen;
      this.#ask(this.#asked.text, this.#asked.cursor, this.#number);
    }
  }

  /** Does what `e` does in the list, and tells whether it did. */
  #listKey(e: KeyboardEvent): boolean {
    const step = ({ ArrowDown: 1, ArrowUp: -1 } as Record<string, number>)[e.key];
    const isPlain = !e.shiftKey && !e.metaKey && !e.ctrlKey && !e.altKey;
    if (!this.#isOpen) {
      const opens = (e.key === " " && e.ctrlKey) || (e.key === "ArrowDown" && isPlain);
      if (opens) {
        e.preventDefault();
        this.#question("all");
      }
      return opens;
    }
    const count = this.#list.childElementCount;
    if (step !== undefined && isPlain) {
      this.#choose(this.#chosen < 0 && step < 0 ? count - 1 : (this.#chosen + step + count) % count);
    } else if (e.key === "Escape") {
      this.#close();
    } else if (e.key === "Tab" && isPlain) {
      this.#take(Math.max(this.#chosen, 0));
    } else if (e.key === "Enter" && isPlain && this.#chosen >= 0) {
      this.#take(this.#chosen);
    } else {
      return false;
    }
    e.preventDefault();
    return true;
  }

  #open(completions: Completion[]): void {
    this.#completions = completions;
    this.#list.replaceChildren(
      ...completions.map(({ text, about }, i) => {
        const made = document.createElement("div");
        made.id = `completion-${i}`;
        made.setAttribute("role", "option");
        made.dataset["at"] = String(i);
        const [name, of] = [document.createElement("span"), document.createElement("span")];
        [name.textContent, of.textContent, of.className] = [text, about, "muted"];
        made.append(name, of);
        return made;
      }),
    );
    // Under the start of the word, and inside a field that has moved its text.
    const start = `${completions[0]?.at[0] ?? 0}ch - ${this.#input.scrollLeft}px`;
    this.#list.style.left = `clamp(0px, ${start}, max(0px, 100% - 24ch))`;
    this.#list.hidden = false;
    this.#list.scrollTop = 0;
    this.#input.setAttribute("aria-expanded", "true");
    // The list of a word leaves Enter to the filter until the user chooses.
    this.#choose(this.#opens === "all" ? 0 : -1);
  }

  #close(): void {
    this.#list.hidden = true;
    this.#input.setAttribute("aria-expanded", "false");
    this.#input.removeAttribute("aria-activedescendant");
    this.#chosen = -1;
  }

  #choose(at: number): void {
    this.#list.children[this.#chosen]?.removeAttribute("aria-selected");
    this.#chosen = at;
    const chosen = this.#list.children[at];
    if (chosen !== undefined) {
      chosen.setAttribute("aria-selected", "true");
      chosen.scrollIntoView({ block: "nearest" });
      this.#input.setAttribute("aria-activedescendant", chosen.id);
    }
  }

  #take(at: number): void {
    const completion = this.#completions[at];
    if (completion !== undefined) {
      this.#keys = undefined;
      this.#edit(completionEdit(completion));
      this.#question("no");
    }
  }

  /** Makes `edit` as the user would, so that Undo takes it back. */
  #edit({ from, to, text, cursor }: Edit): void {
    this.#input.setSelectionRange(from, to);
    if (text !== "" || from !== to) {
      document.execCommand(text === "" ? "delete" : "insertText", false, text);
    }
    this.#input.setSelectionRange(cursor, cursor);
  }

  #paint(): void {
    this.#layer.replaceChildren(
      ...this.#parts.map(([text, part]) => {
        const made = document.createElement("span");
        made.className = `code-${part}`;
        made.textContent = text;
        return made;
      }),
    );
    this.#follow();
  }

  /** Moves the colors with the text of a field that is longer than its width. */
  #follow(): void {
    this.#layer.style.transform = `translateX(${-this.#input.scrollLeft}px)`;
  }
}
