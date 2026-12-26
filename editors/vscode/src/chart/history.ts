// The charts of a window, oldest first, and the one that is shown.

/** A chart's document as JSON text, and the statement that drew it. */
export type Chart = { document: string; title?: string; line?: number };

const MOST_CHARTS = 30;
/** Characters of the documents together. */
const MOST_TEXT = 200_000_000;

export class History {
  #charts: Chart[] = [];
  #at = -1;

  /** The chart that is shown. */
  get current(): Chart | undefined {
    return this.#charts[this.#at];
  }

  get hasPrevious(): boolean {
    return this.#at > 0;
  }

  get hasNext(): boolean {
    return this.#at + 1 < this.#charts.length;
  }

  /** Where the shown chart stands, such as `2 of 5`, or nothing where it is the only one. */
  get place(): string | undefined {
    return this.#charts.length > 1 ? `${this.#at + 1} of ${this.#charts.length}` : undefined;
  }

  /** Shows `chart` as the newest one, and drops the oldest ones above a limit. The newest
   * one stays, however long its document is. */
  add(chart: Chart): void {
    this.#charts.push(chart);
    let text = this.#charts.reduce((sum, c) => sum + c.document.length, 0);
    while (this.#charts.length > 1 && (this.#charts.length > MOST_CHARTS || text > MOST_TEXT)) {
      text -= this.#charts.shift()?.document.length ?? 0;
    }
    this.#at = this.#charts.length - 1;
  }

  /** Shows the chart `step` places on, where there is one. */
  move(step: -1 | 1): void {
    if (step < 0 ? this.hasPrevious : this.hasNext) {
      this.#at += step;
    }
  }
}
