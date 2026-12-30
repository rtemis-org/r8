// The charts of a pane, oldest first, and the one that is shown.

/** A chart's document, the JSON text that `@rtemis/draw` takes, and what drew it. */
export type Chart = {
  document: string;
  title?: string;
  /** The statements that draw it in a new session. */
  code?: string;
  /** What tells the statement of a script from others, the same for each of its runs. */
  statement?: string;
};

const MOST_CHARTS = 30;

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

  /** The characters of the documents together. */
  get length(): number {
    return this.#charts.reduce((sum, chart) => sum + chart.document.length, 0);
  }

  /** Shows `chart` as the newest one, and drops the oldest one above the limit. */
  add(chart: Chart): void {
    this.#charts.push(chart);
    this.#at = this.#charts.length - 1;
    if (this.#charts.length > MOST_CHARTS) {
      this.drop();
    }
  }

  /** Shows `chart`, and gives whether the pane holds it. */
  show(chart: Chart): boolean {
    const at = this.#charts.indexOf(chart);
    if (at >= 0) {
      this.#at = at;
    }
    return at >= 0;
  }

  /** Takes the shown chart out, after which the one before it is shown, or else the next. */
  take(): Chart | undefined {
    const [chart] = this.#charts.splice(this.#at, 1);
    this.#at = Math.min(Math.max(0, this.#at - 1), this.#charts.length - 1);
    return chart;
  }

  /** Drops the oldest chart that is not shown, and gives whether there was one. */
  drop(): boolean {
    if (this.#charts.length < 2) {
      return false;
    }
    this.#charts.splice(this.#at === 0 ? 1 : 0, 1);
    this.#at = Math.max(0, this.#at - 1);
    return true;
  }

  /** Shows the chart `step` places on, where there is one. */
  move(step: -1 | 1): void {
    if (step < 0 ? this.hasPrevious : this.hasNext) {
      this.#at += step;
    }
  }
}
