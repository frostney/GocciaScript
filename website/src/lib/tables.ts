/** Figures as a table, for a page and for its Markdown alternate. */
export type Figures = {
  title: string;
  columns: string[];
  /** One text for each column; the first names the row. */
  rows: string[][];
};
