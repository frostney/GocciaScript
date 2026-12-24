/** What a reader calls the thing a section of the docs explains, in a comment
 *  under its heading: `<!-- search: expose, register -->`. */
export const SEARCH_WORDS = /^<!--\s*search:\s*(.+?)\s*-->$/m;

/** A page as others read it: the words are for the search alone. */
export const withoutSearchWords = (markdown: string): string =>
  markdown.replace(new RegExp(`${SEARCH_WORDS.source}\\n*`, "gm"), "");
