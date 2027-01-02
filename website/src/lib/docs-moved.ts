/** The headings that left a page of the docs for another one: by the page they
 *  were on, each heading's anchor and the page that holds it now. */
export const DOCS_MOVED: Record<string, Record<string, string>> = {
  embedding: {
    "asynchronous-host-work": "raw-values",
    "compiling-code-you-do-not-run": "raw-values",
    "holding-a-built-in-before-a-script-runs": "raw-values",
    "reading-a-closure": "raw-values",
    "sharing-native-bytes-with-a-script": "raw-values",
  },
  testing: {
    architecture: "coverage",
    "jsx-source-map-integration": "coverage",
    "output-formats": "coverage",
    "report-path-keys": "coverage",
    usage: "coverage",
    "what-is-tracked": "coverage",
  },
};

/** The page that holds the heading `anchor` now: by `moved`, the headings that
 *  left the page it is missing from, and without them the README's. */
export function movedTo(
  anchor: string,
  moved?: Record<string, string>,
): string | undefined {
  if (!moved) return "overview";
  return Object.hasOwn(moved, anchor) ? moved[anchor] : undefined;
}
