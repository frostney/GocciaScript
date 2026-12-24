import "server-only";

import { readFileSync } from "node:fs";
import path from "node:path";
import { type DocsIndex, loadDocsIndex } from "./docs-search";

let index: DocsIndex | undefined;

/** The index `scripts/build-docs-search.ts` writes before each build. A
 *  function reads it once. */
export function docsIndex(): DocsIndex {
  index ??= loadDocsIndex(
    readFileSync(
      path.join(
        /* turbopackIgnore: true */ process.cwd(),
        "src/generated/docs-search.json",
      ),
      "utf8",
    ),
  );
  return index;
}
