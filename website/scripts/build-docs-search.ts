/**
 * Writes the index of the docs search, `src/generated/docs-search.json`, which
 * `/api/docs-search` reads. `dev` and `build` run it first.
 */
import { mkdirSync, writeFileSync } from "node:fs";
import path from "node:path";
import { buildDocsIndex } from "../src/lib/docs-search";
import { docsSections } from "../src/lib/docs-sections";

const file = path.join(
  import.meta.dirname,
  "../src/generated/docs-search.json",
);
const sections = await docsSections();
const json = JSON.stringify(buildDocsIndex(sections));
mkdirSync(path.dirname(file), { recursive: true });
writeFileSync(file, json);
console.log(
  `docs search: ${sections.length} sections, ${(json.length / 1e6).toFixed(1)} MB`,
);
