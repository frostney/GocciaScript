/**
 * The ADR index, generated from the files in docs/adr (docs/adr/README.md#records).
 *
 * The list is not committed: `npx tsx scripts/adr.ts index` prints it, and the docs site adds it to the ADR page
 * (website/source.config.ts). Both read it from here, so it lists every ADR file once, in number order, by
 * construction.
 */

import { readdirSync, readFileSync } from "node:fs";
import { join } from "node:path";

export const ADR_DIR = "docs/adr";
/** an ADR's file name: its number, then a slug */
export const ADR_FILE_NAME = /^(\d{4,})-([a-z0-9]+(?:-[a-z0-9]+)*)\.md$/;

export type AdrIndexEntry = { number: number; title: string; fileName: string };

/** an ADR's title: its first level-1 heading, without a closing run of # (CommonMark: only after a space) or the
    "NNNN - " some older ADRs start it with */
export function adrTitle(markdown: string, fileName: string): string {
  const heading = /^#[ \t]+(.+?)(?:[ \t]+#+)?[ \t]*$/m.exec(markdown)?.[1];
  if (!heading) throw new Error(`${ADR_DIR}/${fileName} has no level-1 heading to title it`);
  return heading.replace(/^\d{4,}[ \t]+[-—][ \t]+/, "");
}

/** every ADR file in `<root>/docs/adr`, in number order, with its title */
export function adrIndex(root: string): AdrIndexEntry[] {
  const dir = join(root, ADR_DIR);
  const entries: AdrIndexEntry[] = [];
  for (const fileName of readdirSync(dir)) {
    const m = ADR_FILE_NAME.exec(fileName);
    if (!m) continue;
    entries.push({ number: Number(m[1]), title: adrTitle(readFileSync(join(dir, fileName), "utf8"), fileName), fileName });
  }
  return entries.sort((a, b) => a.number - b.number || a.fileName.localeCompare(b.fileName));
}

/** the index as a Markdown list, one `- [NNNN — Title](NNNN-slug.md)` line per ADR, links relative to docs/adr */
export function adrIndexMarkdown(root: string): string {
  return adrIndex(root)
    .map((adr) => `- [${String(adr.number).padStart(4, "0")} — ${adr.title}](${adr.fileName})\n`)
    .join("");
}
