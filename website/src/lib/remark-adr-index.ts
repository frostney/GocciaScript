import { join } from "node:path";
import type { Heading, Root, RootContent } from "mdast";
import { fromMarkdown } from "mdast-util-from-markdown";
import {
  ADR_DIR,
  adrIndex,
  adrIndexMarkdown,
} from "../../../scripts/lib/adr-index";

const ADR_README = `${ADR_DIR}/README.md`;
const RECORDS_HEADING = "Records";

function headingText(heading: Heading): string {
  return heading.children
    .map((child) => ("value" in child ? child.value : ""))
    .join("");
}

type CompilerData = {
  _compiler?: { addDependency(file: string): void };
};

/** The repository root of an ADR index page, or undefined for any other page. */
export function adrReadmeRoot(path: string | undefined): string | undefined {
  if (!path) return undefined;
  const normalized = path.replace(/\\/g, "/");
  if (!normalized.endsWith(`/${ADR_README}`)) return undefined;
  return path.slice(0, path.length - ADR_README.length - 1);
}

/** Adds the generated ADR list to the end of the ADR index's "Records"
 *  section. The list is not committed (docs/adr/README.md#records): it is
 *  generated from the ADR files, the same list `scripts/adr.ts index`
 *  prints, so the page lists every ADR once by construction. */
export function insertAdrIndex(tree: Root, root: string): void {
  const records = tree.children.findIndex(
    (node): node is Heading =>
      node.type === "heading" &&
      node.depth === 2 &&
      headingText(node).trim() === RECORDS_HEADING,
  );
  if (records < 0) {
    throw new Error(
      `${ADR_README} has no "## ${RECORDS_HEADING}" section for the generated ADR list`,
    );
  }
  let end = records + 1;
  while (end < tree.children.length) {
    const node = tree.children[end];
    if (node.type === "heading" && node.depth <= 2) break;
    end++;
  }
  const list: RootContent[] = fromMarkdown(adrIndexMarkdown(root)).children;
  tree.children.splice(end, 0, ...list);
}

export function remarkAdrIndex() {
  return (tree: Root, file: { path?: string; data: unknown }) => {
    const root = adrReadmeRoot(file.path);
    if (root === undefined) return;
    insertAdrIndex(tree, root);
    const compiler = (file.data as CompilerData)._compiler;
    for (const adr of adrIndex(root)) {
      compiler?.addDependency(join(root, ADR_DIR, adr.fileName));
    }
  };
}
