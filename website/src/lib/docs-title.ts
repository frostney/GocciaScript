import type { Nodes } from "mdast";
import { fromMarkdown } from "mdast-util-from-markdown";
import { ADR_FILE_NAME } from "../../../scripts/lib/adr-index";

/** The words of a piece of Markdown, without its markup. */
export function plainText(node: Nodes): string {
  if ("value" in node) return node.value;
  return "children" in node ? node.children.map(plainText).join("") : "";
}

/** The title of a Markdown page: its first heading, as text. An ADR's says its
 *  number, which is what other pages call it by. */
export function titleFromMarkdown(source: string, path: string): string {
  const name = path.split("/").at(-1) ?? path;
  const number = ADR_FILE_NAME.exec(name)?.[1];
  const heading = source.match(/^#[ \t]+(.+)$/m)?.[1]?.trim();
  if (heading) {
    const title = plainText(fromMarkdown(heading));
    return number
      ? `ADR ${number}: ${title.replace(/^\d{4,}\s+[-—]\s+/, "")}`
      : title;
  }
  return (
    path
      .replace(/(?:^|\/)README\.md$/i, "")
      .replace(/\.mdx?$/i, "")
      .split("/")
      .at(-1)
      ?.replace(/[-_]+/g, " ") ?? "GocciaScript"
  );
}
