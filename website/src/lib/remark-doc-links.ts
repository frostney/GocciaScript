import { readFileSync } from "node:fs";
import path from "node:path";
import type { Link, Nodes, Root } from "mdast";
import { titleFromMarkdown } from "./docs-title";

type CompilerData = {
  _compiler?: { addDependency(file: string): void };
};

/** The text of a link that is only text or only code. */
function onlyText({ children }: Link): string | undefined {
  const [child] = children;
  return children.length === 1 &&
    (child.type === "text" || child.type === "inlineCode")
    ? child.value.replace(/\/$/, "")
    : undefined;
}

/** Whether the text of a link is the name of the file it leads to, in any of
 *  the ways the repository writes it: "docs/engine/README.md", "docs/engine",
 *  "design.md", or an ADR's bare number. */
export function isFileName(text: string, file: string): boolean {
  const names = [file, file.replace(/\/README\.md$/, "")];
  return (
    names.some((name) => name === text || name.endsWith(`/${text}`)) ||
    (/^\d{4,}$/.test(text) && path.posix.basename(file).startsWith(`${text}-`))
  );
}

/** Gives a link to another page of the docs that page's title, where its text
 *  is the name of a file. In the repository that name says what opens; on the
 *  site there is no such file. */
export function nameDocLinks(
  tree: Root,
  file: string,
  titleOf: (file: string) => string | undefined,
): void {
  const visit = (node: Nodes) => {
    if (node.type === "link") {
      const [target] = node.url.split(/[?#]/);
      const text = onlyText(node);
      if (!target || !text || /^([a-z][a-z\d+.-]*:|\/)/i.test(target)) return;
      const linked = path.posix
        .join(path.posix.dirname(file), target)
        .replace(/\/$/, "/README.md");
      const title = isFileName(text, linked) && titleOf(linked);
      if (title) node.children = [{ type: "text", value: title }];
      return;
    }
    if ("children" in node) for (const child of node.children) visit(child);
  };
  visit(tree);
}

export function remarkDocLinks() {
  return (tree: Root, file: { path?: string; data: unknown }) => {
    const page = file.path?.replace(/\\/g, "/");
    // The page's path from the repository root: README.md, or below docs/.
    const at = page?.lastIndexOf("/docs/") ?? -1;
    if (!page || (at < 0 && !page.endsWith("/README.md"))) return;
    const root = at < 0 ? path.posix.dirname(page) : page.slice(0, at);
    const compiler = (file.data as CompilerData)._compiler;
    nameDocLinks(tree, path.posix.relative(root, page), (linked) => {
      if (linked !== "README.md" && !/^docs\/.*\.md$/.test(linked)) return;
      const target = path.posix.join(root, linked);
      try {
        const title = titleFromMarkdown(readFileSync(target, "utf8"), linked);
        compiler?.addDependency(target);
        return title;
      } catch {
        return;
      }
    });
  };
}
