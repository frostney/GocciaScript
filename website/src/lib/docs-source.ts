import { loader } from "fumadocs-core/source";
import { plainText } from "@/lib/inline-text";
import { docs } from "../../.source/server";
import {
  DOCS_PARTS,
  type DocsEntry,
  docsOrder,
  docsPlace,
} from "./docs-groups";

function slugsFromRepositoryPath(file: { path: string }): string[] {
  // `/docs` lists the pages; the README is one of them.
  if (file.path === "README.md") return ["overview"];

  const relative = file.path.replace(/^docs\//, "").replace(/\.mdx?$/i, "");
  const segments = relative.split("/");

  // Keep the site's established flat URLs while deriving them mechanically
  // from the source tree: docs/contributing/workflow.md becomes
  // /docs/contributing-workflow and docs/adr/README.md becomes /docs/adr.
  if (segments.at(-1)?.toLowerCase() === "readme") segments.pop();
  return segments.length === 0 ? [] : [segments.join("-")];
}

export const docsSource = loader({
  baseUrl: "/docs",
  // The collection's directory is docs/ (source.config.ts), so its files are
  // named from there: "built-ins.md", and "../README.md" for the repository's
  // README. `baseDir` names each from the repository root instead, as
  // "docs/built-ins.md" and "README.md": the paths the slugs, the links
  // between pages and the navigation groups are written for.
  source: docs.toFumadocsSource({ baseDir: "docs" }),
  slugs: slugsFromRepositoryPath,
});

export type DocsPage = NonNullable<ReturnType<typeof docsSource.getPage>>;

export function docsPageTitle(page: DocsPage): string {
  return docsPlaceTitle(page) ?? page.data.title;
}

/** The name the groups give a page whose own title does not serve. */
function docsPlaceTitle(page: DocsPage): string | undefined {
  const { entry } = docsPlace(page.path);
  return entry.path === page.path ? entry.title : undefined;
}

export function docsPageDescription(page: DocsPage): string {
  const { entry } = docsPlace(page.path);
  return entry.path === page.path
    ? plainText(entry.text)
    : "A design decision of GocciaScript, with its context and its consequences.";
}

export const DOCS_TITLE = "Documentation";
export const DOCS_DESCRIPTION =
  "How to embed GocciaScript, run scripts and sandboxes, test them, and look up the language and its built-ins.";

export type DocsLink = { href: string; title: string; text: string };

function docsLink({ path, title, text, section }: DocsEntry): DocsLink {
  const page = docsSource.getPages().find((page) => page.path === path);
  if (!page)
    throw new Error(`${path} is in src/lib/docs-groups.ts but not published`);
  return {
    href: section ? `${page.url}#${section}` : page.url,
    title: title ?? page.data.title,
    text,
  };
}

/** The groups with the address and title of each entry. */
export function docsParts() {
  return DOCS_PARTS.map(({ title, groups }) => ({
    title,
    groups: groups.map(({ id, title, text, entries }) => ({
      id,
      title,
      text,
      links: entries.map(docsLink),
    })),
  }));
}

/** The pages before and after one, in the order of the groups. The last page
 *  for users leads to no page for contributors. */
export function docsNeighbours(page: DocsPage): {
  previous?: DocsPage;
  next?: DocsPage;
} {
  const pages = docsSource.getPages();
  const paths = pages.map(({ path }) => path);
  const order = docsOrder(paths).find((part) => part.includes(page.path)) ?? [];
  const at = order.indexOf(page.path);
  const byPath = (path: string | undefined) =>
    pages.find((other) => other.path === path);
  return { previous: byPath(order[at - 1]), next: byPath(order[at + 1]) };
}
