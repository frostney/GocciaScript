import { type StructureOptions, structure } from "fumadocs-core/mdx-plugins";
import type { Root } from "mdast";
import { fromMarkdown } from "mdast-util-from-markdown";
import { ADR_FILE_NAME } from "../../../scripts/lib/adr-index";
import { DOCS_PARTS, type DocsEntry } from "./docs-groups";
import type { DocsSection } from "./docs-search";
import { docsSource } from "./docs-source";
import { plainText, titleFromMarkdown } from "./docs-title";
import { nameDocLinks } from "./remark-doc-links";

/** The words a reader may look for that a section does not say itself, in a
 *  comment under its heading: `<!-- search: expose, register -->`. */
const SEARCH_WORDS = /^<!--\s*search:\s*(.+?)\s*-->$/;

const TYPES = ["heading", "paragraph", "blockquote", "tableCell", "code"];
const PARTS: StructureOptions = {
  types: (node) =>
    TYPES.includes(node.type) ||
    (node.type === "html" && SEARCH_WORDS.test(node.value)),
};

/** Every page of the docs, cut at its headings, for the search. */
export async function docsSections(): Promise<DocsSection[]> {
  const pages = await Promise.all(
    docsSource.getPages().map(async ({ path, url, data }) => ({
      path,
      url,
      source: await data.getText("raw"),
    })),
  );
  const titles = new Map(
    pages.map(({ path, source }) => [path, titleFromMarkdown(source, path)]),
  );
  return pages
    .flatMap(({ path, url, source }) =>
      pageSections(path, url, source, (file) => titles.get(file)),
    )
    .map((section, id) => ({ id, ...section }));
}

const ENTRIES = DOCS_PARTS.flatMap(({ groups }, part) =>
  groups.flatMap(({ entries }) => entries.map((entry) => ({ entry, part }))),
);

function pageSections(
  path: string,
  url: string,
  source: string,
  titleOf: (path: string) => string | undefined,
): Omit<DocsSection, "id">[] {
  const placeOf = (section?: string) =>
    ENTRIES.find(
      ({ entry }) => entry.path === path && entry.section === section,
    );
  const place = placeOf();
  const title = place?.entry.title ?? titleOf(path) ?? "";

  // As on the page, a link says the title of the page it leads to.
  const nameLinks = () => (tree: Root) => nameDocLinks(tree, path, titleOf);
  const { headings, contents } = structure(source, [nameLinks], PARTS);
  // The first heading is the page's title.
  const [top, ...rest] = headings;
  const section = (
    here: { entry: DocsEntry; part: number } | undefined,
    href: string,
    heading: string,
    isHere: (id: string | undefined) => boolean,
  ) => {
    const text: string[] = [];
    const words: string[] = [];
    for (const { heading, content } of contents) {
      if (!isHere(heading)) continue;
      const [, forSearch] = SEARCH_WORDS.exec(content) ?? [];
      if (forSearch) words.push(forSearch);
      else text.push(plain(content));
    }
    return {
      href,
      page: title,
      heading,
      name: here?.entry.title ?? "",
      about: here?.entry.text ?? "",
      words: words.join(" "),
      text: text.join(" · "),
      rank: ((here ?? place)?.part ?? 2) as DocsSection["rank"],
    };
  };
  const page = section(place, url, title, (id) => !id || id === top?.id);
  // A page for users is also known by its file, and a decision by its number,
  // with or without the zeros.
  const file = path.split("/").at(-1) ?? "";
  const [, adr] = ADR_FILE_NAME.exec(file) ?? [];
  const name = adr
    ? `ADR ${adr} ${Number(adr)}`
    : page.name ||
      (page.rank === 0 ? file.replace(/\.md$/, "").replace(/-/g, " ") : "");
  const sections = [
    { ...page, name },
    ...rest.map(({ id, content }) =>
      section(
        placeOf(id),
        `${url}#${id}`,
        plain(content),
        (heading) => heading === id,
      ),
    ),
  ];
  // Where a heading stands right under another, it is what the other says.
  return sections.map((section, at) => ({
    ...section,
    text: section.text || (sections[at + 1]?.heading ?? ""),
  }));
}

const plain = (markdown: string) =>
  plainText(fromMarkdown(markdown)).replace(/\s+/g, " ").trim();
