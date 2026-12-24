import { type StructureOptions, structure } from "fumadocs-core/mdx-plugins";
import { fromMarkdown } from "mdast-util-from-markdown";
import { DOCS_PARTS, type DocsEntry } from "./docs-groups";
import type { DocsSection } from "./docs-search";
import { docsSource } from "./docs-source";
import { plainText, titleFromMarkdown } from "./docs-title";

const PARTS: StructureOptions = {
  types: ["heading", "paragraph", "blockquote", "tableCell", "code"],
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
  return pages
    .flatMap(({ path, url, source }) => pageSections(path, url, source))
    .map((section, id) => ({ id, ...section }));
}

const ENTRIES = DOCS_PARTS.flatMap(({ groups }, part) =>
  groups.flatMap(({ entries }) => entries.map((entry) => ({ entry, part }))),
);

function pageSections(
  path: string,
  url: string,
  source: string,
): Omit<DocsSection, "id">[] {
  const placeOf = (section?: string) =>
    ENTRIES.find(
      ({ entry }) => entry.path === path && entry.section === section,
    );
  const place = placeOf();
  const title = place?.entry.title ?? titleFromMarkdown(source, path);

  const { headings, contents } = structure(source, [], PARTS);
  // The first heading is the page's title.
  const [top, ...rest] = headings;
  const section = (
    entry: DocsEntry | undefined,
    href: string,
    heading: string,
    isHere: (id: string | undefined) => boolean,
  ) => ({
    href,
    page: title,
    heading,
    name: entry?.title ?? "",
    about: entry?.text ?? "",
    text: contents
      .filter(({ heading }) => isHere(heading))
      .map(({ content }) => plain(content))
      .join(" · "),
    rank: (place?.part ?? 2) as DocsSection["rank"],
  });
  const page = section(place?.entry, url, title, (id) => !id || id === top?.id);
  // A decision is also known by its number, which its title leaves out.
  const [, adr] = /adr\/(\d{4,})-/.exec(path) ?? [];
  return [
    adr ? { ...page, name: `ADR ${adr}` } : page,
    ...rest.map(({ id, content }) =>
      section(
        placeOf(id)?.entry,
        `${url}#${id}`,
        plain(content),
        (heading) => heading === id,
      ),
    ),
  ];
}

const plain = (markdown: string) =>
  plainText(fromMarkdown(markdown)).replace(/\s+/g, " ").trim();
