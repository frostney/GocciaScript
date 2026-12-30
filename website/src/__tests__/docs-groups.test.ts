import { describe, expect, test } from "bun:test";
import { structure } from "fumadocs-core/mdx-plugins";
import { GET } from "@/app/llms.txt/route";
import {
  DOCS_PARTS,
  type DocsPart,
  docsGroupProblems,
  docsOrder,
} from "@/lib/docs-groups";
import {
  docsNeighbours,
  docsPageDescription,
  docsPageTitle,
  docsSource,
} from "@/lib/docs-source";
import { renderDocsIndexMarkdown } from "@/lib/site-markdown";

const PATHS = docsSource.getPages().map(({ path }) => path);

function page(slug: string) {
  const found = docsSource.getPage([slug]);
  if (!found) throw new Error(`no docs page ${slug}`);
  return found;
}

/** The ids the headings of a page have on the site. */
async function headingIds(path: string): Promise<string[]> {
  const found = docsSource.getPages().find((page) => page.path === path);
  if (!found) throw new Error(`no docs page ${path}`);
  return structure(await found.data.getText("raw")).headings.map(
    ({ id }) => id,
  );
}

describe("the groups of the docs", () => {
  test("give every published page exactly one place", () => {
    expect(docsGroupProblems(PATHS)).toEqual([]);
  });

  test("a page without a place is named, with what to do", () => {
    const [problem, ...others] = docsGroupProblems([...PATHS, "docs/new.md"]);
    expect(others).toEqual([]);
    expect(problem).toContain('add { path: "docs/new.md"');
    expect(problem).toContain("website/src/lib/docs-groups.ts");
  });

  test("so is a page in two places, and an entry without a page", () => {
    const entry = { path: "docs/a.md", text: "" };
    const part = (...entries: (typeof entry)[]): DocsPart[] => [
      { title: "", groups: [{ id: "", title: "", text: "", entries }] },
    ];
    expect(docsGroupProblems(["docs/a.md"], part(entry, entry))).toEqual([
      expect.stringContaining("docs/a.md is in more than one place"),
    ]);
    expect(docsGroupProblems([], part(entry))).toEqual([
      expect.stringContaining("docs/a.md is in the groups but not published"),
    ]);
  });

  test("a design decision needs no entry: its index is its place", () => {
    expect(docsGroupProblems([...PATHS, "docs/adr/9999-new.md"])).toEqual([]);
    expect(docsGroupProblems([...PATHS, "docs/adr/guide.md"])).toHaveLength(1);
  });

  test("begin with the tutorial, and end the user's part with a built-in", () => {
    const [use, work] = docsOrder(PATHS);
    expect(use[0]).toBe("docs/tutorial.md");
    expect(use.at(-1)).toStartWith("docs/built-ins");
    expect([...use, ...work].sort()).toEqual([...PATHS].sort());
  });

  test("link to sections that exist", async () => {
    for (const { groups } of DOCS_PARTS)
      for (const { entries } of groups)
        for (const { path, section } of entries)
          if (section) expect(await headingIds(path)).toContain(section);
  });

  test("have ids that no heading of the README has, whose links go on to its page", async () => {
    const readme = await headingIds("README.md");
    expect(readme).toContain("getting-started");
    for (const { id } of DOCS_PARTS.flatMap(({ groups }) => groups))
      expect(readme).not.toContain(id);
  });
});

describe("the page before and after", () => {
  const neighbours = (slug: string) => {
    const { previous, next } = docsNeighbours(page(slug));
    return [previous?.url, next?.url];
  };

  test("follow the groups", () => {
    expect(neighbours("tutorial")).toEqual([undefined, "/docs/overview"]);
    expect(neighbours("language")[1]).toBe("/docs/language-tables");
  });

  test("do not lead from the user's pages to the contributor's", () => {
    expect(neighbours("built-ins-ast")[1]).toBeUndefined();
    expect(neighbours("contributing-workflow")[0]).toBeUndefined();
  });

  test("lead through the design decisions by number", () => {
    expect(neighbours("adr")[1]).toBe(
      "/docs/adr-0001-number-dual-representation",
    );
    expect(neighbours("adr-0002-singleton-special-values")).toEqual([
      "/docs/adr-0001-number-dual-representation",
      "/docs/adr-0003-opcode-layout-by-hotness",
    ]);
  });
});

test("a page says in its description what a reader finds there", () => {
  expect(docsPageTitle(page("overview"))).toBe("What GocciaScript is");
  expect(docsPageDescription(page("built-ins-file"))).toBe(
    "Keep the content of a file in a Blob or a File.",
  );
});

test("the Markdown version of /docs and llms.txt list the pages", async () => {
  const llms = await GET(new Request("https://example.test/llms.txt")).text();
  for (const [text, origin] of [
    [renderDocsIndexMarkdown(), ""],
    [llms, "https://example.test"],
  ]) {
    expect(text).toContain(
      "\n\n### Start here\n\nWrite your first program and get to know the engine.\n\n- [",
    );
    expect(text).toContain(
      `\n- [What GocciaScript is](${origin}/docs/overview): Get to know the engine `,
    );
  }
});
