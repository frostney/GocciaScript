import { beforeAll, describe, expect, mock, test } from "bun:test";
import { opensSearch } from "@/components/docs-search-button";
import { DOCS_PARTS } from "@/lib/docs-groups";
import {
  buildDocsIndex,
  type DocsIndex,
  type DocsMatch,
  type DocsSection,
  loadDocsIndex,
  searchDocs,
} from "@/lib/docs-search";
import { withoutSearchWords } from "@/lib/docs-search-words";
import { docsSections } from "@/lib/docs-sections";
import { docsSource } from "@/lib/docs-source";
import { HELD_OUT, WORKED } from "./docs-search-queries";

// The route reads the file of the build, which a test run does not have.
mock.module("@/lib/docs-search-server", () => ({ docsIndex: () => index }));
const { GET } = await import("@/app/api/docs-search/route");

let sections: DocsSection[];
let index: DocsIndex;
beforeAll(async () => {
  sections = await docsSections();
  // As the server has it: written by the build and read again.
  index = loadDocsIndex(JSON.stringify(buildDocsIndex(sections)));
});

const hrefs = (query: string) =>
  searchDocs(index, query).map(({ href }) => href);
const text = ({ excerpt }: DocsMatch) => excerpt.join("");

const SECTION: DocsSection = {
  id: 0,
  href: "/docs/a",
  page: "A",
  heading: "A",
  name: "",
  about: "",
  words: "",
  text: "",
  rank: 0,
};

describe("what the search of the docs is made of", () => {
  test("every published page, once, and each place in it once", () => {
    const pages = sections.filter(({ href }) => !href.includes("#"));
    expect(pages.map(({ href }) => href).sort()).toEqual(
      docsSource
        .getPages()
        .map(({ url }) => url)
        .sort(),
    );
    const all = sections.map(({ href }) => href);
    expect(new Set(all).size).toBe(all.length);
  });

  test("what the menu lists beside the pages has its name and line", () => {
    const listed = DOCS_PARTS.flatMap(({ groups }) =>
      groups.flatMap(({ entries }) => entries),
    ).filter(({ section }) => section);
    expect(listed.length).toBeGreaterThan(0);
    for (const { section, title, text } of listed) {
      expect(sections).toContainEqual(
        expect.objectContaining({
          href: expect.stringMatching(new RegExp(`#${section}$`)),
          name: title,
          about: text,
        }),
      );
    }
  });
});

describe("the words a page gives the search", () => {
  // `<!-- search: expose, register -->` under a heading.
  const COMMENT = /^<!--\s*search\b.*$/gim;

  test("each comment is read, for the section it stands in", async () => {
    const comments = await Promise.all(
      docsSource
        .getPages()
        .map(async ({ data }) =>
          [...(await data.getText("raw")).matchAll(COMMENT)].map(([line]) =>
            line.replace(/^<!--\s*search:\s*|\s*-->$/g, ""),
          ),
        ),
    );
    const read = sections.map(({ words }) => words).filter(Boolean);
    expect(read.length).toBeGreaterThan(0);
    expect(read.sort()).toEqual(comments.flat().sort());
    expect(sections).toContainEqual(
      expect.objectContaining({
        href: "/docs/embedding#injecting-a-native-function",
        words: expect.stringContaining("expose"),
      }),
    );
  });

  test("they find the section, and no reader sees them", () => {
    const words = "expose, register";
    const text = "A host defines one.";
    const index = buildDocsIndex([{ ...SECTION, words, text }]);
    const [match] = searchDocs(index, "register");
    expect(match.excerpt).toEqual([text]);
  });

  test("nor does an agent that reads the page as Markdown", () => {
    for (const comment of ["<!-- search: a, b -->", "<!--search:  a-->"]) {
      expect(withoutSearchWords(`# A\n\n${comment}\n\nText.`)).toBe(
        "# A\n\nText.",
      );
      expect(withoutSearchWords(`Text.\n${comment}`)).toBe("Text.\n");
    }
    expect(withoutSearchWords("<!-- other -->\n")).toBe("<!-- other -->\n");
  });

  test("they do not take a word of the language from its page", () => {
    expect(hrefs("function")[0]).toBe("/docs/language#functions");
    expect(hrefs("class")[0]).toBe("/docs/tutorial#classes");
  });
});

describe("the first three places have the answer for", () => {
  // What a reader types, and the place that answers it. It came first for each
  // when this was written; a new page of the docs may come before it.
  for (const [query, answer] of [
    ["timeout", "embedding#timeout"],
    ["memory limit", "embedding#memory-limit"],
    ["fetch permission", "permissions#permissiondenied"],
    ["allow net", "permissions#net-scopes-and-private-ranges"],
    ["eval", "language#eval"],
    ["TypeScript", "type-annotations"],
    ["import json", "built-ins-data-formats#json"],
    ["Pascal", "embedding"],
    ["wasm", "webassembly#building"],
    ["sandbox", "sandbox"],
    ["--compat-var", "language#var-declarations"],
    ["Temporal", "built-ins-temporal"],
    ["ShadowRealm", "built-ins#registration-system"],
    ["node_modules", "module-resolution#enabling-node_modules"],
    ["async await", "tutorial#asyncawait"],
    ["console.log", "built-ins#console"],
    ["vitest", "testing-api#the-vitest-compatibility-shim"],
    ["snapshot test", "testing#snapshot-testing"],
    ["mock", "testing-api#mock-functions"],
    ["regexp", "built-ins#regexp"],
    ["csv", "built-ins-data-formats#csv-gocciacsv"],
    ["goccia.json", "build-system#configuration-file-gocciajson"],
    ["jsx", "language#jsx"],
    ["while loop", "language#while-and-dowhile"],
    ["repl", "overview#start-the-repl"],
    ["stack overflow", "errors#stack-traces"],
    ["virtual module", "virtual-modules"],
    ["AsyncLocalStorage", "built-ins-async-context#asynclocalstorage"],
    ["json output", "json-output"],
    ["decorators", "language#decorators-stage-27"],
    // Half typed, misspelt, the other number, and a question.
    ["permis", "permissions"],
    ["tempral", "built-ins-temporal"],
    ["class", "tutorial#classes"],
    ["how to install", "overview#install"],
    ["differences from js", "tutorial#whats-different-from-javascript"],
    // What an embedder calls it, which the page does not.
    ["custom global function", "embedding#injecting-a-native-function"],
    ["expose a pascal function", "embedding#injecting-a-native-function"],
    ["register a function", "embedding#injecting-a-native-function"],
    ["call pascal from javascript", "embedding#injecting-a-native-function"],
    ["add a global", "embedding#injecting-custom-globals"],
    ["native function", "embedding#injecting-a-native-function"],
    ["HeldCount", "embedding#holding-and-letting-go"],
    [
      "release a handle from another thread",
      "embedding#handles-on-other-threads",
    ],
    ["EGocciaValueError", "embedding#when-a-use-fails"],
    ["read a property in pascal", "embedding#making-reading-and-converting"],
    ["root a value", "raw-values#rooting"],
    ["npm", "webassembly#the-npm-package"],
    ["source map", "language#source-maps"],
  ]) {
    test(query, () =>
      expect(hrefs(query).slice(0, 3)).toContain(`/docs/${answer}`),
    );
  }
});

describe("an embedder's queries have an answer", () => {
  const count = (queries: typeof WORKED, places: number) =>
    queries.filter(([query, answers]) =>
      hrefs(query)
        .slice(0, places)
        .some((href) => answers.test(href.replace("/docs/", ""))),
    ).length / queries.length;

  // A little under what they were when this was written (0.63 and 0.90, 0.30
  // and 0.52), so that a new page of the docs may cost a place.
  for (const [name, queries, first, inThree] of [
    ["worked out with", WORKED, 0.6, 0.87],
    ["held out", HELD_OUT, 0.26, 0.47],
  ] as const) {
    test(`${name}: first, and in the first three`, () => {
      expect(count(queries, 1)).toBeGreaterThan(first);
      expect(count(queries, 3)).toBeGreaterThan(inThree);
    });
  }
});

describe("the search of the docs", () => {
  test("puts a page for users before one for contributors and an ADR", () => {
    // All three explain it, two of them have it as their title.
    const found = hrefs("garbage collector");
    expect(found[0]).toBe("/docs/embedding#garbage-collector");
    expect(found[1]).toBe("/docs/garbage-collector");
    const ranks = searchDocs(index, "generators").map(({ rank }) => rank);
    expect(ranks[0]).toBe(0);
    expect(ranks).toContain(2);
  });

  test("finds a decision record by its number", () => {
    for (const query of ["ADR 0236", "ADR 236"]) {
      expect(hrefs(query)[0]).toStartWith("/docs/adr-0236-");
    }
    expect(hrefs("ADR")[0]).toBe("/docs/adr");
  });

  test("gives at most twelve places, three of one page", () => {
    const found = hrefs("function");
    expect(found.length).toBe(12);
    const pages = found.map((href) => href.split("#")[0]);
    for (const page of pages) {
      expect(pages.filter((other) => other === page).length).toBeLessThan(4);
    }
  });

  test("a section that lacks a word counts less, and is not left out", () => {
    expect(hrefs("temporal plutonium")[0]).toBe("/docs/built-ins-temporal");
    const heading = "Custom globals";
    const index = buildDocsIndex([
      { ...SECTION, text: "One function, custom made, is global here." },
      { ...SECTION, id: 1, href: "/docs/b#c", heading, text: "Injected." },
    ]);
    const found = searchDocs(index, "custom global function");
    expect(found.map(({ href }) => href)).toContain("/docs/b#c");
  });

  test("puts the section with more of the words first", () => {
    const index = buildDocsIndex([
      { ...SECTION, href: "/docs/a#one", heading: "Beta by beta" },
      { ...SECTION, id: 1, href: "/docs/b#all", text: "Alpha, then a beta." },
    ]);
    const [first] = searchDocs(index, "alpha beta");
    expect(first.href).toBe("/docs/b#all");
  });

  test("puts the heading that has the words side by side first", () => {
    const index = buildDocsIndex([
      { ...SECTION, href: "/docs/a#apart", heading: "Beta of an alpha" },
      { ...SECTION, id: 1, href: "/docs/b#c", heading: "One of alpha beta" },
    ]);
    const [first] = searchDocs(index, "alpha beta");
    expect(first.href).toBe("/docs/b#c");
  });

  test("finds nothing for what is not there, nor for nothing", () => {
    for (const query of ["qzxv plutonium", "", "  ", "?", "(", "\\"]) {
      expect(hrefs(query)).toEqual([]);
    }
  });

  test("reads the first hundred characters of a query", () => {
    const start = `temporal ${"now ".repeat(23)}`.slice(0, 100);
    expect(hrefs(`${start}${"plutonium ".repeat(10_000)}`)).toEqual(
      hrefs(start),
    );
  });

  test("marks the words it found in the excerpt", () => {
    const [match] = searchDocs(index, "memory limit");
    const marked = match.excerpt.filter((_, position) => position % 2 === 1);
    expect(marked.join(" ").toLowerCase()).toContain("memory limit");
    expect(text(match).length).toBeLessThan(170);
  });

  test("marks an operator only where it stands alone", () => {
    const text = "Use a === b, a !== b and a == b, as before.";
    const index = buildDocsIndex([{ ...SECTION, text }]);
    const marked = (query: string) =>
      searchDocs(index, query)[0].excerpt.filter((_, at) => at % 2 === 1);
    expect(marked("==")).toEqual(["=="]);
    expect(marked("b")).toEqual(["b", "b", "b"]);
  });

  test("no result is without a line", () => {
    const blank = sections.filter(({ text, about }) => !text && !about);
    expect(blank.map(({ href }) => href)).toEqual([]);
    const about = "Load a file compiled ahead.";
    const [match] = searchDocs(
      buildDocsIndex([{ ...SECTION, page: "Bytecode", about }]),
      "bytecode",
    );
    expect(text(match)).toBe(about);
  });

  test("shows the word it found also after a long address", () => {
    const address = `https://example.com/${"a".repeat(60)}`;
    for (const text of [
      `See ${address} plutonium core`,
      `${address}/plutonium/${"b".repeat(200)}`,
    ]) {
      const [match] = searchDocs(
        buildDocsIndex([{ ...SECTION, text }]),
        "plutonium",
      );
      expect(match.excerpt[1]).toBe("plutonium");
    }
  });

  test("a part of a contributor page that the user menu lists is for users", () => {
    for (const query of ["goccia.json", "snapshot test", "coverage"]) {
      expect(searchDocs(index, query)[0].rank).toBe(0);
    }
  });

  test("shows the heading, and the page where that is another", () => {
    const [section] = searchDocs(index, "snapshot test");
    expect(section.heading).toBe("Snapshot Testing");
    expect(section.page).toBeTruthy();
    const [page] = searchDocs(index, "permissions");
    expect(page.page).toBeUndefined();
  });
});

describe("/api/docs-search", () => {
  const get = (query: string) =>
    GET(new Request(`https://example.com/api/docs-search${query}`));

  test("answers with what fits, which the CDN keeps", async () => {
    const response = get("?q=memory%20limit");
    expect(await response.json()).toEqual({
      matches: searchDocs(index, "memory limit"),
    });
    expect(response.headers.get("cache-control")).toContain("s-maxage=");
  });

  test("an empty query always reaches the function, to have it ready", async () => {
    for (const query of ["", "?q="]) {
      const response = get(query);
      expect(await response.json()).toEqual({ matches: [] });
      expect(response.headers.get("cache-control")).toBe("no-store");
    }
  });
});

describe("the search opens", () => {
  const press = (key: string, more = {}) =>
    opensSearch({
      key,
      metaKey: false,
      ctrlKey: false,
      altKey: false,
      shiftKey: false,
      target: null,
      ...more,
    });
  const field = { closest: () => ({}) } as unknown as Element;

  test("with Cmd+K and Ctrl+K, also in a field", () => {
    expect(press("k", { metaKey: true })).toBe(true);
    expect(press("K", { ctrlKey: true, target: field })).toBe(true);
    expect(press("k", { ctrlKey: true, shiftKey: true })).toBe(false);
    expect(press("k")).toBe(false);
  });

  test("with a slash, but not one typed into a field", () => {
    expect(press("/")).toBe(true);
    // Where the slash is a shifted key.
    expect(press("/", { shiftKey: true })).toBe(true);
    expect(press("/", { target: field })).toBe(false);
    expect(press("/", { ctrlKey: true })).toBe(false);
  });
});
