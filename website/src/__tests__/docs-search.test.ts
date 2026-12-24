import { beforeAll, describe, expect, test } from "bun:test";
import { DOCS_PARTS } from "@/lib/docs-groups";
import {
  buildDocsIndex,
  type DocsIndex,
  type DocsMatch,
  type DocsSection,
  loadDocsIndex,
  searchDocs,
} from "@/lib/docs-search";
import { docsSections } from "@/lib/docs-sections";
import { docsSource } from "@/lib/docs-source";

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

describe("what comes first for", () => {
  // What a reader types, and the place that answers it.
  for (const [query, first] of [
    ["timeout", "embedding#timeout"],
    ["memory limit", "embedding#memory-limit"],
    ["fetch permission", "permissions#permissiondenied"],
    ["allow net", "permissions#net-scopes-and-private-ranges"],
    ["eval", "language#eval"],
    ["TypeScript", "type-annotations"],
    ["import json", "built-ins-data-formats#json"],
    ["Pascal", "embedding"],
    ["wasm", "webassembly#building"],
    ["sandbox", "permissions#sandbox-mode"],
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
  ]) {
    test(query, () => expect(hrefs(query)[0]).toBe(`/docs/${first}`));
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
    expect(hrefs("ADR 0236")[0]).toStartWith("/docs/adr-0236-");
  });

  test("gives at most twelve places, three of one page", () => {
    const found = hrefs("function");
    expect(found.length).toBe(12);
    const pages = found.map((href) => href.split("#")[0]);
    for (const page of pages) {
      expect(pages.filter((other) => other === page).length).toBeLessThan(4);
    }
  });

  test("finds what has any of the words when nothing has all", () => {
    expect(hrefs("temporal plutonium")[0]).toBe("/docs/built-ins-temporal");
  });

  test("finds nothing for what is not there, nor for nothing", () => {
    for (const query of ["qzxv plutonium", "", "  ", "?", "(", "\\"]) {
      expect(hrefs(query)).toEqual([]);
    }
  });

  test("reads a query of any length without delay", () => {
    const start = performance.now();
    searchDocs(index, "(a+)+ temporal ".repeat(10_000));
    expect(performance.now() - start).toBeLessThan(1000);
  });

  test("marks the words it found in the excerpt", () => {
    const [match] = searchDocs(index, "memory limit");
    const marked = match.excerpt.filter((_, position) => position % 2 === 1);
    expect(marked.join(" ").toLowerCase()).toContain("memory limit");
    expect(text(match).length).toBeLessThan(170);
  });

  test("shows the heading, and the page where that is another", () => {
    const [section] = searchDocs(index, "snapshot test");
    expect(section.heading).toBe("Snapshot Testing");
    expect(section.page).toBeTruthy();
    const [page] = searchDocs(index, "permissions");
    expect(page.page).toBeUndefined();
  });
});
