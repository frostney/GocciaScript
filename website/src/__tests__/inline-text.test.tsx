import { expect, test } from "bun:test";
import { renderToStaticMarkup } from "react-dom/server";
import { Prose } from "@/components/page-section";
import { CHECKS } from "@/lib/check-runs";
import * as compatibility from "@/lib/compatibility-text";
import { DOCS_PARTS } from "@/lib/docs-groups";
import { docsSource } from "@/lib/docs-source";
import { titleFromMarkdown } from "@/lib/docs-title";
import { EXAMPLES } from "@/lib/examples";
import * as examplesPage from "@/lib/examples-page";
import * as home from "@/lib/home";
import { homeFigures } from "@/lib/home-figures";
import { inlineParts, linksIn, plainText } from "@/lib/inline-text";
import * as installation from "@/lib/installation";
import * as performance from "@/lib/performance-text";
import * as positioning from "@/lib/positioning";
import * as results from "@/lib/results-text";
import * as sandbox from "@/lib/sandbox";
import {
  createSiteMarkdown,
  renderHomeMarkdown,
  renderInstallationMarkdown,
  renderWebAssemblyMarkdown,
} from "@/lib/site-markdown";
import { TEST262_COUNT_NOTE } from "@/lib/test262-counts";
import * as webassembly from "@/lib/webassembly";
import { expectCodeMarked, expectPageMarked } from "./unmarked-code";

const TEXT =
  "Turn on `--allow-net`, as [the `fetch` guide](/docs/fetch) says, or [run](/install) `a b`.";

test("a text has its code and its links inside the sentence", () => {
  const html = renderToStaticMarkup(<Prose>{TEXT}</Prose>);
  expect(html.match(/<p\b/g)).toHaveLength(1);
  expect(
    html.match(/<code\b[^>]*>[^<]*/g)?.map((tag) => tag.replace(/.*>/, "")),
  ).toEqual(["--allow-net", "fetch", "a b"]);
  expect(html).toContain('href="/docs/fetch"');
  expect(html.replace(/<[^>]+>/g, "")).toBe(plainText(TEXT));
});

test("a reader without Markdown gets the words, and a test the links", () => {
  expect(plainText(TEXT)).toBe(
    "Turn on --allow-net, as the fetch guide says, or run a b.",
  );
  expect(linksIn(TEXT)).toEqual(["/docs/fetch", "/install"]);
});

test("a text without either stays as it is", () => {
  const text = "An array [1, 2] (of two), and one ` alone";
  expect(inlineParts(text)).toEqual([{ kind: "text", text }]);
});

const SIZES = {
  version: "0.24.0",
  download: 2_900_000,
  unpacked: 15_300_000,
  localeData: 3_200_000,
};

/** The sentences in what a module exports. Code, and what it printed, is shown
 *  as code already. */
const NOT_PROSE = new Set([
  "code",
  "files",
  "output",
  "options",
  "flags",
  "clip",
  "program",
  "PRICE",
]);
const SENTENCES = new Set(["text", "more", "step", "what", "desc"]);
function sentences(value: unknown, key = ""): string[] {
  if (typeof value === "string")
    return SENTENCES.has(key) ||
      /_(?:TEXT|INTRO|SUMMARY|MORE|READING|NOTE|MEASURED|ALWAYS|TERMINAL)$|^(?:INSTALLS|HOW_TO_READ|ABOUT_TEST262)$/.test(
        key,
      )
      ? [value]
      : [];
  if (Array.isArray(value)) return value.flatMap((one) => sentences(one, key));
  if (value === null || typeof value !== "object") return [];
  return Object.entries(value).flatMap(([name, one]) =>
    NOT_PROSE.has(name) ? [] : sentences(one, name),
  );
}

test("code in a text is marked as code, and no text has a long dash", () => {
  const texts = [
    home,
    positioning,
    homeFigures(null, null),
    installation,
    installation.installWays(null),
    sandbox,
    webassembly,
    examplesPage,
    EXAMPLES,
    DOCS_PARTS,
    CHECKS,
    results,
    performance,
    compatibility,
    { TEST262_COUNT_NOTE },
    { text: webassembly.npmVersionText("0.24.0") },
    { text: webassembly.sizeText(SIZES) },
    webassembly.sizeFigures(SIZES),
  ].flatMap((value) => sentences(value));
  expect(texts).toContain(home.CONTROLS_TEXT);
  expect(texts).toContain(home.USES[0].text);
  expect(texts).toContain(positioning.GOCCIASCRIPT_SUMMARY);
  for (const text of [
    installation.PIN.text,
    sandbox.ADD[0].text,
    webassembly.CROSSING_TEXT[0],
    webassembly.FRAMEWORKS[0].text[0],
    webassembly.HOSTS[0].text[0],
    webassembly.NEEDS_MORE,
    webassembly.npmVersionText("0.24.0"),
    webassembly.sizeFigures(SIZES)[1].text,
    examplesPage.EXAMPLE_PROGRAMS[0].text,
    EXAMPLES[0].desc,
    DOCS_PARTS[0].groups[0].entries[0].text,
    CHECKS[0].what,
    results.ABOUT_TEST262,
    performance.HOW_MEASURED[0],
    TEST262_COUNT_NOTE,
  ])
    expect(texts).toContain(text);
  for (const text of texts) expectCodeMarked(text);
  for (const { label } of EXAMPLES) expectCodeMarked(label);
});

test.each([
  "Pass --timeout to stop it.",
  "Put it into goccia.json.",
  "Give a script setTimeout.",
  "GocciaREPL runs each line.",
  "GocciaBundler makes one file.",
  "It runs a .tsx file.",
  "It is quick — and small.",
])("the check finds %p", (text) => {
  expect(() => expectCodeMarked(text)).toThrow();
});

test("a page's Markdown has its code marked, titles included", async () => {
  for (const path of [["docs"], ["sandbox"], ["examples"], ["playground"]])
    expectPageMarked((await createSiteMarkdown(path)) ?? "");
  expectPageMarked(renderInstallationMarkdown(null));
  expectPageMarked(renderWebAssemblyMarkdown(null, "0.24.0", SIZES));
  expectPageMarked(renderHomeMarkdown(null, homeFigures(null, null)));
});

// The site takes a page's title from its first heading, which `docsParts()`
// does not have in a test.
test("the titles in the docs index have no unmarked code", async () => {
  const sources = new Map(
    docsSource.getPages().map(({ path, data }) => [path, data]),
  );
  for (const { groups } of DOCS_PARTS)
    for (const { entries } of groups)
      for (const { path, title } of entries) {
        const source = await sources.get(path)?.getText("raw");
        const shown = title ?? titleFromMarkdown(source ?? "", path);
        expect(shown).toMatch(/^\w/);
        expectCodeMarked(shown);
      }
  expect(() =>
    expectCodeMarked(titleFromMarkdown("# The `goccia.json` file", "a.md")),
  ).toThrow();
});
