import { expect, test } from "bun:test";
import { renderToStaticMarkup } from "react-dom/server";
import { Prose } from "@/components/page-section";
import { CHECKS } from "@/lib/check-runs";
import * as compatibility from "@/lib/compatibility-text";
import { DOCS_PARTS } from "@/lib/docs-groups";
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
import { TEST262_COUNT_NOTE } from "@/lib/test262-counts";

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

/** The sentences in what a module exports. Code, and what it printed, is shown
 *  as code already. */
const NOT_PROSE = new Set([
  "code",
  "files",
  "output",
  "options",
  "flags",
  "clip",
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

/** Options, file endings, calls, operators and the names of programs. */
const CODE =
  /(?:^|\s)--[a-z]|(?<!Node)\.(?:[jt]sx?|m[jt]s)\b|\w\(\)|[!=]==?|\b(?:var|eval|node_modules|Goccia[A-Z]\w*Runner|GocciaRunner)\b|\b[A-Za-z]+\.(?:prototype|random|now)\b/;

test("code in a text is marked as code, and no text has a long dash", () => {
  const texts = [
    home,
    positioning,
    homeFigures(null, null),
    installation,
    installation.installWays(null),
    sandbox,
    examplesPage,
    EXAMPLES,
    DOCS_PARTS,
    CHECKS,
    results,
    performance,
    compatibility,
    { TEST262_COUNT_NOTE },
  ].flatMap((value) => sentences(value));
  expect(texts).toContain(home.CONTROLS_TEXT);
  expect(texts).toContain(home.USES[0].text);
  expect(texts).toContain(positioning.GOCCIASCRIPT_SUMMARY);
  for (const text of [
    installation.PIN.text,
    sandbox.ADD[0].text,
    examplesPage.EXAMPLE_PROGRAMS[0].text,
    EXAMPLES[0].desc,
    DOCS_PARTS[0].groups[0].entries[0].text,
    CHECKS[0].what,
    results.ABOUT_TEST262,
    performance.HOW_MEASURED[0],
    TEST262_COUNT_NOTE,
  ])
    expect(texts).toContain(text);
  for (const text of texts) {
    const words = inlineParts(text)
      .filter(({ kind }) => kind !== "code")
      .map((part) => part.text.replace(/`[^`]*`/g, ""))
      .join("");
    expect(words).not.toMatch(CODE);
    expect(words).not.toContain("—");
  }
  for (const { label } of EXAMPLES) expect(label).not.toContain("—");
});
