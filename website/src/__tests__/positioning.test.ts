import { describe, expect, test } from "bun:test";
import path from "node:path";
import { buildGocciaApiSkillMd, buildLlmsTxt } from "@/lib/agent-discovery";
import {
  CONTROLS,
  CONTROLS_TEXT,
  EXAMPLE,
  MOVED_SECTIONS,
  OTHER_WAYS_TEXT,
  USES,
  USES_TEXT,
} from "@/lib/home";
import {
  buildHomeStructuredData,
  FACTS,
  GOCCIASCRIPT_META_DESCRIPTION,
  GOCCIASCRIPT_SUMMARY,
  HOME_INTRO,
  HOME_TITLE,
} from "@/lib/positioning";
import { resolveMarkdownRoute } from "@/lib/site-markdown";

/** What no text may claim about how compatible or how fast it is. */
const FORBIDDEN_CLAIMS =
  /\d\s*%|\b(?:exact(?:ly)?|fully)\s+compatible\b|\bcomplete\s+drop-in\b|\b(?:faster|quicker|speedier|snappier)\s+than\s+(?:Vitest|Node)\b|\b(?:outperforms|outpaces|outruns|beats)\s+(?:Vitest|Node)\b/i;

/** The page of the docs with the answers that Home had. */
const questions = () =>
  Bun.file(path.join(import.meta.dir, "../../../docs/questions.md")).text();

const fact = (topic: string) =>
  FACTS.find((entry) => entry.topic === topic)?.text ?? "";

describe("what the site says GocciaScript is", () => {
  test("the page, the metadata and the summary say the same", () => {
    expect(GOCCIASCRIPT_META_DESCRIPTION).toContain(HOME_TITLE);
    expect(GOCCIASCRIPT_META_DESCRIPTION.length).toBeLessThan(160);
    expect(GOCCIASCRIPT_SUMMARY).toContain(
      "configurable JavaScript engine to embed",
    );
    expect(buildHomeStructuredData("https://example.test")).toMatchObject({
      "@type": "SoftwareApplication",
      name: "GocciaScript",
      url: "https://example.test/",
      description: GOCCIASCRIPT_META_DESCRIPTION,
    });
  });

  test("the texts for agents have the summary and every fact", () => {
    const origin = "https://example.test";
    for (const text of [buildLlmsTxt(origin), buildGocciaApiSkillMd(origin)]) {
      expect(text).toContain(GOCCIASCRIPT_SUMMARY);
      for (const entry of FACTS) expect(text).toContain(entry.text);
    }
  });

  test("a claim comes with its limit", () => {
    expect(fact("Language")).toMatch(
      /^Core ECMAScript.+strict and in non-strict.+off by default.+No setting installs eval/,
    );
    expect(fact("TypeScript and JSX")).toMatch(
      /TC39 Type Annotations.+--strict-types checks supported ones while the script runs/,
    );
    expect(fact("Node.js and the web")).toMatch(
      /node:async_hooks.+fs module over a virtual filesystem/,
    );
    expect(fact("Tests")).toContain("missing members throw an error");
    expect(fact("Status")).toMatch(
      /in production, and pre-1\.0.+pin a version/,
    );
    expect(fact("Tests")).toContain("not yet a complete replacement");
    expect(fact("TypeScript and JSX")).toContain("does not replace tsc");
    expect(fact("Compilers")).toContain("Delphi support is planned");
    expect(fact("Node.js and the web")).toContain("does not load today");
  });

  test("no text rounds a pass rate or uses the wording of an advert", async () => {
    const texts = [
      await questions(),
      GOCCIASCRIPT_SUMMARY,
      GOCCIASCRIPT_META_DESCRIPTION,
      EXAMPLE.title,
      EXAMPLE.text,
      OTHER_WAYS_TEXT,
      CONTROLS_TEXT,
      USES_TEXT,
      ...USES.map(({ text }) => text),
      ...CONTROLS.map(({ text }) => text),
      ...FACTS.map(({ text }) => text),
    ];
    for (const text of texts) {
      expect(text).not.toMatch(FORBIDDEN_CLAIMS);
      expect(text).not.toMatch(
        /on your own terms|sandbox-first|seamless|powerful|blazing|enterprise/i,
      );
    }
  });

  test.each([
    "100% compatible with Vitest.",
    "It is 100 % compatible.",
    "The runner is exactly compatible.",
    "It is fully compatible with Vitest.",
    "A complete drop-in for Vitest.",
    "It is much faster than Vitest on every suite.",
    "The runner beats Vitest on wall-clock.",
    "It outruns\nVitest.",
    "A runner snappier  than Vitest.",
  ])("a forbidden claim is found: %s", (claim) => {
    expect(claim).toMatch(FORBIDDEN_CLAIMS);
  });

  test.each([
    "Vitest is the semantics oracle for this runner.",
    "Compatibility is a direction, not a finished claim.",
    "About 90 tests exercise the matchers.",
  ])("what may be said is not: %s", (claim) => {
    expect(claim).not.toMatch(FORBIDDEN_CLAIMS);
  });

  // CONTRIBUTING.md, "How we describe GocciaScript".
  test("embedding comes first, and the agents' sandbox is one host", () => {
    expect(GOCCIASCRIPT_SUMMARY).toMatch(
      /engine to embed.+The host adds functions.+chooses.+sandbox mode.+AI agents.+example of a host/,
    );
    // On the home page it is one of the things to build, and the last.
    const { steps, ...example } = EXAMPLE;
    for (const text of [
      HOME_TITLE,
      HOME_INTRO,
      example.title,
      example.text,
      OTHER_WAYS_TEXT,
      CONTROLS_TEXT,
      ...steps.map(({ step }) => step),
      ...CONTROLS.map(({ text }) => text),
      USES_TEXT,
      ...USES.slice(0, -1).flatMap(({ title, text }) => [title, text]),
    ])
      expect(text).not.toMatch(/agent|sandbox/i);
  });

  test("Node.js compatibility is a rule, never a non-goal", async () => {
    expect(fact("Node.js and the web")).toMatch(
      /when it fits the project and no package can provide it.+same rule covers CommonJS/,
    );
    for (const text of [
      await questions(),
      GOCCIASCRIPT_SUMMARY,
      ...FACTS.map(({ text }) => text),
    ])
      expect(text).not.toMatch(
        /non-goal|(?:not|neither) (?:a )?(?:complete )?Node|allow-import|bundler/i,
      );
  });
});

test("every page of the site a link of the home page names is there", () => {
  for (const target of [
    EXAMPLE.link.href,
    ...CONTROLS.flatMap(({ links }) => links.map((one) => one.href)),
    ...USES.flatMap(({ links = [] }) =>
      links.map(({ href }) => href).filter((href) => href.startsWith("/")),
    ),
    ...FACTS.map(({ docs }) => docs),
    ...MOVED_SECTIONS.values(),
  ]) {
    const [page] = target.slice(1).split("#");
    expect(resolveMarkdownRoute(page.split("/")), target).not.toBeNull();
  }
});

test("each thing to build has its clip and the clip's picture", async () => {
  for (const { id } of USES)
    for (const kind of ["mp4", "webp"]) {
      const file = path.join(
        import.meta.dir,
        `../../public/home/${id}.${kind}`,
      );
      expect(await Bun.file(file).exists(), file).toBe(true);
    }
});

/** Each `id` the home page had before its redesign. */
const OLD_SECTIONS = [
  "evidence",
  "design-principles",
  "recommended-profile",
  "runtime-globals",
  "native-platform",
  "compiler-pipeline",
  "faq",
];

test("an old link to a part of the home page still leads there", async () => {
  const home = await Bun.file(
    path.join(import.meta.dir, "../components/home.tsx"),
  ).text();
  for (const id of OLD_SECTIONS)
    expect(MOVED_SECTIONS.has(id) || home.includes(`id="${id}"`), id).toBe(
      true,
    );
});

test("names no engine setting that was removed", async () => {
  const texts = [
    "../../../VISION.md",
    "../../../CONTEXT.md",
    "../../../docs/questions.md",
    "../lib/positioning.ts",
    "../lib/agent-discovery.ts",
    "../lib/home.ts",
    "../lib/site-markdown.ts",
  ];
  for (const text of texts)
    expect(await Bun.file(path.join(import.meta.dir, text)).text()).not.toMatch(
      /EnableEval|EnableShadowRealm|Engine\.Compatibility|FunctionConstructor\.Enabled/,
    );
});
