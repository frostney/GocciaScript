import { describe, expect, test } from "bun:test";
import path from "node:path";
import { buildGocciaApiSkillMd, buildLlmsTxt } from "@/lib/agent-discovery";
import { CONTROLS, LANGUAGE, MOVED_SECTIONS, SANDBOX } from "@/lib/home";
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
  /\d\s*%|\b(?:exact(?:ly)?|fully) compatible\b|\bcomplete drop-in\b|\b(?:faster|quicker) than (?:Vitest|Node)\b|\b(?:outperforms|outpaces|beats) (?:Vitest|Node)\b/i;

const fact = (topic: string) =>
  FACTS.find((entry) => entry.topic === topic)?.text ?? "";

describe("what the site says GocciaScript is", () => {
  test("the page, the metadata and the summary say the same", () => {
    expect(GOCCIASCRIPT_META_DESCRIPTION).toBe(`${HOME_TITLE}. ${HOME_INTRO}`);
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
    expect(fact("Status")).toMatch(
      /in production, and pre-1\.0.+pin a version/,
    );
    expect(fact("Tests")).toContain("not yet a complete replacement");
    expect(fact("TypeScript and JSX")).toContain("does not replace tsc");
    expect(fact("Compilers")).toContain("Delphi support is planned");
    expect(fact("Node.js and the web")).toContain("does not load today");
  });

  test("no text rounds a pass rate or uses the wording of an advert", () => {
    const texts = [
      GOCCIASCRIPT_SUMMARY,
      GOCCIASCRIPT_META_DESCRIPTION,
      SANDBOX.title,
      SANDBOX.text,
      LANGUAGE.title,
      LANGUAGE.text,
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
  ])("a forbidden claim is found: %s", (claim) => {
    expect(claim).toMatch(FORBIDDEN_CLAIMS);
  });

  // CONTRIBUTING.md, "How we describe GocciaScript".
  test("embedding comes first, and the agents' sandbox is one host", () => {
    expect(GOCCIASCRIPT_SUMMARY).toMatch(
      /engine to embed.+The host chooses.+sandbox mode.+AI agents.+example of a host/,
    );
    expect(`${HOME_TITLE} ${HOME_INTRO}`).not.toMatch(/agent|sandbox/i);
  });

  test("Node.js compatibility is a rule, never a non-goal", () => {
    expect(fact("Node.js and the web")).toMatch(
      /when it fits the project and no package can provide it.+same rule covers CommonJS/,
    );
    for (const text of [GOCCIASCRIPT_SUMMARY, ...FACTS.map(({ text }) => text)])
      expect(text).not.toMatch(
        /non-goal|(?:not|neither) (?:a )?(?:complete )?Node|allow-import|bundler/i,
      );
  });
});

test("every docs page a link of the home page names is there", () => {
  for (const target of [
    LANGUAGE.link.href,
    ...FACTS.map(({ docs }) => docs),
    ...Object.values(MOVED_SECTIONS),
  ]) {
    const [page] = target.slice(1).split("#");
    expect(resolveMarkdownRoute(page.split("/")), target).not.toBeNull();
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
    expect(id in MOVED_SECTIONS || home.includes(`id="${id}"`), id).toBe(true);
});

test("names no engine setting that was removed", async () => {
  const texts = [
    "../../../VISION.md",
    "../../../CONTEXT.md",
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
