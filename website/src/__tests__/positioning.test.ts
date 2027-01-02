import { describe, expect, test } from "bun:test";
import { existsSync } from "node:fs";
import path from "node:path";
import { buildGocciaApiSkillMd, buildLlmsTxt } from "@/lib/agent-discovery";
import { GITHUB_REPO_URL } from "@/lib/github";
import {
  CONTROLS,
  CONTROLS_TEXT,
  EXAMPLE,
  MOVED_SECTIONS,
  OTHER_WAYS_TEXT,
  USE_GROUPS,
  USES,
  USES_TEXT,
} from "@/lib/home";
import { homeFigures } from "@/lib/home-figures";
import { linksIn } from "@/lib/inline-text";
import {
  buildHomeStructuredData,
  FACTS,
  GOCCIASCRIPT_META_DESCRIPTION,
  GOCCIASCRIPT_SUMMARY,
  HOME_INTRO,
  HOME_TITLE,
} from "@/lib/positioning";
import { OTHER_INSTALLS } from "@/lib/release-text";
import { resolveMarkdownRoute } from "@/lib/site-markdown";

const REPOSITORY = path.join(import.meta.dir, "../../..");

/** What no text may claim about how compatible or how fast it is. */
const FORBIDDEN_CLAIMS =
  /\d\s*%|\b(?:exact(?:ly)?|fully)\s+compatible\b|\bcomplete\s+drop-in\b|\b(?:faster|quicker|speedier|snappier)\s+than\s+(?:Vitest|Node)\b|\b(?:outperforms|outpaces|outruns|beats)\s+(?:Vitest|Node)\b/i;

/** The page of the docs with the answers that Home had. */
const questions = () =>
  Bun.file(path.join(REPOSITORY, "docs/questions.md")).text();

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
      /core ECMAScript.+strict and in non-strict.+off by default.+No setting installs `eval`/,
    );
    expect(fact("TypeScript and JSX")).toMatch(
      /TC39 Type Annotations.+`--strict-types`, the engine checks the types it supports while the script runs/,
    );
    expect(fact("Node.js and the web")).toMatch(
      /node:async_hooks.+`fs` module over a virtual filesystem/,
    );
    expect(fact("Tests")).toContain("missing function throws an error");
    expect(fact("Status")).toMatch(
      /in production.+still pre-1\.0.+pin a version/,
    );
    expect(fact("Tests")).toContain("isn't a complete replacement");
    expect(fact("TypeScript and JSX")).toContain("doesn't replace `tsc`");
    expect(fact("Compilers")).toContain("Delphi support is planned");
    expect(fact("Node.js and the web")).toContain("doesn't load today");
  });

  test("no text rounds a pass rate or uses the wording of an advert", async () => {
    const texts = [
      await questions(),
      GOCCIASCRIPT_SUMMARY,
      GOCCIASCRIPT_META_DESCRIPTION,
      EXAMPLE.title,
      ...EXAMPLE.languages.map(({ text }) => text),
      OTHER_WAYS_TEXT,
      CONTROLS_TEXT,
      USES_TEXT,
      ...USE_GROUPS.map(({ text }) => text),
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
      /engine to embed.+Free Pascal.+shared library.+add your own functions.+choose.+sandbox mode.+AI agents.+example of what you can build/,
    );
    // On the home page it is one of the things to build, and the last.
    for (const text of [
      HOME_TITLE,
      HOME_INTRO,
      EXAMPLE.title,
      ...EXAMPLE.languages.map(({ text }) => text),
      OTHER_WAYS_TEXT,
      CONTROLS_TEXT,
      ...EXAMPLE.steps.map(({ title }) => title),
      ...CONTROLS.map(({ text }) => text),
      USES_TEXT,
      ...USE_GROUPS.filter(({ id }) => id !== "agents").flatMap((group) =>
        [group, ...group.uses].flatMap(({ title, text }) => [title, text]),
      ),
    ])
      expect(text).not.toMatch(/agent|sandbox/i);
  });

  test("Node.js compatibility is a rule, never a non-goal", async () => {
    expect(fact("Node.js and the web")).toMatch(
      /when it fits the project and no package can provide it.+goes for CommonJS too/,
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
    ...[
      ...EXAMPLE.languages.map(({ text }) => text),
      OTHER_INSTALLS,
      ...CONTROLS.map(({ more }) => more),
      ...USES.map(({ text }) => text),
      ...homeFigures(null, null).map(({ text }) => text),
    ]
      .flatMap(linksIn)
      .filter((href) => href.startsWith("/")),
    ...FACTS.map(({ docs }) => docs),
    ...MOVED_SECTIONS.values(),
  ]) {
    const [page] = target.slice(1).split("#");
    expect(resolveMarkdownRoute(page.split("/")), target).not.toBeNull();
  }
});

test("each program a thing to build links to is in the repository", () => {
  const programs = USES.flatMap(({ text }) => linksIn(text)).flatMap((href) => {
    if (href.startsWith("/examples#"))
      return href.replace("/examples#", "examples/");
    const onMain = `${GITHUB_REPO_URL}/tree/main/`;
    return href.startsWith(onMain) ? href.slice(onMain.length) : [];
  });
  expect(programs.length).toBeGreaterThan(0);
  for (const folder of programs) {
    const file = path.join(REPOSITORY, folder, "example.json");
    expect(existsSync(file), folder).toBe(true);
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
