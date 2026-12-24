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
    expect(fact("Node.js and the web")).toContain("does not load CommonJS");
  });

  test("no text rounds a pass rate or uses the wording of an advert", () => {
    const texts = [
      GOCCIASCRIPT_SUMMARY,
      GOCCIASCRIPT_META_DESCRIPTION,
      SANDBOX.title,
      SANDBOX.text,
      LANGUAGE.title,
      LANGUAGE.files,
      ...CONTROLS.map(({ text }) => text),
      ...FACTS.map(({ text }) => text),
    ];
    for (const text of texts) {
      expect(text).not.toMatch(/\d\s*%/);
      expect(text).not.toMatch(
        /on your own terms|sandbox-first|seamless|powerful|blazing|enterprise|fully compatible/i,
      );
    }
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
