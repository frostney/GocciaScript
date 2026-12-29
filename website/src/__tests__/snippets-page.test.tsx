import { describe, expect, test } from "bun:test";
import { readdirSync, readFileSync } from "node:fs";
import path from "node:path";
import { renderToStaticMarkup } from "react-dom/server";
import { buildSitemap } from "@/app/sitemap";
import { Snippets } from "@/components/snippets";
import { buildLlmsTxt } from "@/lib/agent-discovery";
import { outputText } from "@/lib/example-folders";
import { createSiteMarkdown } from "@/lib/site-markdown";
import { SNIPPETS } from "@/lib/snippets";

const FOLDERS = path.join(import.meta.dir, "../../../examples/snippets");
const ids = SNIPPETS.map(({ id }) => id);

test("the page has every folder of examples/snippets, with its files", () => {
  expect(ids.toSorted()).toEqual(readdirSync(FOLDERS).toSorted());
  for (const { id, files } of SNIPPETS)
    for (const { name, text } of files)
      expect(text).toBe(readFileSync(path.join(FOLDERS, id, name), "utf8"));
});

test("a folder to download holds the files of its snippet", () => {
  for (const { id, files } of SNIPPETS) {
    const archive = path.join(
      import.meta.dir,
      `../../public/snippets/${id}.tgz`,
    );
    const { stdout } = Bun.spawnSync(["tar", "-tzf", archive]);
    expect(stdout.toString().trim().split(/\r?\n/)).toEqual(
      files.map(({ name }) => `${id}/${name}`),
    );
  }
});

describe("the page", () => {
  const html = renderToStaticMarkup(<Snippets />);

  test("has one h1 and skips no heading level", () => {
    const levels = [...html.matchAll(/<h([1-6])\b/g)].map((m) => Number(m[1]));
    expect(levels).toEqual([1, ...ids.map(() => 2)]);
  });

  test("gives each snippet the anchor its links use, once", () => {
    for (const id of ids) {
      expect(html.split(` id="${id}"`)).toHaveLength(2);
      expect(html).toContain(`href="#${id}"`);
    }
  });
});

test("the Markdown has every command, file and line of output", async () => {
  const markdown = (await createSiteMarkdown(["snippets"])) ?? "";
  for (const { title, text, get, files, runs } of SNIPPETS) {
    for (const part of [title, text, get]) expect(markdown).toContain(part);
    for (const file of files) expect(markdown).toContain(file.text.trimEnd());
    for (const run of runs.flatMap((one) => [one, ...(one.meanwhile ?? [])])) {
      expect(markdown).toContain(run.command);
      expect(markdown).toContain(run.output.map(outputText).join("\n"));
    }
  }
  // A file with fences of its own is inside a longer one.
  expect(markdown).toMatch(/^`{4,}md$/m);
});

test("the sitemap and llms.txt name the page", () => {
  const url = "https://example.test/snippets";
  expect(
    buildSitemap("https://example.test").map((entry) => entry.url),
  ).toContain(url);
  expect(buildLlmsTxt("https://example.test")).toContain(url);
});
