import { describe, expect, test } from "bun:test";
import { existsSync, readdirSync, readFileSync } from "node:fs";
import path from "node:path";
import { renderToStaticMarkup } from "react-dom/server";
import { buildSitemap } from "@/app/sitemap";
import { Examples } from "@/components/examples";
import { buildLlmsTxt } from "@/lib/agent-discovery";
import { outputText } from "@/lib/example-folders";
import { EXAMPLE_PROGRAMS } from "@/lib/examples-page";
import { createSiteMarkdown, fence } from "@/lib/site-markdown";

const FOLDERS = path.join(import.meta.dir, "../../../examples");
const ids = EXAMPLE_PROGRAMS.map(({ id }) => id);

test("the page has every example directly in examples/, with its files", () => {
  const folders = readdirSync(FOLDERS).filter((name) =>
    existsSync(path.join(FOLDERS, name, "example.json")),
  );
  expect(ids.toSorted()).toEqual(folders.toSorted());
  for (const { id, files } of EXAMPLE_PROGRAMS)
    for (const { name, text } of files)
      expect(text).toBe(readFileSync(path.join(FOLDERS, id, name), "utf8"));
});

test("a folder to download holds the files of its example", () => {
  for (const { id, files } of EXAMPLE_PROGRAMS) {
    const archive = path.join(
      import.meta.dir,
      `../../public/examples/${id}.tgz`,
    );
    const { stdout } = Bun.spawnSync(["tar", "-tzf", archive]);
    expect(stdout.toString().trim().split(/\r?\n/)).toEqual(
      files.map(({ name }) => `${id}/${name}`),
    );
  }
});

describe("the page", () => {
  const html = renderToStaticMarkup(<Examples />);

  test("has one h1 and skips no heading level", () => {
    const levels = [...html.matchAll(/<h([1-6])\b/g)].map((m) => Number(m[1]));
    expect(levels).toEqual([1, ...ids.map(() => 2)]);
  });

  test("gives each example the anchor its links use, once", () => {
    for (const id of ids) {
      expect(html.split(` id="${id}"`)).toHaveLength(2);
      expect(html).toContain(`href="#${id}"`);
    }
  });
});

test("the Markdown has every command, file and line of output", async () => {
  const markdown = (await createSiteMarkdown(["examples"])) ?? "";
  for (const { title, text, get, files, runs } of EXAMPLE_PROGRAMS) {
    for (const part of [title, text, get]) expect(markdown).toContain(part);
    for (const file of files) expect(markdown).toContain(file.text.trimEnd());
    for (const run of runs.flatMap((one) => [one, ...(one.meanwhile ?? [])])) {
      expect(markdown).toContain(run.command);
      expect(markdown).toContain(run.output.map(outputText).join("\n"));
    }
  }
});

test("a file with fences of its own is inside a longer one", () => {
  expect(fence("```js\n1\n```", "md")).toBe("````md\n```js\n1\n```\n````");
});

test("the sitemap and llms.txt name the page", () => {
  const url = "https://example.test/examples";
  expect(
    buildSitemap("https://example.test").map((entry) => entry.url),
  ).toContain(url);
  expect(buildLlmsTxt("https://example.test")).toContain(url);
});
