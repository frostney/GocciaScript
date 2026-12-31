import { describe, expect, test } from "bun:test";
import { existsSync, readdirSync, readFileSync } from "node:fs";
import path from "node:path";
import { renderToStaticMarkup } from "react-dom/server";
import { buildSitemap } from "@/app/sitemap";
import { Examples } from "@/components/examples";
import { buildLlmsTxt } from "@/lib/agent-discovery";
import {
  commandOnWindows,
  FIRST_ON_MACHINE,
  outputText,
  runsInPage,
} from "@/lib/example-text";
import {
  EXAMPLE_PROGRAMS,
  EXAMPLES_INTRO,
  whyOnlyShown,
} from "@/lib/examples-page";
import { createSiteMarkdown, fence } from "@/lib/site-markdown";
import { expectCodeMarked } from "./unmarked-code";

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

test("a file for the page only takes the place of one of the example", () => {
  for (const { id, files, page, pageFilesUrl } of EXAMPLE_PROGRAMS) {
    const names = files.map(({ name }) => name);
    for (const [name, other] of Object.entries(page?.instead ?? {})) {
      expect(names).toContain(name);
      // A visitor who takes the folder has no use for it.
      expect(names).not.toContain(other);
      expect(pageFilesUrl).toBe(`/examples/${id}.page.json`);
    }
  }
});

test("an example that needs a later version says so, and has no Run button", () => {
  const engine = {
    version: "0.23.0",
    module: { url: "/GocciaRunner.wasm" },
    testModule: { url: "/GocciaTestRunner.wasm" },
  };
  const html = renderToStaticMarkup(<Examples engine={engine} />);
  const waiting = EXAMPLE_PROGRAMS.filter((one) => one.page?.from === "0.24.0");
  expect(html.split("once the page has GocciaScript 0.24.0")).toHaveLength(
    waiting.length + 1,
  );
  expect(html.split(">Run<")).toHaveLength(
    EXAMPLE_PROGRAMS.length - waiting.length + 1,
  );
  for (const one of waiting) {
    expect(whyOnlyShown(one, "0.24.0")).toBeUndefined();
    expect(whyOnlyShown(one, "v1.0.0")).toBeUndefined();
    expect(whyOnlyShown(one, "0.23.9")).toBeString();
  }
});

test("a page without an engine says why it has no Run button", () => {
  const html = renderToStaticMarkup(<Examples engine={null} />);
  expect(
    html.split("the page has no engine that runs in a browser"),
  ).toHaveLength(EXAMPLE_PROGRAMS.length + 1);
});

test("the commands for Windows are programs, not PowerShell's own", () => {
  expect(commandOnWindows("curl -i http://localhost:8787/")).toStartWith(
    "curl.exe -i",
  );
  for (const { setup, getOnWindows } of EXAMPLE_PROGRAMS) {
    if (setup?.startsWith("npm "))
      expect(getOnWindows).toEndWith(`\nnpm.cmd ${setup.slice(4)}`);
    expect(getOnWindows).not.toMatch(/^(curl|npm) /m);
  }
});

test("an example that names no version runs in every one", () => {
  const [example] = EXAMPLE_PROGRAMS.filter(({ page }) => !page?.from);
  expect(whyOnlyShown(example, "nightly")).toBeUndefined();
});

test("the panel names where a run's downloads come from", () => {
  const run = (command: string) => ({ command, output: [] });
  expect(runsInPage([run("GocciaRunner a.ts")], 2_097_152)).toBe(
    "Press Run to run it in your browser. The first run downloads 2.00 MB.",
  );
  const both = [
    run("GocciaRunner a.ts --allow-net=esm.sh --no-ansi"),
    run("GocciaRunner b.ts --allow-net=esm.sh,npm.im"),
  ];
  expect(runsInPage(both, 1024)).toBe(
    "Press Run to run it in your browser. The first run downloads 1.0 KB, and packages from esm.sh and npm.im.",
  );
  expect(runsInPage(both)).toBe("Press Run to run it in your browser.");
});

test("what is different in a browser shows its code as code", () => {
  const engine = { version: "nightly", module: { url: "/GocciaRunner.wasm" } };
  const html = renderToStaticMarkup(<Examples engine={engine} />);
  const inPlace = EXAMPLE_PROGRAMS.flatMap(({ page }) =>
    Object.values(page?.instead ?? {}),
  );
  expect(inPlace).toContain("tcp.page.ts");
  const shown = [...html.matchAll(/<code[^>]*>(\w+\.page\.ts)<\/code>/g)];
  expect(shown.map(([, file]) => file)).toEqual(inPlace);
  expect(html.includes(".page.ts`")).toBe(false);
});

test("the panels' texts have their code marked", () => {
  const texts = EXAMPLE_PROGRAMS.flatMap((one) => [
    one.page?.note ?? "",
    whyOnlyShown(one, undefined) ?? "",
    whyOnlyShown(one, "0.1.0") ?? "",
    runsInPage(one.runs, 1024),
  ]);
  for (const text of [EXAMPLES_INTRO, FIRST_ON_MACHINE, ...texts])
    expectCodeMarked(text);
});

describe("the page", () => {
  const html = renderToStaticMarkup(<Examples engine={null} />);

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
  for (const {
    title,
    text,
    get,
    getOnWindows,
    files,
    runs,
  } of EXAMPLE_PROGRAMS) {
    for (const part of [title, text, get, getOnWindows])
      expect(markdown).toContain(part);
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
