import { describe, expect, test } from "bun:test";
import path from "node:path";
import { fromMarkdown } from "mdast-util-from-markdown";
import { plainText, titleFromMarkdown } from "@/lib/docs-title";
import { nameDocLinks, remarkDocLinks } from "@/lib/remark-doc-links";

/** The text of a paragraph of `file` as the site shows it. */
function shown(markdown: string, file = "docs/testing.md"): string {
  const tree = fromMarkdown(markdown);
  nameDocLinks(tree, file, (linked) =>
    linked.startsWith("docs/") ? `<${linked}>` : undefined,
  );
  return plainText(tree);
}

describe("a link whose text is the name of a file", () => {
  test("shows the title of the page it leads to", () => {
    for (const markdown of [
      "[test262.md](test262.md)",
      "[`test262.md`](test262.md#strict-mode)",
      "[docs/test262.md](test262.md)",
      "[docs/test262.md](./test262.md)",
    ])
      expect(shown(markdown)).toBe("<docs/test262.md>");
    expect(shown("[docs/engine](docs/engine/README.md)", "README.md")).toBe(
      "<docs/engine/README.md>",
    );
    expect(shown("[docs/adr/](../adr/)", "docs/engine/design.md")).toBe(
      "<docs/adr/README.md>",
    );
    expect(shown("[0122](0122-a.md)", "docs/adr/README.md")).toBe(
      "<docs/adr/0122-a.md>",
    );
  });

  test("keeps the text its writer chose, and the name of any other file", () => {
    for (const [markdown, text] of [
      ["[Strict mode](test262.md#strict-mode)", "Strict mode"],
      ["[ADR 0122](adr/0122-a.md)", "ADR 0122"],
      ["[spawn.ts](../scripts/test-cli/spawn.ts)", "spawn.ts"],
      ["[testing.md](#testing)", "testing.md"],
      ["[a.md](https://example.test/docs/a.md)", "a.md"],
      ["[2026](test262.md)", "2026"],
    ])
      expect(shown(markdown)).toBe(text);
  });
});

test("the title is the page's own, and README.md keeps its name", () => {
  const tree = fromMarkdown(
    "[built-ins.md](built-ins.md), [README.md](../README.md), [no.md](no.md)",
  );
  const watched: string[] = [];
  remarkDocLinks()(tree, {
    path: path.resolve("../docs/testing.md"),
    data: {
      _compiler: { addDependency: (file: string) => watched.push(file) },
    },
  });
  expect(plainText(tree)).toBe("Built-in Objects, README.md, no.md");
  expect(watched).toEqual([path.resolve("../docs/built-ins.md")]);
});

test("a title is the first heading, without its markup", () => {
  expect(titleFromMarkdown("# `node_modules` and *more*\n\n# B", "a.md")).toBe(
    "node_modules and more",
  );
  expect(titleFromMarkdown("# 0122 - One model", "docs/adr/0122-one.md")).toBe(
    "ADR 0122: One model",
  );
  expect(titleFromMarkdown("no heading", "docs/json-output.md")).toBe(
    "json output",
  );
});
