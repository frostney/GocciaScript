import { describe, expect, test } from "bun:test";
import { readdirSync, readFileSync } from "node:fs";
import { join, resolve } from "node:path";
import type { List, Root } from "mdast";
import { fromMarkdown } from "mdast-util-from-markdown";
import {
  adrReadmeRoot,
  insertAdrIndex,
  remarkAdrIndex,
} from "@/lib/remark-adr-index";
import { adrIndexMarkdown } from "../../../scripts/lib/adr-index";

const REPO_ROOT = resolve(import.meta.dir, "../../..");
const README = join(REPO_ROOT, "docs/adr/README.md");

function linkTargets(list: List): string[] {
  return list.children.map((item) => {
    const paragraph = item.children[0];
    const link =
      paragraph?.type === "paragraph" ? paragraph.children[0] : undefined;
    if (link?.type !== "link") throw new Error("an index entry is not a link");
    return link.url;
  });
}

describe("ADR index page", () => {
  test("applies to the ADR index only", () => {
    expect(adrReadmeRoot(README)).toBe(REPO_ROOT);
    expect(adrReadmeRoot("C:\\repo\\docs\\adr\\README.md")).toBe("C:\\repo");
    expect(adrReadmeRoot(join(REPO_ROOT, "README.md"))).toBeUndefined();
    expect(
      adrReadmeRoot(join(REPO_ROOT, "docs/adr/0001-x.md")),
    ).toBeUndefined();
    expect(adrReadmeRoot(undefined)).toBeUndefined();
  });

  test("lists every ADR file once, in number order, at the end of Records", () => {
    const tree = fromMarkdown(readFileSync(README, "utf8"));
    const before = tree.children.length;
    insertAdrIndex(tree, REPO_ROOT);

    expect(tree.children.length).toBe(before + 1);
    const list = tree.children.at(-1);
    if (list?.type !== "list") throw new Error("the list is not last");

    const files = readdirSync(join(REPO_ROOT, "docs/adr"))
      .filter((name) => /^\d{4,}-.+\.md$/.test(name))
      .sort();
    expect(linkTargets(list)).toEqual(files);
    expect(adrIndexMarkdown(REPO_ROOT).split("\n").length - 1).toBe(
      files.length,
    );
  });

  test("ends the Records section, before a later section", () => {
    const tree = fromMarkdown(
      "# ADRs\n\n## Records\n\nIntro.\n\n## Later\n\nText.\n",
    );
    insertAdrIndex(tree, REPO_ROOT);
    const later = tree.children.findIndex(
      (node) =>
        node.type === "heading" &&
        node.depth === 2 &&
        node !== tree.children[1],
    );
    expect(tree.children[later - 1]?.type).toBe("list");
    expect(tree.children[2]?.type).toBe("paragraph");
  });

  test("refuses an ADR index without a Records section", () => {
    const tree: Root = fromMarkdown("# ADRs\n\n## Numbering\n");
    expect(() => remarkAdrIndex()(tree, { path: README, data: {} })).toThrow(
      'has no "## Records" section',
    );
  });

  test("leaves other pages alone", () => {
    const tree: Root = fromMarkdown("# Language\n\n## Records\n");
    remarkAdrIndex()(tree, {
      path: join(REPO_ROOT, "docs/language.md"),
      data: {},
    });
    expect(tree.children.map((node) => node.type)).toEqual([
      "heading",
      "heading",
    ]);
  });
});
