import { describe, expect, test } from "bun:test";
import { existsSync } from "node:fs";
import { fileURLToPath } from "node:url";
import type { ReactElement } from "react";
import { DocsIndex } from "@/components/docs-index";
import { DocsMovedAnchors } from "@/components/docs-moved-anchors";
import { DOCS_MOVED, movedTo } from "@/lib/docs-moved";
import { docsSections } from "@/lib/docs-sections";
import { docsSource } from "@/lib/docs-source";
import nextConfig from "../../next.config.mjs";

const REPOSITORY_ROOT = fileURLToPath(new URL("../../../", import.meta.url));

describe("docs redirects", () => {
  test("the removed interpreter page redirects permanently to architecture", async () => {
    const redirects = (await nextConfig.redirects?.()) ?? [];
    const interpreter = redirects.find(
      (redirect) => redirect.source === "/docs/interpreter",
    );

    expect(interpreter).toEqual({
      source: "/docs/interpreter",
      destination: "/docs/architecture",
      permanent: true,
    });
    expect(existsSync(`${REPOSITORY_ROOT}docs/interpreter.md`)).toBe(false);
    expect(existsSync(`${REPOSITORY_ROOT}docs/architecture.md`)).toBe(true);
  });

  test("the README's old name redirects permanently to its page", async () => {
    expect(await nextConfig.redirects?.()).toContainEqual({
      source: "/docs/readme",
      destination: "/docs/overview",
      permanent: true,
    });
    expect(docsSource.getPage(["overview"])?.path).toBe("README.md");
  });

  test("/docs sends a link to a heading of the README on to its page", () => {
    const { children } = DocsIndex().props as { children: ReactElement[] };
    expect(children.map(({ type }) => type)).toContain(DocsMovedAnchors);
  });

  test("a link to a heading that moved to another page finds it there", async () => {
    const hrefs = (await docsSections()).map(({ href }) => href);
    for (const [from, moved] of Object.entries(DOCS_MOVED))
      for (const [anchor, to] of Object.entries(moved)) {
        expect(hrefs).not.toContain(`/docs/${from}#${anchor}`);
        expect(hrefs).toContain(`/docs/${to}#${anchor}`);
      }
  });

  test("a heading that no page took leads nowhere", () => {
    const moved = DOCS_MOVED.embedding;
    expect(movedTo("reading-a-closure", moved)).toBe("raw-values");
    expect(movedTo("no-such-heading", moved)).toBeUndefined();
    // names that every object inherits
    expect(movedTo("constructor", moved)).toBeUndefined();
    expect(movedTo("toString", moved)).toBeUndefined();
    expect(movedTo("installation")).toBe("overview");
  });
});
