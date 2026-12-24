import { describe, expect, test } from "bun:test";
import { existsSync } from "node:fs";
import { fileURLToPath } from "node:url";
import type { ReactElement } from "react";
import { DocsIndex } from "@/components/docs-index";
import { DocsMovedAnchors } from "@/components/docs-moved-anchors";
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
});
