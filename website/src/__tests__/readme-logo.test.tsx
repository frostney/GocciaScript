import { expect, test } from "bun:test";
import { readFileSync } from "node:fs";
import path from "node:path";
import { renderToStaticMarkup } from "react-dom/server";
import { docsMdxComponents } from "@/components/docs-mdx";
import type { DocsPage } from "@/lib/docs-source";
import { linkServedLogo } from "@/lib/readme-logo";

const README = readFileSync(
  path.join(import.meta.dir, "../../../README.md"),
  "utf8",
);
const picture = README.match(/<picture>[\s\S]*?<\/picture>/)?.[0] ?? "";

test("the Markdown view of the README links the served logo", () => {
  const markdown = linkServedLogo(README, "README.md");
  expect(markdown).toContain("![GocciaScript logo](/logo.png)");
  expect(markdown).not.toContain("<picture>");
  expect(linkServedLogo(picture, "docs/other.md")).toBe(picture);
});

test("the docs index draws the site's mark for the README's logo", () => {
  const alt = picture.match(/!\[([^\]]+)\]/)?.[1];
  const { img: Img } = docsMdxComponents({ path: "README.md" } as DocsPage);
  const html = renderToStaticMarkup(<Img src="./logo.svg" alt={alt} />);
  expect(html).toContain('role="img" aria-label="GocciaScript logo"');
  expect(html).toContain("<svg");
  expect(html).not.toContain("<img");
});
