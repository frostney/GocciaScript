import { describe, expect, test } from "bun:test";
import { evaluate } from "@mdx-js/mdx";
import { applyMdxPreset } from "fumadocs-mdx/config";
import * as runtime from "react/jsx-runtime";
import { renderToStaticMarkup } from "react-dom/server";
import { docsMdxComponents } from "@/components/docs-mdx";
import type { DocsPage } from "@/lib/docs-source";
import sourceConfig from "../../source.config";

/** Fences go through the site's own Markdown options and components, because
 *  each can drop the language the other needs (#3295). Remark plugins are left
 *  out: of the preset's, only the ones for `npm` fences and `tab=` change a
 *  fence, and the documentation uses neither. */
async function render(markdown: string): Promise<string> {
  const options = sourceConfig.mdxOptions;
  if (!options || typeof options === "function") {
    throw new Error("source.config.ts sets no MDX options object");
  }
  const { rehypePlugins } = await applyMdxPreset(options)("bundler");
  const { default: Content } = await evaluate(markdown, {
    ...runtime,
    format: "md",
    rehypePlugins,
  });
  const page = { path: "docs/testing-api.md" } as DocsPage;
  return renderToStaticMarkup(<Content components={docsMdxComponents(page)} />);
}

describe("a fence in the documentation", () => {
  test("is a code block in its language, with a label", async () => {
    const html = await render("```javascript\nconst price = 2.5;\n```\n");
    expect(html).toContain('data-language="javascript"');
    expect(html).toContain(">javascript<");
  });

  test("goes to the diagram component when it holds Mermaid", async () => {
    const html = await render("```mermaid\ngraph LR\n  A --> B\n```\n");
    expect(html).toContain("mermaid-block");
  });
});
