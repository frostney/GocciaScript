import { defineConfig, defineDocs } from "fumadocs-mdx/config";
import { z } from "zod";
import { docsImageOptions } from "./src/lib/docs-image-options";
import { remarkAdrIndex } from "./src/lib/remark-adr-index";

function titleFromMarkdown(source: string, path: string): string {
  const heading = source.match(/^#\s+(.+)$/m)?.[1]?.trim();
  if (heading) {
    return heading
      .replace(/\[([^\]]+)\]\([^)]*\)/g, "$1")
      .replace(/[*_`]/g, "");
  }
  return (
    path
      .replace(/(?:^|\/)README\.md$/i, "")
      .replace(/\.mdx?$/i, "")
      .split("/")
      .at(-1)
      ?.replace(/[-_]+/g, " ") ?? "GocciaScript"
  );
}

export const docs = defineDocs({
  // The repository Markdown is the source of truth. Fumadocs compiles it in
  // place, so the website no longer needs a copied content tree.
  //
  // The collection's directory is `docs/`, not the repository root: in
  // development Fumadocs watches every file below a collection's directory,
  // whatever `files` says, and with the root that was every file in the
  // repository, `website/node_modules` included (#3055).
  // `scripts/check-docs-watch.ts` checks what that watcher is asked to watch.
  dir: "../docs",
  docs: {
    // The repository's README.md is the docs index page. It is one level
    // above the collection's directory, so its pattern leaves the directory,
    // and `src/lib/docs-source.ts` gives every page its path from the
    // repository root again.
    files: ["../README.md", "**/*.md"],
    // Existing docs use their first H1 as the title. Adapt that convention at
    // the collection boundary rather than adding website-only frontmatter to
    // every repository document.
    schema: ({ source, path }) =>
      z
        .object({
          title: z.string().optional(),
          description: z.string().optional(),
        })
        .transform((frontmatter) => ({
          ...frontmatter,
          title: frontmatter.title ?? titleFromMarkdown(source, path),
        })),
    lastModified: true,
    postprocess: {
      includeProcessedMarkdown: true,
    },
  },
  // There are no Fumadocs ordering files in the repository. Narrowing the
  // meta glob keeps the collection from treating any other JSON or YAML file
  // under `docs/` as documentation metadata.
  meta: {
    files: ["**/meta.json"],
  },
});

export default defineConfig({
  mdxOptions: {
    // The ADR index's list is generated from the ADR files rather than
    // committed (docs/adr/README.md#records).
    remarkPlugins: [remarkAdrIndex],
    // Reading an external image's size is a request to its host while the
    // site builds; a host that is slow, down or refusing must not fail or
    // stall the build (#2807, src/lib/docs-image-options.ts).
    remarkImageOptions: docsImageOptions,
  },
});
