import { defineConfig, defineDocs } from "fumadocs-mdx/config";
import { z } from "zod";
import {
  docsImageOptions,
  remarkExternalImages,
} from "./src/lib/docs-image-options";
import { titleFromMarkdown } from "./src/lib/docs-title";
import { remarkAdrIndex } from "./src/lib/remark-adr-index";
import { remarkDocLinks } from "./src/lib/remark-doc-links";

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
    // The repository's README.md is a page too. It is one level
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
    // committed (docs/adr/README.md#records). External images are sized by
    // `remarkExternalImages` under a time limit, byte cap and linear-time
    // reader rather than Fumadocs' bundled image-size 2.0.2 (#2807, #2905).
    // A link whose text is a file's name shows the page's title instead.
    remarkPlugins: [remarkAdrIndex, remarkExternalImages, remarkDocLinks],
    // Local repository images stay bundled by Fumadocs' image plugin; external
    // fetching is off there so `remarkExternalImages` owns it.
    remarkImageOptions: docsImageOptions,
    // `docs-mdx.tsx` draws code blocks and diagrams from the fence's language,
    // which Fumadocs' highlighter would replace with markup of its own.
    rehypeCodeOptions: false,
  },
});
