import { loader } from "fumadocs-core/source";
import { docs } from "../../.source/server";

function slugsFromRepositoryPath(file: { path: string }): string[] {
  if (file.path === "README.md") return [];

  const relative = file.path.replace(/^docs\//, "").replace(/\.mdx?$/i, "");
  const segments = relative.split("/");

  // Keep the site's established flat URLs while deriving them mechanically
  // from the source tree: docs/contributing/workflow.md becomes
  // /docs/contributing-workflow and docs/adr/README.md becomes /docs/adr.
  if (segments.at(-1)?.toLowerCase() === "readme") segments.pop();
  return segments.length === 0 ? [] : [segments.join("-")];
}

export const docsSource = loader({
  baseUrl: "/docs",
  // The collection's directory is docs/ (source.config.ts), so its files are
  // named from there: "built-ins.md", and "../README.md" for the repository's
  // README. `baseDir` names each from the repository root instead, as
  // "docs/built-ins.md" and "README.md": the paths the slugs, the links
  // between pages and the navigation groups are written for.
  source: docs.toFumadocsSource({ baseDir: "docs" }),
  slugs: slugsFromRepositoryPath,
});

export type DocsPage = NonNullable<ReturnType<typeof docsSource.getPage>>;

export function docsPageTitle(page: DocsPage): string {
  return page.data.title || "GocciaScript documentation";
}

export function docsPageDescription(page: DocsPage): string {
  return (
    page.data.description ||
    "Reference documentation for GocciaScript — language, built-ins, architecture, and embedding."
  );
}
