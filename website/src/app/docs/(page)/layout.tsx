import { VStack } from "@astryxdesign/core/VStack";
import type { ReactNode } from "react";
import { DocsMenu, DocsNav } from "@/components/docs-nav";
import { DocsSearchButton } from "@/components/docs-search-button";
import { docsParts } from "@/lib/docs-source";

/** The search and the list of pages beside the page, or above it on a narrow
 *  screen. Moving
 *  from page to page keeps it, and where it was scrolled to. */
export default function DocsLayout({ children }: { children: ReactNode }) {
  const parts = docsParts().map(({ title, groups }) => ({
    title,
    groups: groups.map(({ title, links }) => ({
      title,
      links: links.map(({ href, title }) => ({ href, title })),
    })),
  }));
  return (
    <VStack className="container docs-shell">
      <VStack className="docs-side" gap={4}>
        <DocsSearchButton width="100%" />
        <DocsMenu parts={parts} />
        <DocsNav parts={parts} />
      </VStack>
      {children}
    </VStack>
  );
}
