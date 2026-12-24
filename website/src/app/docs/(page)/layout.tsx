import { VStack } from "@astryxdesign/core/VStack";
import type { ReactNode } from "react";
import { DocsMenu, DocsNav } from "@/components/docs-nav";
import { docsParts } from "@/lib/docs-source";

/** The list of pages beside the page, or above it on a narrow screen. Moving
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
      <VStack className="docs-side">
        <DocsNav parts={parts} />
      </VStack>
      <DocsMenu parts={parts} />
      {children}
    </VStack>
  );
}
