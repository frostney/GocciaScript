import { Outline } from "@astryxdesign/core/Outline";
import { VStack } from "@astryxdesign/core/VStack";
import type { Metadata } from "next";
import { notFound } from "next/navigation";
import { docsMdxComponents, textContent } from "@/components/docs-mdx";
import { DocsMovedAnchors } from "@/components/docs-moved-anchors";
import { DocsPager } from "@/components/docs-pager";
import { DOCS_MOVED } from "@/lib/docs-moved";
import {
  docsPageDescription,
  docsPageTitle,
  docsSource,
} from "@/lib/docs-source";

type Props = { params: Promise<{ slug: string }> };

export function generateStaticParams() {
  return docsSource.getPages().map(({ slugs: [slug] }) => ({ slug }));
}

export async function generateMetadata({ params }: Props): Promise<Metadata> {
  const { slug } = await params;
  const page = docsSource.getPage([slug]);
  if (!page) return { title: "Docs" };

  const title = docsPageTitle(page);
  const description = docsPageDescription(page);
  return {
    title: `${title} · Docs`,
    description,
    alternates: { canonical: page.url },
    openGraph: {
      title: `${title} · Docs · GocciaScript`,
      description,
      url: page.url,
    },
    twitter: { title: `${title} · Docs · GocciaScript`, description },
  };
}

export default async function DocsPage({ params }: Props) {
  const { slug } = await params;
  const page = docsSource.getPage([slug]);
  if (!page) notFound();

  const Content = page.data.body;
  // The first heading is the page's title, at the top of the page.
  const outline = page.data.toc
    .filter(({ depth }) => depth > 1)
    .map(({ url, title, depth }) => ({
      id: url.replace(/^#/, ""),
      label: textContent(title),
      level: depth,
    }));

  return (
    <>
      {DOCS_MOVED[slug] && <DocsMovedAnchors moved={DOCS_MOVED[slug]} />}
      <VStack maxWidth="72ch" gap={10}>
        <VStack as="article" className="docs-prose">
          <Content components={docsMdxComponents(page)} />
        </VStack>
        <DocsPager page={page} />
      </VStack>
      {outline.length > 0 && (
        <VStack className="docs-outline">
          <Outline label="On this page" items={outline} density="compact" />
        </VStack>
      )}
    </>
  );
}
