import type { Metadata } from "next";
import { DocsIndex } from "@/components/docs-index";
import { DOCS_DESCRIPTION, DOCS_TITLE } from "@/lib/docs-source";

export const metadata: Metadata = {
  title: DOCS_TITLE,
  description: DOCS_DESCRIPTION,
  alternates: { canonical: "/docs" },
  openGraph: {
    title: `${DOCS_TITLE} · GocciaScript`,
    description: DOCS_DESCRIPTION,
    url: "/docs",
  },
  twitter: {
    title: `${DOCS_TITLE} · GocciaScript`,
    description: DOCS_DESCRIPTION,
  },
};

export default function DocsIndexPage() {
  return <DocsIndex />;
}
