import type { Metadata } from "next";
import { Snippets } from "@/components/snippets";
import { SNIPPETS_DESCRIPTION, SNIPPETS_TITLE } from "@/lib/snippets";

const SHARED = {
  title: `${SNIPPETS_TITLE} · GocciaScript`,
  description: SNIPPETS_DESCRIPTION,
};

export const metadata: Metadata = {
  title: SNIPPETS_TITLE,
  description: SNIPPETS_DESCRIPTION,
  alternates: { canonical: "/snippets" },
  openGraph: { ...SHARED, url: "/snippets" },
  twitter: SHARED,
};

export default function SnippetsPage() {
  return <Snippets />;
}
