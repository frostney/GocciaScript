import type { Metadata } from "next";
import { Examples } from "@/components/examples";
import { EXAMPLES_DESCRIPTION, EXAMPLES_TITLE } from "@/lib/examples-page";
import { pageEngine } from "@/lib/page-engine";

const SHARED = {
  title: `${EXAMPLES_TITLE} · GocciaScript`,
  description: EXAMPLES_DESCRIPTION,
};

export const metadata: Metadata = {
  title: EXAMPLES_TITLE,
  description: EXAMPLES_DESCRIPTION,
  alternates: { canonical: "/examples" },
  openGraph: { ...SHARED, url: "/examples" },
  twitter: SHARED,
};

export default function ExamplesPage() {
  return <Examples engine={pageEngine()} />;
}
