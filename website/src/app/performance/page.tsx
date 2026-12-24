import type { Metadata } from "next";
import { Performance } from "@/components/performance";
import { loadPerformanceView } from "@/lib/performance-view";

const title = "Performance";
const description =
  "How fast GocciaScript runs next to QuickJS, Node.js and JavaScriptCore, with its JIT and with the interpreter alone. Measured on Linux x64 with Are We Fast Yet and JetStream 3.";

export const metadata: Metadata = {
  title,
  description,
  alternates: { canonical: "/performance" },
  openGraph: {
    title: `${title} · GocciaScript`,
    description,
    url: "/performance",
  },
  twitter: { title: `${title} · GocciaScript`, description },
};

export default async function PerformancePage({
  searchParams,
}: PageProps<"/performance">) {
  const { suite, cpu } = await searchParams;
  return (
    <Performance
      view={await loadPerformanceView()}
      suite={suite === "jetstream" ? "jetstream" : "awfy"}
      cpu={typeof cpu === "string" ? cpu : undefined}
    />
  );
}
