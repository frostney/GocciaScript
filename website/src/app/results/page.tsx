import type { Metadata } from "next";
import { Results } from "@/components/results";
import { loadCheckResults } from "@/lib/check-runs";
import { loadPerformanceView } from "@/lib/performance-view";
import { loadTest262DashboardData } from "@/lib/test262-dashboard";

export const dynamic = "force-dynamic";

const title = "Results";
const description =
  "What GocciaScript is tested on and how the latest runs went: test262 conformance, speed next to QuickJS, and the checks on every change, every day and every week.";

export const metadata: Metadata = {
  title,
  description,
  alternates: { canonical: "/results" },
  openGraph: {
    title: `${title} · GocciaScript`,
    description,
    url: "/results",
  },
  twitter: { title: `${title} · GocciaScript`, description },
};

export default async function ResultsPage() {
  const [test262, performance, checks] = await Promise.all([
    loadTest262DashboardData(),
    loadPerformanceView(),
    loadCheckResults(),
  ]);
  return (
    <Results test262={test262} performance={performance} checks={checks} />
  );
}
