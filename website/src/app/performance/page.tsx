import type { Metadata } from "next";
import { PerformanceDashboard } from "@/components/performance-dashboard";
import { loadPerformanceDashboardData } from "@/lib/performance-dashboard";

export const dynamic = "force-dynamic";

const description =
  "How fast GocciaScript's interpreter and its JIT run beside QuickJS, Node.js and JSC on the AWFY and JetStream 3 benchmarks, measured on Linux x64 CI runners.";

export const metadata: Metadata = {
  title: "Performance Barometer",
  description,
  alternates: { canonical: "/performance" },
  openGraph: {
    title: "Performance Barometer · GocciaScript",
    description,
    url: "/performance",
  },
  twitter: {
    title: "Performance Barometer · GocciaScript",
    description,
  },
};

export default async function PerformancePage() {
  const data = await loadPerformanceDashboardData();
  return <PerformanceDashboard data={data} />;
}
