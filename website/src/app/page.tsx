import type { Metadata } from "next";
import { Home } from "@/components/home";
import { fetchLatestRelease } from "@/lib/github";
import { homeFigures } from "@/lib/home-figures";
import { loadPerformanceView } from "@/lib/performance-view";
import { buildHomeStructuredData } from "@/lib/positioning";
import { getSiteUrl } from "@/lib/site-url";
import {
  latestTest262Summary,
  loadTest262DashboardData,
} from "@/lib/test262-dashboard";

export const metadata: Metadata = {
  alternates: { canonical: "/" },
  openGraph: { url: "/" },
};

/** Rendered per request, as the other pages with results are: their data is
 *  cached between requests, and reading it while the site is built takes longer
 *  than the minute a page has there. */
export const dynamic = "force-dynamic";

export default async function HomePage() {
  const [release, test262, performance] = await Promise.all([
    fetchLatestRelease(),
    loadTest262DashboardData(),
    loadPerformanceView(),
  ]);
  const structuredData = JSON.stringify(
    buildHomeStructuredData(getSiteUrl()),
  ).replace(/</g, "\\u003c");
  return (
    <>
      <script
        type="application/ld+json"
        // biome-ignore lint/security/noDangerouslySetInnerHtml: Next.js recommends this JSON-LD pattern; the server-owned payload escapes "<" above.
        dangerouslySetInnerHTML={{ __html: structuredData }}
      />
      <Home
        release={release}
        figures={homeFigures(
          latestTest262Summary(test262),
          performance.suites.awfy,
        )}
      />
    </>
  );
}
