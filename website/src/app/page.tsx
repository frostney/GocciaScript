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

/** The page is built once and renewed in the background after this many
 *  seconds, which is how long its test262 and benchmark data is kept too. Its
 *  text does not depend on the request, so no visitor waits for the data. */
export const revalidate = 900;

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
