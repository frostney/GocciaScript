import type { Metadata } from "next";
import { headers } from "next/headers";
import { Landing } from "@/components/landing";
import { fetchLatestRelease } from "@/lib/github";
import { parseAcceptLanguage } from "@/lib/locale";
import { buildHomeStructuredData } from "@/lib/positioning";
import { getSiteUrl } from "@/lib/site-url";
import { test262SummaryCount } from "@/lib/test262-counts";
import {
  latestTest262Summary,
  loadTest262DashboardData,
  test262RunIncludesAnnexB,
} from "@/lib/test262-dashboard";

export const metadata: Metadata = {
  alternates: { canonical: "/" },
  openGraph: { url: "/" },
};

export default async function HomePage() {
  const [release, hdrs, compatibilityData] = await Promise.all([
    fetchLatestRelease(),
    headers(),
    loadTest262DashboardData(),
  ]);
  const locale = parseAcceptLanguage(hdrs.get("accept-language"));
  const summary = latestTest262Summary(compatibilityData);
  // Only the count and the Annex B scope cross into the client component.
  const compatibility = summary
    ? {
        count: test262SummaryCount(summary),
        annexBIncluded: test262RunIncludesAnnexB(summary),
      }
    : null;
  const structuredData = buildHomeStructuredData(getSiteUrl());
  const serializedStructuredData = JSON.stringify(structuredData).replace(
    /</g,
    "\\u003c",
  );
  return (
    <>
      <script
        type="application/ld+json"
        // biome-ignore lint/security/noDangerouslySetInnerHtml: Next.js recommends this JSON-LD pattern; the server-owned payload escapes "<" above.
        dangerouslySetInnerHTML={{ __html: serializedStructuredData }}
      />
      <Landing
        compatibility={compatibility}
        release={release}
        locale={locale}
      />
    </>
  );
}
