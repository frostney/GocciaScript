import type { Metadata } from "next";
import { Suspense } from "react";
import { Analytics } from "@/components/analytics";
import { SiteFooter } from "@/components/site-footer";
import { SiteShell } from "@/components/site-shell";
import { SiteTheme } from "@/components/site-theme";
import { WebMcpTools } from "@/components/webmcp-tools";
import "@/lib/fonts";
import { getSiteUrlObject, SITE_DESCRIPTION, SITE_TITLE } from "@/lib/site-url";
import { THEME_INIT_SCRIPT } from "@/lib/theme";
import "./globals.css";

const SITE_URL = getSiteUrlObject();

export const metadata: Metadata = {
  metadataBase: SITE_URL,
  title: {
    default: SITE_TITLE,
    template: "%s · GocciaScript",
  },
  description: SITE_DESCRIPTION,
  applicationName: "GocciaScript",
  keywords: [
    "GocciaScript",
    "JavaScript",
    "ECMAScript",
    "JavaScript engine",
    "embeddable",
    "embedded scripting",
    "runtime",
    "bytecode",
    "virtual machine",
    "FreePascal",
    "sandbox",
    "AI agents",
  ],
  authors: [{ name: "Johannes Stein" }],
  creator: "Johannes Stein",
  alternates: {
    canonical: "/",
  },
  openGraph: {
    type: "website",
    siteName: "GocciaScript",
    title: SITE_TITLE,
    description: SITE_DESCRIPTION,
    url: SITE_URL,
    locale: "en_US",
  },
  twitter: {
    card: "summary_large_image",
    title: SITE_TITLE,
    description: SITE_DESCRIPTION,
  },
  robots: {
    index: true,
    follow: true,
  },
};

export default function RootLayout({
  children,
}: Readonly<{ children: React.ReactNode }>) {
  return (
    <html lang="en" data-astryx-theme="goccia" suppressHydrationWarning>
      <head>
        <script
          // biome-ignore lint/security/noDangerouslySetInnerHtml: a constant from src/lib/theme.ts
          dangerouslySetInnerHTML={{ __html: THEME_INIT_SCRIPT }}
        />
      </head>
      <body>
        <SiteTheme />
        <SiteShell footer={<SiteFooter />}>{children}</SiteShell>
        {/* `<Analytics>` reads `useSearchParams()` for page-view URLs,
            which Next requires inside `<Suspense>` for a stable SSR
            boundary. Covers page views, web vitals, and uncaught
            exceptions — see `components/analytics.tsx`. */}
        <Suspense fallback={null}>
          <Analytics />
        </Suspense>
        <WebMcpTools />
      </body>
    </html>
  );
}
