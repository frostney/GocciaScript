"use client";

import { usePathname, useSearchParams } from "next/navigation";
import type { PostHog } from "posthog-js";
import { useEffect } from "react";

const POSTHOG_KEY = process.env.NEXT_PUBLIC_POSTHOG_KEY;
const POSTHOG_HOST =
  process.env.NEXT_PUBLIC_POSTHOG_HOST ?? "https://eu.i.posthog.com";

/** Errors from while the client loads. It reports them once it is there, as
 *  many as PostHog itself takes of one kind, so that a page that fails in a
 *  loop does not use up what it may send. */
const earlyErrors: { error: unknown; $current_url: string }[] = [];
const keepError = (error: unknown) => {
  if (earlyErrors.length < 10)
    earlyErrors.push({ error, $current_url: window.location.href });
};
const onError = (event: ErrorEvent) => keepError(event.error ?? event.message);
const onRejection = (event: PromiseRejectionEvent) => keepError(event.reason);

/** When the browser has nothing else to do, at the latest after 2 seconds:
 *  the page itself comes first, and a short visit still counts. */
function idle(): Promise<void> {
  return new Promise((resolve) => {
    if (typeof window.requestIdleCallback === "function") {
      window.requestIdleCallback(() => resolve(), { timeout: 2000 });
    } else {
      setTimeout(resolve, 200);
    }
  });
}

let client: Promise<PostHog> | null = null;

/** The PostHog client. It is 38 KB that no page needs to work, so it is
 *  loaded after what the page needs, and events until then wait for it. */
function loadClient(key: string): Promise<PostHog> {
  if (client) return client;
  window.addEventListener("error", onError);
  window.addEventListener("unhandledrejection", onRejection);
  client = idle()
    .then(() => import("posthog-js"))
    .then(({ default: posthog }) => {
      posthog.init(key, {
        api_host: POSTHOG_HOST,
        // We dispatch `$pageview` manually below.
        capture_pageview: false,
        // Privacy policy: no form / click autocapture by default; we
        // identify users only when explicitly opted in via product
        // surfaces (we don't have any yet).
        autocapture: false,
        person_profiles: "identified_only",
        // Web Vitals replaces Vercel Speed Insights — PostHog's
        // `web-vitals` integration measures LCP / FCP / CLS / INP / TTFB
        // and reports them as `$web_vitals` events.
        capture_performance: { web_vitals: true },
        // Error tracking replaces Sentry. PostHog hooks
        // `window.onerror` and `unhandledrejection` and reports them as
        // `$exception` events visible in the Error Tracking dashboard.
        capture_exceptions: true,
      });
      // After the events that wait for this client, the page view first.
      setTimeout(() => {
        for (const { error, ...where } of earlyErrors.splice(0)) {
          posthog.captureException(error, where);
        }
      });
      return posthog;
    })
    .finally(() => {
      window.removeEventListener("error", onError);
      window.removeEventListener("unhandledrejection", onRejection);
    });
  return client;
}

/** Send one product event from the browser, through the same client the
 *  page views use. A no-op without a key, or where PostHog cannot load. */
export function captureClientEvent(
  event: string,
  properties: Record<string, unknown>,
): void {
  if (!POSTHOG_KEY || typeof window === "undefined") return;
  // PostHog reads these when it sends. A first event waits for it, and the
  // visitor may be on another page by then.
  const timestamp = new Date();
  const { href: $current_url, pathname: $pathname } = window.location;
  loadClient(POSTHOG_KEY).then(
    (posthog) =>
      posthog.capture(
        event,
        { $current_url, $pathname, ...properties },
        { timestamp },
      ),
    () => {},
  );
}

/** Single PostHog client that covers everything we previously had
 *  three packages for:
 *
 *   - **Page-view analytics** — manual `$pageview` on each
 *     `usePathname()` / `useSearchParams()` change because Next.js
 *     App Router client transitions don't trigger a full page load
 *     and PostHog's autocapture doesn't pick them up reliably.
 *   - **Web Vitals** (replaces `@vercel/speed-insights`) — captured
 *     by PostHog's performance hook when enabled via
 *     `capture_performance.web_vitals`. Same LCP / FCP / CLS / INP /
 *     TTFB measurements, surfaced in PostHog's Web Analytics dashboard.
 *   - **Exception tracking** (replaces an external Sentry / Vercel
 *     error monitor) — `capture_exceptions: true` hooks
 *     `window.onerror` and `unhandledrejection` so uncaught JS errors
 *     show up in PostHog's Error Tracking view automatically.
 *
 *  No-ops cleanly when `NEXT_PUBLIC_POSTHOG_KEY` is unset, so local
 *  dev and forks without analytics keys keep working. */
export function Analytics() {
  const pathname = usePathname();
  const searchParams = useSearchParams();

  useEffect(() => {
    let url = window.origin + pathname;
    const qs = searchParams?.toString();
    if (qs) url += `?${qs}`;
    captureClientEvent("$pageview", { $current_url: url });
  }, [pathname, searchParams]);

  return null;
}
