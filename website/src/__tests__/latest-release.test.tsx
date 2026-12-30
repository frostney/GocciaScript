import { expect, spyOn, test } from "bun:test";
import { renderToStaticMarkup } from "react-dom/server";
import { LatestRelease } from "@/components/latest-release";
import manifest from "@/generated/vendor-manifest.json";
import {
  fetchLatestRelease,
  type ReleaseInfo,
  releaseHighlights,
} from "@/lib/github";
import { builtInRelease, latestRelease } from "@/lib/latest-release";
import { releaseText, statusText } from "@/lib/release-text";
import type { VendorManifest } from "@/lib/vendor-manifest";
import { onTheDayOfTheFixtures } from "./today-fixture";

onTheDayOfTheFixtures();

// The start of the notes of 0.23.0, with its line ends as GitHub sends them.
const NOTES = `## [0.23.0] - 2026-12-28

### Highlights

#### GocciaScript as a dependency

- A Free Pascal project can now depend on the engine's source by version.

#### Several engines on one \`thread\`

- A Pascal host can make any number of engines on one thread.

#### Fixed: ranges

- \`goccia:semver\` gives node-semver's answers.

#### Upgrade notes

Code that worked in 0.22.0 can behave differently.

### 🚀 Features

#### Not a highlight
`.replaceAll("\n", "\r\n");
const HIGHLIGHTS = [
  "GocciaScript as a dependency",
  "Several engines on one `thread`",
];

test("a release's highlights are the headings its notes put first", () => {
  expect(releaseHighlights(NOTES)).toEqual(HIGHLIGHTS);
});

test("notes without highlights, or without any text, have none", () => {
  for (const notes of ["", "## [0.1.0]\n\n#### A heading\n\n### Fixed\n- x"])
    expect(releaseHighlights(notes)).toEqual([]);
});

test("the latest release has the version, the day and the notes from GitHub", async () => {
  const fetched = spyOn(globalThis, "fetch").mockResolvedValue(
    Response.json({
      tag_name: "0.23.0",
      html_url: "https://example.test/0.23.0",
      published_at: "2026-12-28T15:23:43Z",
      body: NOTES,
    }),
  );
  const release = await fetchLatestRelease();
  fetched.mockRestore();
  expect(release).toMatchObject({ tagName: "0.23.0", highlights: HIGHLIGHTS });
  const html = renderToStaticMarkup(<LatestRelease release={release} />);
  expect(html).toContain("Version 0.23.0, released on 28 December");
  expect(html.replace(/<[^>]+>/g, "")).toContain(
    "New: GocciaScript as a dependency · Several engines on one thread",
  );
  expect(html).toContain('href="https://example.test/0.23.0"');
});

test("a release has its year in another year, and its status before 1.0", () => {
  const release = (tagName: string, publishedAt: string): ReleaseInfo => ({
    tagName,
    name: null,
    htmlUrl: "",
    publishedAt,
    assets: [],
    highlights: [],
  });
  expect(releaseText(release("0.9.0", "2025-10-01T00:00:00Z"))).toBe(
    "Version 0.9.0, released on 1 October 2025",
  );
  expect(statusText(release("0.9.0", ""))).toContain("pin a version");
  expect(statusText(release("1.0.0", ""))).toBeNull();
  expect(statusText(null)).toBeNull();
});

test("a page does not wait for a GitHub that never answers", async () => {
  const timeout = spyOn(AbortSignal, "timeout").mockReturnValue(
    AbortSignal.abort(),
  );
  const fetched = spyOn(globalThis, "fetch").mockImplementation(
    ((_url: string, { signal, cache }: RequestInit) =>
      new Promise((_resolve, reject) => {
        // Next.js drops the signal of a request that it stores itself.
        if (signal?.aborted && cache === "no-store") reject(signal.reason);
      })) as typeof fetch,
  );
  await expect(fetchLatestRelease()).rejects.toThrow();
  fetched.mockRestore();
  timeout.mockRestore();
});

test("a failed answer is not kept: it throws out of the cached function", async () => {
  for (const response of [
    new Response("", { status: 503 }),
    Response.json({ message: "Not Found" }),
  ]) {
    const fetched = spyOn(globalThis, "fetch").mockResolvedValue(response);
    await expect(fetchLatestRelease()).rejects.toThrow();
    fetched.mockRestore();
  }
});

test("a page without the latest release has the one the site was built with", async () => {
  // The cache works only inside Next.js, so here every read fails.
  const logged = spyOn(console, "error").mockImplementation(() => {});
  expect(await latestRelease()).toEqual(
    builtInRelease(manifest as VendorManifest),
  );
  logged.mockRestore();
});

test("without GitHub, the site names the release it was built with", () => {
  const entry = (tag: string) => ({
    tag,
    publishedAt: "2026-12-28T15:23:43Z",
    binaries: { loader: "a", testRunner: "b" },
  });
  const versions = [entry("0.23.0"), entry("nightly")];
  expect(builtInRelease({ defaultVersion: "0.23.0", versions })).toMatchObject({
    tagName: "0.23.0",
    htmlUrl: "https://github.com/frostney/GocciaScript/releases/tag/0.23.0",
    highlights: [],
  } satisfies Partial<ReleaseInfo>);
  // A nightly build is no release, and a checkout has no engine.
  expect(builtInRelease({ defaultVersion: "nightly", versions })).toBeNull();
  expect(
    builtInRelease({ defaultVersion: "nightly", versions: [] }),
  ).toBeNull();
  const html = renderToStaticMarkup(<LatestRelease release={null} />);
  expect(html).toContain('/releases/latest"');
  expect(html).not.toMatch(/Version|New:/);
});
