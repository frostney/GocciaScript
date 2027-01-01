import { describe, expect, test } from "bun:test";
import { readFileSync } from "node:fs";
import path from "node:path";
import { renderToStaticMarkup } from "react-dom/server";
import { Install } from "@/components/install";
import type { ReleaseInfo } from "@/lib/github";
import { NPM_INSTALL } from "@/lib/install-commands";
import {
  downloads,
  installWays,
  PIN,
  SOURCE,
  shownWay,
  WASM,
} from "@/lib/installation";
import { renderInstallationMarkdown } from "@/lib/site-markdown";

const REPOSITORY = path.join(import.meta.dir, "../../..");
const BUILDS = [
  "linux-arm64.tar.gz",
  "linux-x64.tar.gz",
  "macos-arm64.zip",
  "macos-x64.zip",
  "wasm32-wasip1.tar.gz",
  "windows-x64.zip",
  "windows-x86.zip",
];
const RELEASE: ReleaseInfo = {
  tagName: "0.99.0",
  name: "0.99.0",
  htmlUrl: "https://github.com/frostney/GocciaScript/releases/tag/0.99.0",
  publishedAt: "2026-12-24T00:00:00Z",
  assets: BUILDS.map((build) => ({
    name: `gocciascript-0.99.0-${build}`,
    url: `https://example.com/gocciascript-0.99.0-${build}`,
    bytes: 40_045_274,
  })),
  highlights: ["Several engines on one thread"],
};

describe.each([
  ["a release", RELEASE],
  ["no release to be read", null],
])("the page with %s", (_name, release) => {
  const html = renderToStaticMarkup(<Install release={release} />);

  test("has one h1 and skips no heading level", () => {
    const levels = [...html.matchAll(/<h([1-6])\b/g)].map((m) => Number(m[1]));
    expect(levels[0]).toBe(1);
    expect(levels.filter((level) => level === 1)).toHaveLength(1);
    for (const [i, level] of levels.slice(1).entries())
      expect(level).toBeLessThanOrEqual(levels[i] + 1);
  });

  test("still has the parts that links name", () => {
    for (const id of ["quick", "homebrew", "binaries", "from-source"])
      expect(html).toContain(`id="${id}"`);
  });

  test("holds the command of every tab in its HTML", () => {
    const text = html
      .replace(/<[^>]+>/g, "")
      .replaceAll("&#x27;", "'")
      .replaceAll("&quot;", '"')
      .replaceAll("&amp;", "&");
    for (const { code } of [
      ...installWays(release),
      ...PIN.samples(release),
      ...WASM.samples(release),
      ...SOURCE.samples,
    ])
      for (const line of code.split("\n")) expect(text).toContain(line);
  });

  test("shows one tab of each panel, and hides the others", () => {
    const hidden = [
      installWays(release),
      PIN.samples(release),
      WASM.samples(release),
      SOURCE.samples,
    ].reduce((sum, { length }) => sum + length - 1, 0);
    expect(html.match(/<div[^>]* hidden=""/g)).toHaveLength(hidden);
  });

  test("names one npm package, and no other way through npm", () => {
    for (const page of [html, renderInstallationMarkdown(release)])
      expect(page.match(/\bnpm install [\w-]+|\bnpx\b|\bbunx\b/g)).toEqual([
        NPM_INSTALL,
      ]);
  });
});

describe("a release", () => {
  test("has a link for each of its builds", () => {
    const urls = downloads(RELEASE).flatMap(({ builds }) =>
      builds.map(({ url }) => url),
    );
    expect(urls.sort()).toEqual(RELEASE.assets.map(({ url }) => url).sort());
    expect(downloads(RELEASE)[0].builds[0].size).toBe("40 MB");
  });

  test("is the version in every command and output that names one", () => {
    for (const { code } of WASM.samples(RELEASE)) {
      const directory = "gocciascript-0.99.0-wasm32-wasip1";
      expect(code).toContain(`/download/0.99.0/${directory}.tar.gz`);
      expect(code).toContain(` ${directory}/GocciaRunner.wasm `);
    }
    for (const { code } of PIN.samples(RELEASE))
      expect(code).toContain("0.99.0");
    for (const { output } of installWays(RELEASE))
      for (const { text } of output ?? []) expect(text).not.toContain("x.y.z");
  });

  test("has archives of the shared library, which no download of the programs is", () => {
    const libraries = BUILDS.map((build) => ({
      name: `libgoccia-0.99.0-${build}`,
      url: `https://example.com/libgoccia-0.99.0-${build}`,
      bytes: 5_000_000,
    }));
    expect(
      downloads({ ...RELEASE, assets: [...libraries, ...RELEASE.assets] }),
    ).toEqual(downloads(RELEASE));
  });

  test("is left out of a list it has no builds for", () => {
    expect(downloads(null)).toEqual([]);
    const [mac] = downloads({ ...RELEASE, assets: RELEASE.assets.slice(2, 3) });
    expect(mac.builds.map(({ label }) => label)).toEqual(["Apple silicon"]);
  });
});

test("a way stays on show until the page changes to a system it is not for", () => {
  const ways = installWays(null);
  const shown = (...args: [string | null, "unix" | "windows"]) =>
    shownWay(ways, ...args).id;
  expect(shown(null, "unix")).toBe("unix");
  expect(shown(null, "windows")).toBe("windows");
  expect(shown("homebrew", "unix")).toBe("homebrew");
  expect(shown("homebrew", "windows")).toBe("windows");
});

test("Markdown has what the page shows", () => {
  const markdown = renderInstallationMarkdown(RELEASE);
  for (const { code, text } of installWays(RELEASE)) {
    expect(markdown).toContain(code);
    expect(markdown).toContain(text);
  }
  for (const { code } of [
    ...PIN.samples(RELEASE),
    ...SOURCE.samples,
    ...WASM.samples(RELEASE),
  ])
    expect(markdown).toContain(`\n${code}\n`);
  for (const { url } of RELEASE.assets) expect(markdown).toContain(`(${url})`);
});

test("the README installs and builds with the page's commands", () => {
  const readme = readFileSync(path.join(REPOSITORY, "README.md"), "utf8");
  for (const { code } of installWays(null))
    expect(readme).toContain(code.split("\n").at(-1) as string);
  for (const { code } of SOURCE.samples)
    for (const line of code
      .split("\n")
      .filter((one) => /toolchain|lwpt/.test(one)))
      expect(readme).toContain(line);
});
