import { afterEach, beforeEach, expect, test } from "bun:test";
import { mkdirSync, mkdtempSync, rmSync, writeFileSync } from "node:fs";
import { tmpdir } from "node:os";
import path from "node:path";
import { pageFiles, weightProblems } from "../../scripts/check-page-weight";

let next = "";
beforeEach(() => {
  next = mkdtempSync(path.join(tmpdir(), "goccia-page-weight-"));
});
afterEach(() => rmSync(next, { recursive: true, force: true }));

function write(file: string, content: string) {
  mkdirSync(path.dirname(path.join(next, file)), { recursive: true });
  writeFileSync(path.join(next, file), content);
}

/** A build of one page, `/docs/[slug]`. */
function buildWith(manifest: {
  entryJSFiles: Record<string, string[]>;
  entryCSSFiles: Record<string, { path: string }[]>;
}) {
  write("build-manifest.json", '{"rootMainFiles":["next.js"]}');
  write(
    "app-path-routes-manifest.json",
    '{"/_not-found/page":"/_not-found","/docs/[slug]/page":"/docs/[slug]","/api/run/route":"/api/run"}',
  );
  write(
    "server/app/docs/[slug]/page_client-reference-manifest.js",
    `globalThis.__RSC_MANIFEST = globalThis.__RSC_MANIFEST || {};
globalThis.__RSC_MANIFEST["/docs/[slug]/page"] = ${JSON.stringify(manifest)};\n`,
  );
}

const APP = "[project]/website/src/app";

test("a page's files are the shared ones and those its manifest lists", () => {
  buildWith({
    entryJSFiles: {
      [`${APP}/apple-icon--metadata`]: ["metadata.js"],
      [`${APP}/layout`]: ["shell.js"],
      [`${APP}/docs/[slug]/page`]: ["shell.js", "doc.js"],
    },
    entryCSSFiles: {
      [`${APP}/layout`]: [{ path: "a.css" }],
      [`${APP}/docs/[slug]/page`]: [{ path: "a.css" }],
    },
  });
  expect(pageFiles(next)).toEqual({
    "/docs/[slug]": {
      js: ["next.js", "metadata.js", "shell.js", "doc.js"],
      css: ["a.css"],
    },
  });
});

test("a manifest without the page's own files or a stylesheet stops the check", () => {
  const css = { [`${APP}/layout`]: [{ path: "a.css" }] };
  buildWith({
    entryJSFiles: { "renamed/docs/page": ["doc.js"] },
    entryCSSFiles: css,
  });
  expect(() => pageFiles(next)).toThrow("lists no files of it");
  buildWith({
    entryJSFiles: { [`${APP}/docs/[slug]/page`]: ["doc.js"] },
    entryCSSFiles: {},
  });
  expect(() => pageFiles(next)).toThrow("lists no files of it");
});

test("a page fails when it is over 5% heavier than recorded", () => {
  const recorded = { "/": { js: 300, css: 40 } };
  expect(weightProblems({ "/": { js: 315, css: 10 } }, recorded)).toEqual([]);
  expect(weightProblems({ "/": { js: 316, css: 43 } }, recorded)).toEqual([
    "/: 316 KB of JavaScript, recorded 300",
    "/: 43 KB of CSS, recorded 40",
  ]);
});

test("a page that is not recorded, a page that is gone and no page all fail", () => {
  const weight = { js: 1, css: 1 };
  expect(weightProblems({ "/new": weight }, { "/old": weight })).toEqual([
    "/new: not recorded",
    "/old: recorded, but not in the build",
  ]);
  expect(weightProblems({}, {})).toEqual(["no page found"]);
});
