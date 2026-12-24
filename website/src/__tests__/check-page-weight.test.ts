import { afterEach, expect, test } from "bun:test";
import { mkdirSync, mkdtempSync, rmSync, writeFileSync } from "node:fs";
import { tmpdir } from "node:os";
import path from "node:path";
import { pageFiles, weightProblems } from "../../scripts/check-page-weight";

let next = "";
afterEach(() => rmSync(next, { recursive: true, force: true }));

test("a page's files are its own, its layouts' and the shared ones", () => {
  next = mkdtempSync(path.join(tmpdir(), "goccia-page-weight-"));
  const write = (file: string, content: string) => {
    mkdirSync(path.dirname(path.join(next, file)), { recursive: true });
    writeFileSync(path.join(next, file), content);
  };
  write("build-manifest.json", '{"rootMainFiles":["next.js"]}');
  write(
    "app-path-routes-manifest.json",
    '{"/_not-found/page":"/_not-found","/docs/[slug]/page":"/docs/[slug]","/api/run/route":"/api/run"}',
  );
  const app = "[project]/website/src/app";
  write(
    "server/app/docs/[slug]/page_client-reference-manifest.js",
    `globalThis.__RSC_MANIFEST = globalThis.__RSC_MANIFEST || {};
globalThis.__RSC_MANIFEST["/docs/[slug]/page"] = ${JSON.stringify({
      entryJSFiles: {
        [`${app}/layout`]: ["shell.js"],
        [`${app}/docs/layout`]: ["shell.js", "nav.js"],
        [`${app}/docs/[slug]/page`]: ["shell.js", "doc.js"],
        [`${app}/page`]: ["home.js"],
        [`${app}/not-found`]: ["404.js"],
      },
      entryCSSFiles: { [`${app}/layout`]: [{ path: "a.css" }] },
    })};\n`,
  );
  expect(pageFiles(next)).toEqual({
    "/docs/[slug]": {
      js: ["next.js", "shell.js", "nav.js", "doc.js"],
      css: ["a.css"],
    },
  });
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
