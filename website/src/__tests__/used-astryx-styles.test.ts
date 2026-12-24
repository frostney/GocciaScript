import { expect, test } from "bun:test";
import {
  mkdirSync,
  mkdtempSync,
  rmSync,
  symlinkSync,
  writeFileSync,
} from "node:fs";
import { createRequire } from "node:module";
import { tmpdir } from "node:os";
import path from "node:path";
import usedAstryxStyles, {
  usedAstryxClasses,
} from "../../scripts/lib/used-astryx-styles.mjs";

const SITE = path.join(import.meta.dir, "../..");
const require = createRequire(path.join(SITE, "package.json"));
const postcss = createRequire(require.resolve("@tailwindcss/postcss"))(
  "postcss",
);

/** A site whose only source file is `code`, with the installed Astryx. */
function siteWith(code: string) {
  const site = mkdtempSync(path.join(tmpdir(), "goccia-astryx-styles-"));
  mkdirSync(path.join(site, "src"));
  writeFileSync(path.join(site, "src/page.tsx"), code);
  symlinkSync(
    path.join(SITE, "node_modules"),
    path.join(site, "node_modules"),
    "dir",
  );
  return site;
}

test("a rule stays while a module the site can load names its class", () => {
  const site = siteWith('import { Card } from "@astryxdesign/core/Card";');
  const environment = process.env.NODE_ENV;
  try {
    const used = usedAstryxClasses(site);
    expect(used.size).toBeGreaterThan(10);
    const [kept] = used;
    const css = `@layer astryx-base {
  :root { --color: red }
  .astryx-calendar { color: red }
  .${kept} { color: red }
  .xunused1, .${kept}:hover { color: red }
  .xunused1 { color: red }
  @media (width < 1px) { .xunused1 { color: red } }
}
.xunused1 { color: red }`;
    const run = () =>
      postcss([usedAstryxStyles(site)]).process(css, { from: undefined }).css;
    Object.assign(process.env, { NODE_ENV: "production" });
    expect(run()).toBe(`@layer astryx-base {
  :root { --color: red }
  .astryx-calendar { color: red }
  .${kept} { color: red }
  .xunused1, .${kept}:hover { color: red }
}
.xunused1 { color: red }`);
    // The dev server would not see that a new import needs more rules.
    Object.assign(process.env, { NODE_ENV: "development" });
    expect(run()).toBe(css);
  } finally {
    Object.assign(process.env, { NODE_ENV: environment });
    rmSync(site, { recursive: true, force: true });
  }
});

test("a component loaded later counts, and one that is not does not", () => {
  const classes = (code: string) => {
    const site = siteWith(code);
    try {
      return usedAstryxClasses(site);
    } finally {
      rmSync(site, { recursive: true, force: true });
    }
  };
  const card = classes('import { Card } from "@astryxdesign/core/Card";');
  const later = classes('import("@astryxdesign/core/Calendar");');
  expect([...later].filter((name) => !card.has(name)).length).toBeGreaterThan(
    50,
  );
});
