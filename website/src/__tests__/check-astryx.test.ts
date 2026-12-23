import { afterAll, describe, expect, test } from "bun:test";
import { spawnSync } from "node:child_process";
import { mkdirSync, mkdtempSync, rmSync, writeFileSync } from "node:fs";
import { tmpdir } from "node:os";
import path from "node:path";

import {
  astryxFindings,
  baselineGrowth,
  compareWithBaseline,
  readBaseline,
  shrinkBaseline,
} from "../../scripts/check-astryx";
import { gitEnv } from "./git-env";

/** The site's source may gain no code Astryx has a component, a prop or a
 *  token for, and the baseline of what it has only shrinks. The first case is
 *  the check itself, on this site; the others run it on a throwaway site. */

const SITE = path.join(import.meta.dir, "..", "..");
const DIV =
  "raw `<div>`: use `VStack`, `HStack`, `Grid`, `Card`, `Section` or `Center`";

const site = mkdtempSync(path.join(tmpdir(), "goccia-astryx-"));
afterAll(() => rmSync(site, { recursive: true, force: true }));

function page(
  content: string,
): Promise<Awaited<ReturnType<typeof astryxFindings>>> {
  mkdirSync(path.join(site, "src"), { recursive: true });
  writeFileSync(
    path.join(site, "src", "page.tsx"),
    `import { Card } from "@astryxdesign/core/Card";\nexport const Page = () => ${content};\n`,
  );
  return astryxFindings(site);
}

test("this site has exactly the findings its baseline records", async () => {
  expect(
    compareWithBaseline(await astryxFindings(SITE), readBaseline(SITE)),
  ).toEqual({ added: [], fixed: [] });
});

describe("a site with one raw <div> in its baseline", () => {
  const baseline = { "src/page.tsx": { [DIV]: 1 } };

  test("passes as it is", async () => {
    expect(
      compareWithBaseline(await page("<Card><div /></Card>"), baseline),
    ).toEqual({ added: [], fixed: [] });
  });

  test("fails for a second one, naming the lines to look at", async () => {
    const findings = await page("<Card><div />\n<div /></Card>");
    expect(compareWithBaseline(findings, baseline)).toEqual({
      added: [`src/page.tsx: ${DIV} (2, baseline 1; lines 2, 3)`],
      fixed: [],
    });
    expect(shrinkBaseline(findings, baseline)).toEqual(baseline);
  });

  test("fails for a finding of another kind even when the total stays the same", async () => {
    const { added, fixed } = compareWithBaseline(
      await page("<Card><h1>Title</h1></Card>"),
      baseline,
    );
    expect(added).toEqual([
      "src/page.tsx: raw `<h1>`: use `Heading` (1, baseline 0; line 2)",
    ]);
    expect(fixed).toEqual([`src/page.tsx: ${DIV} (0, baseline 1)`]);
  });

  test("fails once it is gone, until the baseline is updated", async () => {
    const findings = await page("<Card />");
    expect(compareWithBaseline(findings, baseline).fixed).toEqual([
      `src/page.tsx: ${DIV} (0, baseline 1)`,
    ]);
    expect(shrinkBaseline(findings, baseline)).toEqual({});
  });
});

test("a source file the scan cannot read fails the check", async () => {
  const bad = path.join(site, "src", "bad.tsx");
  writeFileSync(bad, "export const Bad = () => <Card>;\n");
  await expect(astryxFindings(site)).rejects.toThrow("bad.tsx");
  rmSync(bad);
});

describe("the baseline against the commit a change starts from", () => {
  const repo = mkdtempSync(path.join(tmpdir(), "goccia-astryx-"));
  afterAll(() => rmSync(repo, { recursive: true, force: true }));
  // Not the repository's root, as in this one.
  const website = path.join(repo, "website");
  const git = (...args: string[]) => {
    const result = spawnSync(
      "git",
      ["-c", "user.name=T", "-c", "user.email=t@example.com", ...args],
      { cwd: repo, env: gitEnv(), encoding: "utf8" },
    );
    if (result.status !== 0) throw new Error(result.stderr);
  };
  const record = (baseline: object) =>
    writeFileSync(
      path.join(website, "astryx-baseline.json"),
      JSON.stringify(baseline),
    );
  mkdirSync(path.join(website, "src"), { recursive: true });
  writeFileSync(
    path.join(website, "src", "a.tsx"),
    `import { Card } from "@astryxdesign/core/Card";\nexport const A = () => <Card><div /><div /></Card>;\n`,
  );
  git("init", "-q");
  git("add", ".");
  git("commit", "-q", "-m", "two raw elements");

  test("may record what the source had, moved or fewer", async () => {
    record({ "src/a.tsx": { [DIV]: 2 } });
    expect(await baselineGrowth(website, "HEAD")).toEqual([]);
    record({ "src/a.tsx": { [DIV]: 1 }, "src/b.tsx": { [DIV]: 1 } });
    expect(await baselineGrowth(website, "HEAD")).toEqual([]);
    record({ "src/b.tsx": { [DIV]: 1 } });
    expect(await baselineGrowth(website, "HEAD")).toEqual([]);
  });

  test("may not record more", async () => {
    record({ "src/a.tsx": { [DIV]: 3 } });
    expect(await baselineGrowth(website, "HEAD")).toEqual([
      `${DIV} (3, 2 at HEAD)`,
    ]);
  });

  test("may not trade a finding for one of another kind", async () => {
    const h1 = "raw `<h1>`: use `Heading`";
    record({ "src/a.tsx": { [DIV]: 1, [h1]: 1 } });
    expect(await baselineGrowth(website, "HEAD")).toEqual([
      `${h1} (1, 0 at HEAD)`,
    ]);
  });

  test("may not hold a count that is no number", () => {
    for (const count of ["0x9", 1.5, 0, null]) {
      record({ "src/a.tsx": { [DIV]: count } });
      expect(() => readBaseline(website)).toThrow("not a count");
    }
  });

  test("fails when the commit cannot be read", async () => {
    await expect(baselineGrowth(website, "missing")).rejects.toThrow(
      "git archive",
    );
  });
});
