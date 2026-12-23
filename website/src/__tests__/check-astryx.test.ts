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

describe("the baseline against the commit a change starts from", () => {
  const repo = mkdtempSync(path.join(tmpdir(), "goccia-astryx-"));
  afterAll(() => rmSync(repo, { recursive: true, force: true }));
  const git = (...args: string[]) => {
    const result = spawnSync(
      "git",
      ["-c", "user.name=T", "-c", "user.email=t@example.com", ...args],
      { cwd: repo, env: gitEnv(), encoding: "utf8" },
    );
    if (result.status !== 0) throw new Error(result.stderr);
  };
  const record = (baseline: object, version = "1.0.0") => {
    writeFileSync(
      path.join(repo, "astryx-baseline.json"),
      JSON.stringify(baseline),
    );
    const devDependencies = { "@astryxdesign/cli": version };
    writeFileSync(
      path.join(repo, "package.json"),
      JSON.stringify({ devDependencies }),
    );
  };
  record({});
  git("init", "-q");
  git("add", "package.json");
  git("commit", "-q", "-m", "no baseline yet");
  record({ "src/a.tsx": { [DIV]: 2 } });
  git("add", ".");
  git("commit", "-q", "-m", "first baseline");

  test("may be new, stay the same, move or shrink", () => {
    expect(baselineGrowth(repo, "HEAD^")).toBeNull();
    expect(baselineGrowth(repo, "HEAD")).toBeNull();
    record({ "src/a.tsx": { [DIV]: 1 }, "src/b.tsx": { [DIV]: 1 } });
    expect(baselineGrowth(repo, "HEAD")).toBeNull();
    record({ "src/b.tsx": { [DIV]: 1 } });
    expect(baselineGrowth(repo, "HEAD")).toBeNull();
  });

  test("may grow only with another Astryx version", () => {
    record({ "src/a.tsx": { [DIV]: 3 } });
    expect(baselineGrowth(repo, "HEAD")).toContain("3 findings, and 2 in HEAD");
    record({ "src/a.tsx": { [DIV]: 3 } }, "1.0.1");
    expect(baselineGrowth(repo, "HEAD")).toBeNull();
  });

  test("fails when the commit cannot be read", () => {
    expect(() => baselineGrowth(repo, "missing")).toThrow("git ls-tree");
  });
});
