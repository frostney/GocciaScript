import { afterAll, beforeAll, describe, expect, test } from "bun:test";
import { spawnSync } from "node:child_process";
import {
  mkdirSync,
  mkdtempSync,
  readFileSync,
  rmSync,
  writeFileSync,
} from "node:fs";
import { tmpdir } from "node:os";
import path from "node:path";

/** `scripts/vercel-ignore.sh` decides whether Vercel builds at all, so its
 *  failure modes are invisible until the site is already stale. These run the
 *  real script against a throwaway git repository, with the two network
 *  lookups pointed at `file://` fixtures.
 *
 *  Every case asserts the script's *decision line*, not just its exit code:
 *  the same exit code is reachable from several branches, so a pathspec or
 *  working-directory regression could otherwise leave these green while the
 *  script stopped doing what the test name claims. */

const SCRIPT = path.join(
  import.meta.dir,
  "..",
  "..",
  "scripts",
  "vercel-ignore.sh",
);

let repo: string;
let fixtures: string;

/** Both working directories the script supports. `vercel.json` invokes it as
 *  `bash scripts/vercel-ignore.sh`, relative to the project's Root Directory,
 *  so production runs it from `website/` — where `website_path` stays `./`
 *  and the pathspec is relative to the current directory. Running it from the
 *  repository root takes the other branch, which sets `website_path` to
 *  `website/`. Both must reach the same decisions. */
const CWD_CASES: { label: string; dir: () => string }[] = [
  {
    label: "website dir (what vercel.json runs)",
    dir: () => path.join(repo, "website"),
  },
  { label: "repository root", dir: () => repo },
];

function fixtureUrl(name: string): string {
  return `file://${path.join(fixtures, name)}`;
}

function writeFixture(name: string, body: string): string {
  writeFileSync(path.join(fixtures, name), body);
  return fixtureUrl(name);
}

function git(...args: string[]): void {
  const result = spawnSync("git", args, { cwd: repo, encoding: "utf8" });
  if (result.status !== 0) {
    throw new Error(`git ${args.join(" ")} failed: ${result.stderr}`);
  }
}

function commit(file: string, contents: string): string {
  const target = path.join(repo, file);
  mkdirSync(path.dirname(target), { recursive: true });
  writeFileSync(target, contents);
  git("add", "-A");
  git(
    "-c",
    "user.email=t@example.com",
    "-c",
    "user.name=T",
    "commit",
    "-m",
    file,
  );
  return spawnSync("git", ["rev-parse", "HEAD"], {
    cwd: repo,
    encoding: "utf8",
  }).stdout.trim();
}

/** Exit code of the ignore step: 0 = skip the build, 1 = build. */
function runIgnore(
  env: Record<string, string>,
  cwd: string,
): { code: number; output: string } {
  const result = spawnSync("bash", [SCRIPT], {
    cwd,
    encoding: "utf8",
    env: {
      // Deliberately minimal: the script must not depend on anything Vercel
      // does not set.
      NODE_ENV: process.env.NODE_ENV ?? "test",
      PATH: process.env.PATH ?? "",
      HOME: process.env.HOME ?? "",
      ...env,
    },
  });
  return {
    code: result.status ?? -1,
    output: `${result.stdout}${result.stderr}`,
  };
}

let baseSha: string;
let websiteChangeSha: string;
let releaseOnlySha: string;
let docsChangeSha: string;
let readmeChangeSha: string;
let adrIndexChangeSha: string;
let engineOnlySha: string;

beforeAll(() => {
  repo = mkdtempSync(path.join(tmpdir(), "goccia-ignore-repo-"));
  fixtures = mkdtempSync(path.join(tmpdir(), "goccia-ignore-fixtures-"));
  git("init", "-q", "-b", "main");
  mkdirSync(path.join(repo, "website"), { recursive: true });
  writeFileSync(path.join(repo, "website", "package.json"), "{}\n");
  baseSha = commit("README.md", "start\n");
  websiteChangeSha = commit("website/src/app/page.tsx", "export default 1;\n");
  // A release commit as this repo actually produces one: CHANGELOG.md only.
  releaseOnlySha = commit("CHANGELOG.md", "## 0.11.0\n");
  // website/source.config.ts compiles README.md and docs/**/*.md into the
  // site, so these change it as much as a website/ edit does.
  docsChangeSha = commit("docs/guide.md", "# Guide\n");
  readmeChangeSha = commit("README.md", "changed\n");
  // The docs site's ADR index page lists what this module generates.
  adrIndexChangeSha = commit("scripts/lib/adr-index.ts", "export {};\n");
  // An engine-only commit: nothing the site is built from.
  engineOnlySha = commit("source/units/Engine.pas", "unit Engine;\n");
});

afterAll(() => {
  rmSync(repo, { recursive: true, force: true });
  rmSync(fixtures, { recursive: true, force: true });
});

for (const cwdCase of CWD_CASES) {
  describe(`website change detection — ${cwdCase.label}`, () => {
    test("builds when website/ changed", () => {
      const { code, output } = runIgnore(
        {
          VERCEL_GIT_PREVIOUS_SHA: baseSha,
          VERCEL_GIT_COMMIT_SHA: websiteChangeSha,
          GOCCIA_SKIP_RELEASE_CHECK: "1",
        },
        cwdCase.dir(),
      );
      expect(output).toContain("Website or docs changes detected; building.");
      expect(code).toBe(1);
    });

    test("builds when docs/ changed", () => {
      const { code, output } = runIgnore(
        {
          VERCEL_GIT_PREVIOUS_SHA: releaseOnlySha,
          VERCEL_GIT_COMMIT_SHA: docsChangeSha,
          GOCCIA_SKIP_RELEASE_CHECK: "1",
        },
        cwdCase.dir(),
      );
      expect(output).toContain("Website or docs changes detected; building.");
      expect(code).toBe(1);
    });

    test("builds when README.md changed", () => {
      const { code, output } = runIgnore(
        {
          VERCEL_GIT_PREVIOUS_SHA: docsChangeSha,
          VERCEL_GIT_COMMIT_SHA: readmeChangeSha,
          GOCCIA_SKIP_RELEASE_CHECK: "1",
        },
        cwdCase.dir(),
      );
      expect(output).toContain("Website or docs changes detected; building.");
      expect(code).toBe(1);
    });

    test("builds when the ADR index generator changed", () => {
      const { code, output } = runIgnore(
        {
          VERCEL_GIT_PREVIOUS_SHA: readmeChangeSha,
          VERCEL_GIT_COMMIT_SHA: adrIndexChangeSha,
          GOCCIA_SKIP_RELEASE_CHECK: "1",
        },
        cwdCase.dir(),
      );
      expect(output).toContain("Website or docs changes detected; building.");
      expect(code).toBe(1);
    });

    test("skips a commit that touches only engine source", () => {
      const { code, output } = runIgnore(
        {
          VERCEL_GIT_PREVIOUS_SHA: adrIndexChangeSha,
          VERCEL_GIT_COMMIT_SHA: engineOnlySha,
          GOCCIA_SKIP_RELEASE_CHECK: "1",
        },
        cwdCase.dir(),
      );
      expect(output).toContain("No website or docs changes detected");
      expect(output).toContain("Skipping build.");
      expect(code).toBe(0);
    });

    test("skips a commit that touches nothing under website/", () => {
      const { code, output } = runIgnore(
        {
          VERCEL_GIT_PREVIOUS_SHA: websiteChangeSha,
          VERCEL_GIT_COMMIT_SHA: releaseOnlySha,
          GOCCIA_SKIP_RELEASE_CHECK: "1",
        },
        cwdCase.dir(),
      );
      // Reaching the freshness branch at all is the point: a pathspec that
      // matched the whole repository would report a website change here.
      expect(output).toContain("No website or docs changes detected");
      expect(output).toContain("Skipping build.");
      expect(code).toBe(0);
    });
  });

  describe(`release freshness — ${cwdCase.label}`, () => {
    const siteEnv = (latest: string, site: string) => ({
      VERCEL_GIT_PREVIOUS_SHA: websiteChangeSha,
      VERCEL_GIT_COMMIT_SHA: releaseOnlySha,
      GOCCIA_LATEST_RELEASE_URL: latest,
      GOCCIA_SITE_VERSIONS_URL: site,
    });

    test("builds when the live site has not vendored the newest release", () => {
      // The 0.11.0 regression: release lands, nothing under website/ changes,
      // the site keeps serving 0.10.0 + nightly forever.
      const latest = writeFixture("latest-0110.json", '{"tag_name": "0.11.0"}');
      const site = writeFixture(
        "site-stale.json",
        '{"defaultVersion":"0.10.0","vendored":["0.10.0","0.9.0","nightly"],"playground":["nightly"]}',
      );
      const { code, output } = runIgnore(siteEnv(latest, site), cwdCase.dir());
      expect(output).toContain("Release 0.11.0 is not vendored");
      expect(code).toBe(1);
    });

    test("skips once the live site vendors that release (so the redeploy settles)", () => {
      const latest = writeFixture(
        "latest-0110b.json",
        '{"tag_name": "0.11.0"}',
      );
      const site = writeFixture(
        "site-fresh.json",
        '{"defaultVersion":"0.11.0","vendored":["0.11.0","0.10.0","nightly"],"playground":["0.11.0","nightly"]}',
      );
      const { code, output } = runIgnore(siteEnv(latest, site), cwdCase.dir());
      expect(output).toContain("already vendors release 0.11.0");
      expect(code).toBe(0);
    });

    test("treats a `v`-prefixed release tag as the same version", () => {
      const latest = writeFixture("latest-v.json", '{"tag_name": "v0.11.0"}');
      const site = writeFixture(
        "site-fresh-v.json",
        '{"defaultVersion":"0.11.0","vendored":["0.11.0","nightly"]}',
      );
      const { code, output } = runIgnore(siteEnv(latest, site), cwdCase.dir());
      expect(output).toContain("already vendors release 0.11.0");
      expect(code).toBe(0);
    });

    test("does not accept a near-miss tag as a match", () => {
      // Matching must be fixed-string: as a regex, `0.11.0` also matches
      // `0x11y0`, which would skip the build the site actually needs.
      const latest = writeFixture(
        "latest-nearmiss.json",
        '{"tag_name": "0.11.0"}',
      );
      const site = writeFixture(
        "site-nearmiss.json",
        '{"defaultVersion":"0x11y0","vendored":["0x11y0","nightly"]}',
      );
      const { code, output } = runIgnore(siteEnv(latest, site), cwdCase.dir());
      expect(output).toContain("Release 0.11.0 is not vendored");
      expect(code).toBe(1);
    });

    test("does not match a longer tag that merely contains the release", () => {
      // `0.11.0` must not be satisfied by a live `0.11.0-rc.1`; the quoted
      // forms are what keep the comparison whole-token.
      const latest = writeFixture(
        "latest-prefix.json",
        '{"tag_name": "0.11.0"}',
      );
      const site = writeFixture(
        "site-prefix.json",
        '{"defaultVersion":"0.11.0-rc.1","vendored":["0.11.0-rc.1","nightly"]}',
      );
      const { code, output } = runIgnore(siteEnv(latest, site), cwdCase.dir());
      expect(output).toContain("Release 0.11.0 is not vendored");
      expect(code).toBe(1);
    });

    test("builds when the release lookup fails", () => {
      const site = writeFixture("site-any.json", '{"vendored":["0.11.0"]}');
      const { code, output } = runIgnore(
        siteEnv(fixtureUrl("missing-release.json"), site),
        cwdCase.dir(),
      );
      expect(output).toContain("Could not read the newest stable release");
      expect(code).toBe(1);
    });

    test("builds when the deployed site cannot be read", () => {
      const latest = writeFixture("latest-any.json", '{"tag_name": "0.11.0"}');
      const { code, output } = runIgnore(
        siteEnv(latest, fixtureUrl("missing-site.json")),
        cwdCase.dir(),
      );
      expect(output).toContain("Could not read vendored versions");
      expect(code).toBe(1);
    });
  });
}

/** The GitHub token of the release check (#2877): `GITHUB_TOKEN`, else
 *  `GITHUB_ARTIFACT_TOKEN`, sent to `https://api.github.com/` only, and a
 *  refused one sent again without it. A stand-in `curl` first on `PATH`
 *  answers for GitHub, records each request's URL and the token it carried,
 *  and reads `file://` fixtures for everything else. The tokens are made
 *  up. */
describe("release freshness — the GitHub token", () => {
  let stubDir: string;
  let requestLog: string;

  beforeAll(() => {
    stubDir = mkdtempSync(path.join(tmpdir(), "goccia-ignore-curl-"));
    requestLog = path.join(stubDir, "requests.log");
    const curl = path.join(stubDir, "curl");
    writeFileSync(
      curl,
      `#!/bin/bash
url="" token="none" write_out="" retried="no"
while [ $# -gt 0 ]; do
  case "$1" in
    -H)
      case "$2" in "Authorization: Bearer "*) token="\${2#Authorization: Bearer }" ;; esac
      shift 2 ;;
    -w) write_out="$2"; shift 2 ;;
    --retry) retried="yes"; shift 2 ;;
    --max-time) shift 2 ;;
    -*) shift ;;
    *) url="$1"; shift ;;
  esac
done
printf '%s %s\\n' "$url" "$token" >> "$STUB_REQUEST_LOG"
case "$url" in
  https://api.github.com/*)
    if [ "$token" = "none" ]; then status="$STUB_STATUS_WITHOUT_TOKEN"; else status="$STUB_STATUS_WITH_TOKEN"; fi
    # Real curl sends a request again by itself under --retry after a 408,
    # 429, 500, 502, 503 or 504.
    if [ "$retried" = "yes" ]; then
      case "$status" in 408 | 429 | 500 | 502 | 503 | 504) printf '%s %s\\n' "$url" "$token" >> "$STUB_REQUEST_LOG" ;; esac
    fi
    body='{"tag_name": "0.11.0"}'
    [ "$status" = "200" ] || body='{"message": "refused"}'
    if [ -n "$write_out" ]; then printf '%s\\n%s' "$body" "$status"; exit 0; fi
    [ "$status" = "200" ] || exit 22
    printf '%s' "$body" ;;
  file://*) cat "\${url#file://}" 2>/dev/null || exit 37 ;;
  *) exit 6 ;;
esac
`,
      { mode: 0o755 },
    );
  });

  afterAll(() => {
    rmSync(stubDir, { recursive: true, force: true });
  });

  /** Run the release check against the stand-in; returns its output and the
   *  token each request carried (`none` for none). */
  function runWithStub(env: Record<string, string>): {
    code: number;
    output: string;
    requests: string[];
  } {
    writeFileSync(requestLog, "");
    const site = writeFixture(
      "site-token.json",
      '{"defaultVersion":"0.11.0","vendored":["0.11.0","nightly"]}',
    );
    const { code, output } = runIgnore(
      {
        VERCEL_GIT_PREVIOUS_SHA: websiteChangeSha,
        VERCEL_GIT_COMMIT_SHA: releaseOnlySha,
        GOCCIA_SITE_VERSIONS_URL: site,
        PATH: `${stubDir}:${process.env.PATH ?? ""}`,
        STUB_REQUEST_LOG: requestLog,
        STUB_STATUS_WITH_TOKEN: "200",
        STUB_STATUS_WITHOUT_TOKEN: "200",
        ...env,
      },
      path.join(repo, "website"),
    );
    const requests = readFileSync(requestLog, "utf8")
      .split("\n")
      .filter(Boolean);
    return { code, output, requests };
  }

  const LATEST =
    "https://api.github.com/repos/frostney/GocciaScript/releases/latest";

  test("sends GITHUB_TOKEN", () => {
    const { output, requests } = runWithStub({ GITHUB_TOKEN: "token-a" });
    expect(requests[0]).toBe(`${LATEST} token-a`);
    expect(output).toContain("GitHub answered HTTP 200 with GITHUB_TOKEN.");
  });

  test("sends GITHUB_ARTIFACT_TOKEN when it is the only one set", () => {
    const { output, requests } = runWithStub({
      GITHUB_ARTIFACT_TOKEN: "token-b",
    });
    expect(requests[0]).toBe(`${LATEST} token-b`);
    expect(output).toContain(
      "GitHub answered HTTP 200 with GITHUB_ARTIFACT_TOKEN.",
    );
  });

  test("prefers GITHUB_TOKEN when both are set", () => {
    const { requests } = runWithStub({
      GITHUB_TOKEN: "token-a",
      GITHUB_ARTIFACT_TOKEN: "token-b",
    });
    expect(requests[0]).toBe(`${LATEST} token-a`);
  });

  test("passes over an empty GITHUB_TOKEN", () => {
    const { requests } = runWithStub({
      GITHUB_TOKEN: "",
      GITHUB_ARTIFACT_TOKEN: "token-b",
    });
    expect(requests[0]).toBe(`${LATEST} token-b`);
  });

  for (const status of ["401", "403", "429"]) {
    test(`asks again without a token GitHub refuses with ${status}, and decides on that answer`, () => {
      const { code, output, requests } = runWithStub({
        GITHUB_ARTIFACT_TOKEN: "token-b",
        STUB_STATUS_WITH_TOKEN: status,
      });
      expect(requests.slice(0, 2)).toEqual([
        `${LATEST} token-b`,
        `${LATEST} none`,
      ]);
      expect(output).toContain(
        `GitHub answered HTTP ${status} with GITHUB_ARTIFACT_TOKEN.`,
      );
      expect(output).toContain("Live site already vendors release 0.11.0.");
      expect(code).toBe(0);
    });
  }

  test("does not ask again after a failure that is not a refusal, and builds", () => {
    const { code, requests } = runWithStub({
      GITHUB_ARTIFACT_TOKEN: "token-b",
      STUB_STATUS_WITH_TOKEN: "500",
    });
    expect(requests).toEqual([`${LATEST} token-b`]);
    expect(code).toBe(1);
  });

  test("sends no token to a release address off api.github.com", () => {
    const latest = writeFixture("latest-token.json", '{"tag_name": "0.11.0"}');
    const { requests } = runWithStub({
      GITHUB_TOKEN: "token-a",
      GOCCIA_LATEST_RELEASE_URL: latest,
    });
    expect(requests.map((line) => line.split(" ")[1])).toEqual([
      "none",
      "none",
    ]);
  });

  test("sends no token to the live site's list on another https host", () => {
    const { code, requests } = runWithStub({
      GITHUB_TOKEN: "token-a",
      GITHUB_ARTIFACT_TOKEN: "token-b",
      GOCCIA_SITE_VERSIONS_URL: "https://site.example/api/versions",
    });
    expect(requests).toEqual([
      `${LATEST} token-a`,
      "https://site.example/api/versions none",
    ]);
    // The stand-in answers nothing for that host, so the step builds.
    expect(code).toBe(1);
  });

  test("never prints the token", () => {
    const { output } = runWithStub({
      GITHUB_TOKEN: "token-a",
      STUB_STATUS_WITH_TOKEN: "401",
    });
    expect(output).not.toContain("token-a");
  });
});
