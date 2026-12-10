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

/** git's environment for every call here, the script's included: no global
 *  or system configuration (a machine's may sign commits or refuse `file://`)
 *  and no repository that a caller such as a git hook names. */
const gitConfigDir = mkdtempSync(
  path.join(tmpdir(), "goccia-ignore-gitconfig-"),
);
const EMPTY_GIT_CONFIG = path.join(gitConfigDir, "empty.gitconfig");
/** Where the script fetches from in a clone with no `origin`, unless a test
 *  names another address: nowhere, so no test reaches the network. */
const NO_REPOSITORY = path.join(gitConfigDir, "no-repository");
writeFileSync(EMPTY_GIT_CONFIG, "");
const GIT_CALLER_VARIABLES = new Set([
  "GIT_DIR",
  "GIT_WORK_TREE",
  "GIT_INDEX_FILE",
  "GIT_CONFIG_PARAMETERS",
  "GIT_CONFIG_COUNT",
]);

function gitEnv(extra: Record<string, string> = {}): NodeJS.ProcessEnv {
  return {
    ...Object.fromEntries(
      Object.entries(process.env).filter(
        ([name]) => !GIT_CALLER_VARIABLES.has(name),
      ),
    ),
    NODE_ENV: process.env.NODE_ENV,
    GIT_CONFIG_GLOBAL: EMPTY_GIT_CONFIG,
    GIT_CONFIG_NOSYSTEM: "1",
    ...extra,
  };
}

function git(...args: string[]): void {
  const result = spawnSync("git", args, {
    cwd: repo,
    encoding: "utf8",
    env: gitEnv(),
  });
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
    env: gitEnv(),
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
      // does not set. Its git calls read no configuration of this machine.
      NODE_ENV: process.env.NODE_ENV ?? "test",
      PATH: process.env.PATH ?? "",
      HOME: process.env.HOME ?? "",
      GIT_CONFIG_GLOBAL: EMPTY_GIT_CONFIG,
      GIT_CONFIG_NOSYSTEM: "1",
      GOCCIA_REPO_URL: `file://${NO_REPOSITORY}`,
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
let fetchDeviceNetSha: string;
let fetchDeviceCodecSha: string;
let logoSha: string;
let gitignoreSha: string;
let unreadScriptSha: string;
let lookalikeSha: string;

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
  // Files outside website/ that the site is also built from (#2875), one per
  // commit, on a branch of their own: the production cases below take
  // HEAD^, so main's last commit stays the engine-only one.
  git("switch", "-q", "-c", "site-inputs");
  // The playground's browser runner bundles both.
  fetchDeviceNetSha = commit(
    "scripts/lib/fetch-device-net.mjs",
    "export {};\n",
  );
  fetchDeviceCodecSha = commit(
    "scripts/lib/fetch-device-codec.mjs",
    "export {};\n",
  );
  // README.md shows it, and the docs build bundles it.
  logoSha = commit("logo.png", "png\n");
  // Tailwind's source scan reads it.
  gitignoreSha = commit(".gitignore", "build/\n");
  // A file under scripts/lib/ that the site never reads.
  unreadScriptSha = commit(
    "scripts/lib/owned-temp-dir.js",
    "module.exports = {};\n",
  );
  // A name that starts with a listed file's name but is another file.
  lookalikeSha = commit("scripts/lib/fetch-device-net.mjs.bak", "old\n");
  git("switch", "-q", "main");
});

afterAll(() => {
  rmSync(repo, { recursive: true, force: true });
  rmSync(fixtures, { recursive: true, force: true });
  rmSync(gitConfigDir, { recursive: true, force: true });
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

    for (const [what, before, after] of [
      [
        "the fetch device's net rules",
        () => engineOnlySha,
        () => fetchDeviceNetSha,
      ],
      [
        "the fetch device's codec",
        () => fetchDeviceNetSha,
        () => fetchDeviceCodecSha,
      ],
      ["the logo README.md shows", () => fetchDeviceCodecSha, () => logoSha],
      ["the repository's .gitignore", () => logoSha, () => gitignoreSha],
    ] as const) {
      test(`builds when ${what} changed`, () => {
        const { code, output } = runIgnore(
          {
            VERCEL_GIT_PREVIOUS_SHA: before(),
            VERCEL_GIT_COMMIT_SHA: after(),
            GOCCIA_SKIP_RELEASE_CHECK: "1",
          },
          cwdCase.dir(),
        );
        expect(output).toContain("Website or docs changes detected; building.");
        expect(code).toBe(1);
      });
    }

    for (const [what, before, after] of [
      // A directory entry such as scripts/lib would rebuild the site for it.
      [
        "a file under scripts/lib/ the site never reads",
        () => gitignoreSha,
        () => unreadScriptSha,
      ],
      // A pathspec that matched by prefix would rebuild the site for it.
      [
        "a file whose name only starts with a listed file's",
        () => unreadScriptSha,
        () => lookalikeSha,
      ],
    ] as const) {
      test(`skips a commit that touches only ${what}`, () => {
        const { code, output } = runIgnore(
          {
            VERCEL_GIT_PREVIOUS_SHA: before(),
            VERCEL_GIT_COMMIT_SHA: after(),
            GOCCIA_SKIP_RELEASE_CHECK: "1",
          },
          cwdCase.dir(),
        );
        expect(output).toContain("No website or docs changes detected");
        expect(output).toContain("Skipping build.");
        expect(code).toBe(0);
      });
    }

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

/** A branch's first deployment (#2927). Vercel leaves
 *  `VERCEL_GIT_PREVIOUS_SHA` empty until a deployment of the branch has
 *  succeeded, so the step compares the branch with where it left `main`,
 *  and not the last commit with its parent. It fetches `main` from `origin`,
 *  or from the repository's address in a clone with no remote, as Vercel's
 *  is. These run the script in clones of a throwaway upstream: full ones,
 *  and shallow ones as Vercel makes them, so the fetches run, with and
 *  without their `origin`. Its `main` changes a site file
 *  after the branches left it, which a comparison with `main`'s tip would
 *  count as the branch's own change. */
describe("a branch's first deployment", () => {
  let upstream: string;
  let clones: string;
  let mainStart: string;
  let branchPoint: string;
  let mainDocs: string;
  let siteEarlyDocs: string;
  let siteEarlyTip: string;
  let noSiteTip: string;
  let takenBackTip: string;
  let unrelatedTip: string;

  function gitIn(cwd: string, args: string[], date?: string): string {
    const result = spawnSync("git", args, {
      cwd,
      encoding: "utf8",
      env: date
        ? gitEnv({ GIT_AUTHOR_DATE: date, GIT_COMMITTER_DATE: date })
        : gitEnv(),
    });
    if (result.status !== 0) {
      throw new Error(`git ${args.join(" ")} failed: ${result.stderr}`);
    }
    return result.stdout.trim();
  }

  /** Commits one file to `upstream` on the given day of January 2026, or
   *  its removal when `contents` is null. */
  function commitOn(
    day: number,
    file: string,
    contents: string | null,
  ): string {
    const target = path.join(upstream, file);
    if (contents === null) {
      rmSync(target);
    } else {
      mkdirSync(path.dirname(target), { recursive: true });
      writeFileSync(target, contents);
    }
    gitIn(upstream, ["add", "-A"]);
    const date = `2026-01-${String(day).padStart(2, "0")}T12:00:00Z`;
    gitIn(
      upstream,
      [
        "-c",
        "user.email=t@example.com",
        "-c",
        "user.name=T",
        "commit",
        "-q",
        "-m",
        file,
      ],
      date,
    );
    return gitIn(upstream, ["rev-parse", "HEAD"]);
  }

  /** A clone of one branch, `depth` commits deep (all of it when omitted),
   *  as `git clone --depth=10` makes Vercel's. Returns its `website/`. */
  function cloneOf(branch: string, depth?: number): string {
    const dir = mkdtempSync(path.join(clones, `${branch}-`));
    gitIn(clones, [
      "clone",
      "-q",
      "--single-branch",
      "--branch",
      branch,
      ...(depth === undefined ? [] : [`--depth=${depth}`]),
      `file://${upstream}`,
      dir,
    ]);
    return path.join(dir, "website");
  }

  /** A clone as Vercel leaves it: `depth` commits of one branch and no
   *  remote. Returns its `website/`. */
  function cloneWithoutRemote(branch: string, depth: number): string {
    const website = cloneOf(branch, depth);
    gitIn(website, ["remote", "remove", "origin"]);
    return website;
  }

  /** The variable that names the throwaway upstream as the repository's
   *  address. */
  const upstreamAddress = () => ({ GOCCIA_REPO_URL: `file://${upstream}` });

  const noRemote = (from: string) =>
    `This clone has no remote named origin; fetching main from ${from}.`;

  function isShallow(website: string): string {
    return gitIn(website, ["rev-parse", "--is-shallow-repository"]);
  }

  function firstDeployment(
    branch: string,
    sha: string,
  ): Record<string, string> {
    return {
      VERCEL_ENV: "preview",
      VERCEL_GIT_COMMIT_REF: branch,
      VERCEL_GIT_COMMIT_SHA: sha,
      GOCCIA_SKIP_RELEASE_CHECK: "1",
    };
  }

  const leftMain = (base: string, tip: string) =>
    `Comparing with ${base}: where this branch left main, whose tip is ${tip}, as VERCEL_GIT_PREVIOUS_SHA is not set.`;

  const realGit = () =>
    spawnSync("sh", ["-c", "command -v git"], {
      encoding: "utf8",
    }).stdout.trim();

  /** The arguments every fetch of `fetch_quietly` starts with. */
  const FETCH =
    "-c gc.auto=0 -c maintenance.auto=false fetch --quiet --no-tags";

  /** A stand-in `git` that logs each fetch's arguments and runs the real
   *  one: the environment that puts it first on PATH, and the fetches it
   *  has logged so far. */
  function loggingGit(): {
    env: Record<string, string>;
    fetches: () => string[];
  } {
    const stubDir = mkdtempSync(path.join(clones, "git-stub-"));
    const fetchLog = path.join(stubDir, "fetches.log");
    writeFileSync(fetchLog, "");
    writeFileSync(
      path.join(stubDir, "git"),
      `#!/bin/sh
case " $* " in *" fetch "*) printf '%s\\n' "$*" >> "$STUB_GIT_LOG" ;; esac
exec "${realGit()}" "$@"
`,
      { mode: 0o755 },
    );
    return {
      env: {
        PATH: `${stubDir}:${process.env.PATH ?? ""}`,
        STUB_GIT_LOG: fetchLog,
      },
      fetches: () => readFileSync(fetchLog, "utf8").split("\n").filter(Boolean),
    };
  }

  /** The start of the fetch window for a clone whose oldest commit is
   *  `oldest`: a day before it, in seconds since the epoch. */
  const windowStart = (website: string, oldest: string) =>
    Number(gitIn(website, ["log", "-1", "--format=%ct", oldest])) - 86400;

  beforeAll(() => {
    upstream = mkdtempSync(path.join(tmpdir(), "goccia-ignore-upstream-"));
    clones = mkdtempSync(path.join(tmpdir(), "goccia-ignore-clones-"));
    gitIn(upstream, ["init", "-q", "-b", "main"]);
    mainStart = commitOn(1, "website/package.json", "{}\n");
    // Four days on, so a window from a day before the branch point leaves
    // mainStart out and a clone that holds the branch point stays shallow.
    branchPoint = commitOn(5, "source/units/Engine.pas", "unit Engine;\n");

    // The issue's case: the site change, then a last commit that changes none.
    gitIn(upstream, ["switch", "-q", "-c", "site-early", branchPoint]);
    siteEarlyDocs = commitOn(10, "docs/guide.md", "# Guide\n");
    siteEarlyTip = commitOn(10, "source/units/A.pas", "unit A;\n");

    gitIn(upstream, ["switch", "-q", "-c", "no-site", branchPoint]);
    commitOn(10, "source/units/B.pas", "unit B;\n");
    noSiteTip = commitOn(10, "tests/b.js", "test('b', () => {});\n");

    // A site change that the branch's next commit takes back.
    gitIn(upstream, ["switch", "-q", "-c", "taken-back", branchPoint]);
    commitOn(10, "docs/tmp.md", "# Tmp\n");
    takenBackTip = commitOn(10, "docs/tmp.md", null);

    // `switch --orphan` starts with no commit and an empty tree.
    gitIn(upstream, ["switch", "-q", "--orphan", "unrelated"]);
    unrelatedTip = commitOn(10, "website/package.json", '{"x":1}\n');

    // A production branch that stopped at the branch point, five days before
    // the other branches' commits.
    gitIn(upstream, ["branch", "quiet", branchPoint]);

    gitIn(upstream, ["switch", "-q", "-f", "main"]);
    mainDocs = commitOn(11, "docs/news.md", "# News\n");
  });

  afterAll(() => {
    rmSync(upstream, { recursive: true, force: true });
    rmSync(clones, { recursive: true, force: true });
  });

  test("builds a branch whose site change is in an earlier commit", () => {
    const { code, output } = runIgnore(
      firstDeployment("site-early", siteEarlyTip),
      cloneOf("site-early"),
    );
    expect(output).toContain(leftMain(branchPoint, mainDocs));
    expect(output).toContain("Website or docs changes detected; building.");
    expect(code).toBe(1);
  });

  test("skips a branch that changed no site file, though main changed one since", () => {
    const { code, output } = runIgnore(
      firstDeployment("no-site", noSiteTip),
      cloneOf("no-site"),
    );
    expect(output).toContain(leftMain(branchPoint, mainDocs));
    expect(output).toContain("No website or docs changes detected");
    expect(output).toContain("Skipping build.");
    expect(code).toBe(0);
  });

  test("in a shallow clone, finds the branch point without the whole history when main's newer commits reach it", () => {
    const website = cloneOf("site-early", 3);
    const { code, output } = runIgnore(
      firstDeployment("site-early", siteEarlyTip),
      website,
    );
    expect(output).toContain(leftMain(branchPoint, mainDocs));
    expect(output).toContain("Website or docs changes detected; building.");
    expect(code).toBe(1);
    // The window sufficed, so the whole history was not fetched.
    expect(isShallow(website)).toBe("true");
  });

  test("in a shallow clone, fetches main once: from a day before the clone's oldest commit, with automatic maintenance off", () => {
    // Fetching main whole would take all its history; why maintenance is off
    // is in the script, on fetch_quietly.
    const website = cloneOf("site-early", 3);
    const stub = loggingGit();
    const { code } = runIgnore(
      { ...firstDeployment("site-early", siteEarlyTip), ...stub.env },
      website,
    );
    expect(code).toBe(1);
    expect(stub.fetches()).toEqual([
      `${FETCH} --shallow-since=@${windowStart(website, branchPoint)} origin refs/heads/main`,
    ]);
  });

  test("in a shallow clone that ends after the branch point, fetches the whole history", () => {
    const website = cloneOf("site-early", 1);
    const { code, output } = runIgnore(
      firstDeployment("site-early", siteEarlyTip),
      website,
    );
    expect(output).toContain(leftMain(branchPoint, mainDocs));
    expect(output).toContain("Website or docs changes detected; building.");
    expect(code).toBe(1);
    expect(isShallow(website)).toBe("false");
  });

  test("in a shallow clone, fetches the whole history when the production branch has no commit as new as the clone's", () => {
    // git refuses a fetch window that holds no commit ("no commits selected
    // for shallow requests"). That is no failed fetch: the branch point is
    // found in the whole history, and a branch with no site change is skipped.
    const website = cloneOf("no-site", 1);
    const stub = loggingGit();
    const since = windowStart(website, noSiteTip);
    const { code, output } = runIgnore(
      {
        ...firstDeployment("no-site", noSiteTip),
        GOCCIA_PRODUCTION_BRANCH: "quiet",
        ...stub.env,
      },
      website,
    );
    expect(output).toContain(
      `Comparing with ${branchPoint}: where this branch left quiet, whose tip is ${branchPoint}, as VERCEL_GIT_PREVIOUS_SHA is not set.`,
    );
    expect(output).toContain("Skipping build.");
    expect(code).toBe(0);
    expect(isShallow(website)).toBe("false");
    // The refused window, then the whole history, and no third fetch.
    expect(stub.fetches()).toEqual([
      `${FETCH} --shallow-since=@${since} origin refs/heads/quiet`,
      `${FETCH} --unshallow origin refs/heads/quiet`,
    ]);
  });

  test("skips a branch whose site change a later commit took back", () => {
    // The two commits' files are compared, not each commit in between.
    const { code, output } = runIgnore(
      firstDeployment("taken-back", takenBackTip),
      cloneOf("taken-back", 1),
    );
    expect(output).toContain(leftMain(branchPoint, mainDocs));
    expect(output).toContain("No website or docs changes detected");
    expect(output).toContain("Skipping build.");
    expect(code).toBe(0);
  });

  test("in a shallow clone, skips a branch that changed no site file", () => {
    const { code, output } = runIgnore(
      firstDeployment("no-site", noSiteTip),
      cloneOf("no-site", 1),
    );
    expect(output).toContain(leftMain(branchPoint, mainDocs));
    expect(output).toContain("Skipping build.");
    expect(code).toBe(0);
  });

  test("builds, and says why, when main cannot be fetched", () => {
    const website = cloneOf("no-site", 1);
    gitIn(website, [
      "remote",
      "set-url",
      "origin",
      `file://${path.join(clones, "missing")}`,
    ]);
    const { code, output } = runIgnore(
      firstDeployment("no-site", noSiteTip),
      website,
    );
    expect(output).toContain(
      "Could not work out what this branch changed against main: fetching main from origin failed; building.",
    );
    expect(code).toBe(1);
    // git names the address it could not read; the step's log must not.
    expect(output).not.toContain(path.join(clones, "missing"));
  });

  test("builds, and says why, when the commit to deploy is nowhere to be found", () => {
    const missing = "0123456789012345678901234567890123456789";
    const { code, output } = runIgnore(
      firstDeployment("no-site", missing),
      cloneOf("no-site", 1),
    );
    expect(output).toContain(
      `Could not work out what this branch changed against main: target commit ${missing} is not available; building.`,
    );
    expect(code).toBe(1);
  });

  test("builds, and says why, when the whole history cannot be fetched", () => {
    // main's newer commits arrive, but not the branch point, and the fetch
    // of the whole history then fails: a stand-in `git` first on PATH refuses
    // it with a message that names an address, and runs the real one for
    // everything else.
    const website = cloneOf("site-early", 1);
    const stubDir = mkdtempSync(path.join(clones, "git-stub-"));
    writeFileSync(
      path.join(stubDir, "git"),
      `#!/bin/sh
case " $* " in *" --unshallow "*)
  echo "fatal: unable to access 'https://remote.invalid/address/'" >&2
  exit 128 ;;
esac
exec "${realGit()}" "$@"
`,
      { mode: 0o755 },
    );
    const { code, output } = runIgnore(
      {
        ...firstDeployment("site-early", siteEarlyTip),
        PATH: `${stubDir}:${process.env.PATH ?? ""}`,
      },
      website,
    );
    expect(output).toContain(
      "Could not work out what this branch changed against main: fetching the whole history of this branch and main failed; building.",
    );
    expect(code).toBe(1);
    expect(output).not.toContain("remote.invalid");
  });

  test("in a clone with no remote, as Vercel's, fetches main from the repository's address and builds a branch whose site change is in an earlier commit", () => {
    const website = cloneWithoutRemote("site-early", 3);
    const { code, output } = runIgnore(
      { ...firstDeployment("site-early", siteEarlyTip), ...upstreamAddress() },
      website,
    );
    expect(output).toContain(noRemote("the address in GOCCIA_REPO_URL"));
    expect(output).toContain(leftMain(branchPoint, mainDocs));
    expect(output).toContain("Website or docs changes detected; building.");
    expect(code).toBe(1);
    // An address a variable gives may hold credentials: the log never shows it.
    expect(output).not.toContain(upstream);
  });

  test("in a clone with no remote, skips a branch that changed no site file", () => {
    const { code, output } = runIgnore(
      { ...firstDeployment("no-site", noSiteTip), ...upstreamAddress() },
      cloneWithoutRemote("no-site", 3),
    );
    expect(output).toContain(noRemote("the address in GOCCIA_REPO_URL"));
    expect(output).toContain(leftMain(branchPoint, mainDocs));
    expect(output).toContain("Skipping build.");
    expect(code).toBe(0);
  });

  test("in a clone with no remote, both fetches go to the repository's address: the window, then the whole history", () => {
    const website = cloneWithoutRemote("site-early", 1);
    const since = windowStart(website, siteEarlyTip);
    const stub = loggingGit();
    const { code, output } = runIgnore(
      {
        ...firstDeployment("site-early", siteEarlyTip),
        ...upstreamAddress(),
        ...stub.env,
      },
      website,
    );
    expect(output).toContain(leftMain(branchPoint, mainDocs));
    expect(code).toBe(1);
    expect(stub.fetches()).toEqual([
      `${FETCH} --shallow-since=@${since} file://${upstream} refs/heads/main`,
      `${FETCH} --unshallow file://${upstream} ${mainDocs} ${siteEarlyTip}`,
    ]);
  });

  test("in a clone with no remote, the address is the repository's on GitHub unless a variable names another, and the log names it", () => {
    // A stand-in `git` refuses every fetch, so nothing reaches the network,
    // and logs what it was asked to fetch.
    const website = cloneWithoutRemote("no-site", 1);
    const stubDir = mkdtempSync(path.join(clones, "git-stub-"));
    const fetchLog = path.join(stubDir, "fetches.log");
    writeFileSync(fetchLog, "");
    writeFileSync(
      path.join(stubDir, "git"),
      `#!/bin/sh
case " $* " in *" fetch "*) printf '%s\\n' "$*" >> "${fetchLog}"; exit 128 ;; esac
exec "${realGit()}" "$@"
`,
      { mode: 0o755 },
    );
    const { code, output } = runIgnore(
      {
        ...firstDeployment("no-site", noSiteTip),
        GOCCIA_REPO_URL: "",
        PATH: `${stubDir}:${process.env.PATH ?? ""}`,
      },
      website,
    );
    expect(output).toContain(noRemote("github.com/frostney/GocciaScript"));
    expect(output).toContain(
      "Could not work out what this branch changed against main: fetching main from github.com/frostney/GocciaScript failed; building.",
    );
    expect(code).toBe(1);
    const fetches = readFileSync(fetchLog, "utf8").split("\n").filter(Boolean);
    expect(fetches.length).toBe(2);
    for (const fetch of fetches) {
      expect(fetch).toContain(
        " https://github.com/frostney/GocciaScript.git refs/heads/main",
      );
    }
  });

  test("builds, and says why, in a clone with no remote when the repository's address cannot be fetched", () => {
    // The throwaway repository at the top of this file has no remote at all,
    // and the address every run here is given does not exist.
    const { code, output } = runIgnore(
      {
        VERCEL_GIT_COMMIT_SHA: engineOnlySha,
        GOCCIA_SKIP_RELEASE_CHECK: "1",
      },
      path.join(repo, "website"),
    );
    expect(output).toContain(noRemote("the address in GOCCIA_REPO_URL"));
    expect(output).toContain(
      "Could not work out what this branch changed against main: fetching main from the address in GOCCIA_REPO_URL failed; building.",
    );
    expect(code).toBe(1);
    expect(output).not.toContain(NO_REPOSITORY);
  });

  test("builds, and says why, for a branch that shares no history with main", () => {
    const { code, output } = runIgnore(
      firstDeployment("unrelated", unrelatedTip),
      cloneOf("unrelated", 1),
    );
    expect(output).toContain(
      "Could not work out what this branch changed against main: this branch shares no history with main; building.",
    );
    expect(code).toBe(1);
  });

  test("says a branch shares no history, not that a fetch failed, once the whole history is there", () => {
    // `quiet` has no commit as new as this clone's, so the first fetch
    // already made the clone complete; a second whole-history fetch of a
    // complete clone is an error of git's own, which would be the wrong
    // reason to report.
    const website = cloneOf("unrelated", 1);
    const stub = loggingGit();
    const since = windowStart(website, unrelatedTip);
    const { code, output } = runIgnore(
      {
        ...firstDeployment("unrelated", unrelatedTip),
        GOCCIA_PRODUCTION_BRANCH: "quiet",
        ...stub.env,
      },
      website,
    );
    expect(output).toContain(
      "Could not work out what this branch changed against quiet: this branch shares no history with quiet; building.",
    );
    expect(code).toBe(1);
    expect(isShallow(website)).toBe("false");
    expect(stub.fetches()).toEqual([
      `${FETCH} --shallow-since=@${since} origin refs/heads/quiet`,
      `${FETCH} --unshallow origin refs/heads/quiet`,
    ]);
  });

  test("compares with the production branch GOCCIA_PRODUCTION_BRANCH names", () => {
    const { code, output } = runIgnore(
      {
        ...firstDeployment("site-early", siteEarlyTip),
        GOCCIA_PRODUCTION_BRANCH: "no-site",
      },
      cloneOf("site-early", 1),
    );
    expect(output).toContain(
      `Comparing with ${branchPoint}: where this branch left no-site, whose tip is ${noSiteTip}, as VERCEL_GIT_PREVIOUS_SHA is not set.`,
    );
    expect(code).toBe(1);
  });

  test("a preview of a branch named main, as a fork's can be, is compared with where it left main", () => {
    // Its last commit changes no site file, so a comparison with its parent
    // would skip it.
    const { code, output } = runIgnore(
      firstDeployment("main", siteEarlyTip),
      cloneOf("site-early", 3),
    );
    expect(output).toContain(leftMain(branchPoint, mainDocs));
    expect(output).toContain("Website or docs changes detected; building.");
    expect(code).toBe(1);
  });

  test("builds a commit that origin's main already holds, and says why", () => {
    // Nothing tells such a branch's changes from main's.
    const { code, output } = runIgnore(
      firstDeployment("copy-of-main", branchPoint),
      cloneOf("main"),
    );
    expect(output).toContain(
      "Could not work out what this branch changed against main: this commit is already on main, so the branch's own changes cannot be told from main's; building.",
    );
    expect(code).toBe(1);
  });

  test("builds a pull request from a fork's own production branch when origin is the fork, though its last commit changes no site file", () => {
    // site-early stands for the fork's main here: origin's production branch
    // is the pull request's branch itself, so its tip is already on it. Its
    // site change is in an earlier commit, and its last commit alone, which
    // this case was once judged by, changes none.
    const { code, output } = runIgnore(
      {
        ...firstDeployment("site-early", siteEarlyTip),
        GOCCIA_PRODUCTION_BRANCH: "site-early",
      },
      cloneOf("site-early", 3),
    );
    expect(output).toContain(
      "Could not work out what this branch changed against site-early: this commit is already on site-early, so the branch's own changes cannot be told from site-early's; building.",
    );
    expect(code).toBe(1);
  });

  test("a later deployment compares with the branch's last successful one, not with main", () => {
    // Guard: the site change came before the last successful deployment, so
    // only the commits since it count, as before #2927.
    const { code, output } = runIgnore(
      {
        VERCEL_ENV: "preview",
        VERCEL_GIT_COMMIT_REF: "site-early",
        VERCEL_GIT_PREVIOUS_SHA: siteEarlyDocs,
        VERCEL_GIT_COMMIT_SHA: siteEarlyTip,
        GOCCIA_SKIP_RELEASE_CHECK: "1",
      },
      cloneOf("site-early", 1),
    );
    expect(output).toContain(
      `Comparing with ${siteEarlyDocs}: the last successful deployment of this branch (VERCEL_GIT_PREVIOUS_SHA).`,
    );
    expect(output).toContain("Skipping build.");
    expect(code).toBe(0);
  });

  describe("a base commit that is not in the clone", () => {
    /** A later deployment of `site-early`, whose last successful one is the
     *  commit before its tip: no site file changed since. */
    const laterDeployment = (previous: string) => ({
      VERCEL_ENV: "preview",
      VERCEL_GIT_COMMIT_REF: "site-early",
      VERCEL_GIT_PREVIOUS_SHA: previous,
      VERCEL_GIT_COMMIT_SHA: siteEarlyTip,
      GOCCIA_SKIP_RELEASE_CHECK: "1",
    });

    const notInClone = (commit: string, from: string) =>
      `Commit ${commit} is not in this clone; fetching it from ${from}.`;

    const lastDeployment = (commit: string) =>
      `Comparing with ${commit}: the last successful deployment of this branch (VERCEL_GIT_PREVIOUS_SHA).`;

    /** A stand-in `git` that logs each fetch and refuses the fetch of one
     *  commit alone, as a server that does not serve a commit by its name. */
    function gitRefusingOneCommit(): {
      env: Record<string, string>;
      fetches: () => string[];
    } {
      const stubDir = mkdtempSync(path.join(clones, "git-stub-"));
      const fetchLog = path.join(stubDir, "fetches.log");
      writeFileSync(fetchLog, "");
      writeFileSync(
        path.join(stubDir, "git"),
        `#!/bin/sh
case " $* " in *" fetch "*)
  printf '%s\\n' "$*" >> "$STUB_GIT_LOG"
  case " $* " in *" --depth=1 "*) exit 128 ;; esac
  ;;
esac
exec "${realGit()}" "$@"
`,
        { mode: 0o755 },
      );
      return {
        env: {
          PATH: `${stubDir}:${process.env.PATH ?? ""}`,
          STUB_GIT_LOG: fetchLog,
        },
        fetches: () =>
          readFileSync(fetchLog, "utf8").split("\n").filter(Boolean),
      };
    }

    test("in a clone with no remote, as Vercel's, fetches it from the repository's address and skips when no site file changed since", () => {
      const website = cloneWithoutRemote("site-early", 1);
      const stub = loggingGit();
      const { code, output } = runIgnore(
        {
          ...laterDeployment(siteEarlyDocs),
          ...upstreamAddress(),
          ...stub.env,
        },
        website,
      );
      expect(output).toContain(
        notInClone(siteEarlyDocs, "the address in GOCCIA_REPO_URL"),
      );
      expect(output).toContain(lastDeployment(siteEarlyDocs));
      expect(output).toContain("Skipping build.");
      expect(code).toBe(0);
      expect(stub.fetches()).toEqual([
        `${FETCH} --depth=1 file://${upstream} ${siteEarlyDocs}`,
      ]);
      // An address a variable gives may hold credentials: the log never shows it.
      expect(output).not.toContain(upstream);
    });

    test("in a clone with no remote, builds when a site file changed since it", () => {
      const { code, output } = runIgnore(
        { ...laterDeployment(branchPoint), ...upstreamAddress() },
        cloneWithoutRemote("site-early", 1),
      );
      expect(output).toContain(
        notInClone(branchPoint, "the address in GOCCIA_REPO_URL"),
      );
      expect(output).toContain(lastDeployment(branchPoint));
      expect(output).toContain("Website or docs changes detected; building.");
      expect(code).toBe(1);
    });

    test("in a clone with no remote, the address is the repository's on GitHub unless a variable names another, and the log names it", () => {
      // A stand-in `git` refuses every fetch, so nothing reaches the network,
      // and logs what it was asked to fetch.
      const website = cloneWithoutRemote("site-early", 1);
      const stubDir = mkdtempSync(path.join(clones, "git-stub-"));
      const fetchLog = path.join(stubDir, "fetches.log");
      writeFileSync(fetchLog, "");
      writeFileSync(
        path.join(stubDir, "git"),
        `#!/bin/sh
case " $* " in *" fetch "*) printf '%s\\n' "$*" >> "${fetchLog}"; exit 128 ;; esac
exec "${realGit()}" "$@"
`,
        { mode: 0o755 },
      );
      const { code, output } = runIgnore(
        {
          ...laterDeployment(siteEarlyDocs),
          GOCCIA_REPO_URL: "",
          PATH: `${stubDir}:${process.env.PATH ?? ""}`,
        },
        website,
      );
      expect(output).toContain(
        notInClone(siteEarlyDocs, "github.com/frostney/GocciaScript"),
      );
      expect(output).toContain(
        `Previous commit ${siteEarlyDocs} is not available; building.`,
      );
      expect(code).toBe(1);
      expect(
        readFileSync(fetchLog, "utf8").split("\n").filter(Boolean),
      ).toEqual([
        `${FETCH} --depth=1 https://github.com/frostney/GocciaScript.git ${siteEarlyDocs}`,
        `${FETCH} --unshallow https://github.com/frostney/GocciaScript.git ${siteEarlyTip}`,
      ]);
    });

    test("in a clone with no remote, asks for the history of the commit to deploy when the commit alone is refused", () => {
      const website = cloneWithoutRemote("site-early", 1);
      const stub = gitRefusingOneCommit();
      const { code, output } = runIgnore(
        {
          ...laterDeployment(siteEarlyDocs),
          ...upstreamAddress(),
          ...stub.env,
        },
        website,
      );
      expect(output).toContain(lastDeployment(siteEarlyDocs));
      expect(output).toContain("Skipping build.");
      expect(code).toBe(0);
      expect(stub.fetches()).toEqual([
        `${FETCH} --depth=1 file://${upstream} ${siteEarlyDocs}`,
        `${FETCH} --unshallow file://${upstream} ${siteEarlyTip}`,
      ]);
      expect(isShallow(website)).toBe("false");
    });

    test("in a clone with no remote, a production deployment with no VERCEL_GIT_PREVIOUS_SHA finds its parent", () => {
      // HEAD^ names no commit the address can be asked for, so the history
      // of the commit to deploy is fetched.
      const { code, output } = runIgnore(
        {
          VERCEL_ENV: "production",
          VERCEL_GIT_COMMIT_REF: "main",
          VERCEL_GIT_COMMIT_SHA: mainDocs,
          GOCCIA_SKIP_RELEASE_CHECK: "1",
          ...upstreamAddress(),
        },
        cloneWithoutRemote("main", 1),
      );
      expect(output).toContain(
        notInClone("HEAD^", "the address in GOCCIA_REPO_URL"),
      );
      expect(output).toContain(
        `Comparing with ${branchPoint}: the commit before this one (HEAD^), on a production deployment with no VERCEL_GIT_PREVIOUS_SHA.`,
      );
      expect(output).toContain("Website or docs changes detected; building.");
      expect(code).toBe(1);
    });

    test("in a clone with no remote, builds, and says why, when the address cannot be fetched", () => {
      // Every run here is given an address that does not exist.
      const { code, output } = runIgnore(
        laterDeployment(siteEarlyDocs),
        cloneWithoutRemote("site-early", 1),
      );
      expect(output).toContain(
        notInClone(siteEarlyDocs, "the address in GOCCIA_REPO_URL"),
      );
      expect(output).toContain(
        `Previous commit ${siteEarlyDocs} is not available; building.`,
      );
      expect(code).toBe(1);
      expect(output).not.toContain(NO_REPOSITORY);
    });

    test("in a clone with an origin, fetches it from origin", () => {
      const stub = loggingGit();
      const { code, output } = runIgnore(
        { ...laterDeployment(siteEarlyDocs), ...stub.env },
        cloneOf("site-early", 1),
      );
      expect(output).toContain(notInClone(siteEarlyDocs, "origin"));
      expect(output).toContain(lastDeployment(siteEarlyDocs));
      expect(output).toContain("Skipping build.");
      expect(code).toBe(0);
      expect(stub.fetches()).toEqual([
        `${FETCH} --depth=1 origin ${siteEarlyDocs}`,
      ]);
    });

    test("in a clone with an origin, asks origin for the history of the clone's branch when the commit alone is refused", () => {
      const website = cloneOf("site-early", 1);
      const stub = gitRefusingOneCommit();
      const { code, output } = runIgnore(
        { ...laterDeployment(siteEarlyDocs), ...stub.env },
        website,
      );
      expect(output).toContain(lastDeployment(siteEarlyDocs));
      expect(output).toContain("Skipping build.");
      expect(code).toBe(0);
      expect(stub.fetches()).toEqual([
        `${FETCH} --depth=1 origin ${siteEarlyDocs}`,
        `${FETCH} --unshallow origin`,
      ]);
      expect(isShallow(website)).toBe("false");
    });

    test("fetches nothing and says nothing about fetching when the base commit is in the clone", () => {
      const stub = loggingGit();
      const { code, output } = runIgnore(
        {
          ...laterDeployment(siteEarlyDocs),
          ...upstreamAddress(),
          ...stub.env,
        },
        cloneWithoutRemote("site-early", 3),
      );
      expect(output).not.toContain("is not in this clone");
      expect(output).toContain(lastDeployment(siteEarlyDocs));
      expect(code).toBe(0);
      expect(stub.fetches()).toEqual([]);
    });
  });

  describe("a production deployment, as before #2927", () => {
    test("compares with VERCEL_GIT_PREVIOUS_SHA", () => {
      const { code, output } = runIgnore(
        {
          VERCEL_ENV: "production",
          VERCEL_GIT_COMMIT_REF: "main",
          VERCEL_GIT_PREVIOUS_SHA: mainStart,
          VERCEL_GIT_COMMIT_SHA: branchPoint,
          GOCCIA_SKIP_RELEASE_CHECK: "1",
        },
        cloneOf("main"),
      );
      expect(output).toContain(
        `Comparing with ${mainStart}: the last successful deployment of this branch (VERCEL_GIT_PREVIOUS_SHA).`,
      );
      expect(output).toContain("Skipping build.");
      expect(code).toBe(0);
    });

    test("without VERCEL_GIT_PREVIOUS_SHA, builds a commit that changed a site file", () => {
      const { code, output } = runIgnore(
        {
          VERCEL_ENV: "production",
          VERCEL_GIT_COMMIT_REF: "main",
          VERCEL_GIT_COMMIT_SHA: mainDocs,
          GOCCIA_SKIP_RELEASE_CHECK: "1",
        },
        cloneOf("main"),
      );
      expect(output).toContain(
        `Comparing with ${branchPoint}: the commit before this one (HEAD^), on a production deployment with no VERCEL_GIT_PREVIOUS_SHA.`,
      );
      expect(output).toContain("Website or docs changes detected; building.");
      expect(code).toBe(1);
    });

    test("without VERCEL_GIT_PREVIOUS_SHA, skips a commit that changed none", () => {
      // The throwaway repository's last commit changes engine source only.
      const { code, output } = runIgnore(
        {
          VERCEL_ENV: "production",
          VERCEL_GIT_COMMIT_SHA: engineOnlySha,
          GOCCIA_SKIP_RELEASE_CHECK: "1",
        },
        path.join(repo, "website"),
      );
      expect(output).toContain(
        `Comparing with ${adrIndexChangeSha}: the commit before this one (HEAD^), on a production deployment with no VERCEL_GIT_PREVIOUS_SHA.`,
      );
      expect(output).toContain("Skipping build.");
      expect(code).toBe(0);
    });

    test("a deployment of main without VERCEL_ENV is one too", () => {
      const { code, output } = runIgnore(
        {
          VERCEL_GIT_COMMIT_REF: "main",
          VERCEL_GIT_COMMIT_SHA: engineOnlySha,
          GOCCIA_SKIP_RELEASE_CHECK: "1",
        },
        path.join(repo, "website"),
      );
      expect(output).toContain(
        `Comparing with ${adrIndexChangeSha}: the commit before this one (HEAD^), on a production deployment with no VERCEL_GIT_PREVIOUS_SHA.`,
      );
      expect(code).toBe(0);
    });
  });
});
