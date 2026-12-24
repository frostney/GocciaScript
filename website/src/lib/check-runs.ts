import { unstable_cache } from "next/cache";
import { GITHUB_REPO_URL } from "@/lib/github";

// The checks that run on every change or by the clock, and how each last went.

const API = "https://api.github.com/repos/frostney/GocciaScript";

/** GitHub allows 60 requests an hour from one address without a token, and an
 *  address on the hosting service is shared. */
const CACHE_SECONDS = 3600;

export type Check = {
  /** The workflow file, which also names its page on GitHub. */
  workflow: string;
  when: string;
  what: string;
  /** What a run of it is called in a link. */
  run: string;
};

export const CHECKS: readonly Check[] = [
  {
    workflow: "ci.yml",
    when: "Every change",
    what: "40,000+ JavaScript tests, on macOS, Linux and Windows and on the WebAssembly build. test262 and the benchmarks run with them.",
    run: "CI run",
  },
  {
    workflow: "fuzz.yml",
    when: "Every night",
    what: "AFL++ runs the engine on programs it has changed at random. The tests run again under two memory checkers, heaptrc and Valgrind.",
    run: "fuzzing and memory run",
  },
  {
    workflow: "live-fetch.yml",
    when: "Every day",
    what: "The latest nightly build for macOS fetches 40 pages of this site over HTTPS.",
    run: "fetch run",
  },
  {
    workflow: "gc-stress.yml",
    when: "Every week",
    what: "The tests run with a garbage collection every few kilobytes. The heap is checked after each one.",
    run: "garbage collection run",
  },
];

export type CheckRun = { passed: boolean; at: string; url: string };

/** `latest` is null when GitHub did not say. */
export type CheckResult = Check & { runsUrl: string; latest: CheckRun | null };

type Run = { created_at?: unknown; html_url?: unknown };

async function newestRun(
  workflow: string,
  status: "success" | "failure",
): Promise<{ at: string; url: string } | null> {
  const headers: Record<string, string> = {
    Accept: "application/vnd.github+json",
    "X-GitHub-Api-Version": "2022-11-28",
  };
  if (process.env.GITHUB_TOKEN) {
    headers.Authorization = `Bearer ${process.env.GITHUB_TOKEN}`;
  }
  const response = await fetch(
    `${API}/actions/workflows/${workflow}/runs?branch=main&status=${status}&per_page=1`,
    { headers, cache: "no-store", signal: AbortSignal.timeout(5000) },
  );
  if (!response.ok) {
    throw new Error(`GitHub answered ${response.status} for ${workflow}`);
  }
  const body = (await response.json()) as { workflow_runs?: Run[] };
  const run = body.workflow_runs?.[0];
  return typeof run?.created_at === "string" && typeof run.html_url === "string"
    ? { at: run.created_at, url: run.html_url }
    : null;
}

/** The newest run that passed or failed. Most CI runs on main are cancelled by
 *  the next push, and those say nothing. */
export async function loadUncachedCheckRun(
  workflow: string,
): Promise<CheckRun | null> {
  const [passed, failed] = await Promise.all([
    newestRun(workflow, "success"),
    newestRun(workflow, "failure"),
  ]);
  if (failed && (!passed || failed.at > passed.at)) {
    return { passed: false, ...failed };
  }
  return passed && { passed: true, ...passed };
}

// A failed read throws out of the cached function: the last good answer is
// then served until a read succeeds.
const loadCachedCheckRun = unstable_cache(loadUncachedCheckRun, ["check-run"], {
  revalidate: CACHE_SECONDS,
});

export function loadCheckResults(): Promise<CheckResult[]> {
  return Promise.all(
    CHECKS.map(async (check) => ({
      ...check,
      runsUrl: `${GITHUB_REPO_URL}/actions/workflows/${check.workflow}?query=branch%3Amain`,
      latest: await loadCachedCheckRun(check.workflow).catch(() => null),
    })),
  );
}
