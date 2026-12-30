import { unstable_cache } from "next/cache";
import { fetchFromGitHub, GITHUB_REPO_URL } from "@/lib/github";

// The checks that run on every change or by the clock, and how each last went.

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
  /** The next push cancels its run, which then says nothing. */
  isCancelledByPush?: boolean;
};

export const CHECKS: readonly Check[] = [
  {
    workflow: "ci.yml",
    when: "Every change to the engine",
    what: "More than 40,000 JavaScript tests run on macOS, Linux and Windows, and on the WebAssembly build. test262 and the benchmarks run with them.",
    run: "CI run",
    isCancelledByPush: true,
  },
  {
    workflow: "fuzz.yml",
    when: "Every night",
    what: "AFL++ changes programs, runs them in the engine and keeps the ones that reach new code. The tests also run again under two memory checkers, `heaptrc` and Valgrind.",
    run: "fuzzing and memory run",
  },
  {
    workflow: "live-fetch.yml",
    when: "Every day",
    what: "The latest nightly build for macOS fetches 40 pages of this site over HTTPS.",
    run: "download test",
  },
  {
    workflow: "gc-stress.yml",
    when: "Every week",
    what: "The tests run with a garbage collection every few kilobytes, and the heap is checked after each one.",
    run: "stress test",
  },
];

export type CheckRun = {
  outcome: "passed" | "failed" | "unfinished";
  at: string;
  url: string;
};

/** `latest` is null when there is no result, or GitHub did not give one. */
export type CheckResult = Check & { runsUrl: string; latest: CheckRun | null };

type Run = {
  conclusion: string | null;
  created_at: string;
  /** Of its last attempt, which is the one that counts. */
  run_started_at?: string;
  html_url: string;
};

const OUTCOMES: Record<string, CheckRun["outcome"]> = {
  success: "passed",
  failure: "failed",
  startup_failure: "failed",
};

/** The newest run on main that ended. A run that ended in another way than
 *  passing or failing, as at its time limit, did not finish. */
export async function loadUncachedCheckRun({
  workflow,
  isCancelledByPush = false,
}: Pick<Check, "workflow" | "isCancelledByPush">): Promise<CheckRun | null> {
  // On a busy day a dozen runs in a row are cancelled by the next push.
  const count = isCancelledByPush ? 50 : 1;
  const response = await fetchFromGitHub(
    `actions/workflows/${workflow}/runs?branch=main&status=completed&exclude_pull_requests=true&per_page=${count}`,
    { cache: "no-store", signal: AbortSignal.timeout(5000) },
  );
  if (!response.ok) {
    throw new Error(`GitHub answered ${response.status} for ${workflow}`);
  }
  const { workflow_runs: runs } = (await response.json()) as {
    workflow_runs: Run[];
  };
  const run = runs.find(
    ({ conclusion }) => !(isCancelledByPush && conclusion === "cancelled"),
  );
  return run
    ? {
        outcome: OUTCOMES[run.conclusion ?? ""] ?? "unfinished",
        at: run.run_started_at ?? run.created_at,
        url: run.html_url,
      }
    : null;
}

// A failed read throws out of the cached function: the last good answer is
// then served until a read succeeds.
const loadCachedCheckRun = unstable_cache(
  loadUncachedCheckRun,
  // A change to what is kept needs a new version.
  ["check-run", "1"],
  { revalidate: CACHE_SECONDS },
);

export function loadCheckResults(): Promise<CheckResult[]> {
  return Promise.all(
    CHECKS.map(async (check) => ({
      ...check,
      runsUrl: `${GITHUB_REPO_URL}/actions/workflows/${check.workflow}?query=branch%3Amain`,
      latest: await loadCachedCheckRun(check).catch((error) => {
        console.error(`No result for ${check.workflow}:`, error);
        return null;
      }),
    })),
  );
}
