// Runs web-platform-tests' testharness.js inside GocciaTestRunner, one runner
// test for each WPT subtest.
//
// A generated suite imports this module, then runs the WPT test file's code,
// which creates its subtests through testharness.js, calls done() as WPT's own
// worker wrapper does, and calls wptSubtests(path) inside a describe().
// wptSubtests registers a runner test for each subtest created so far, named
// as testharness.js names it. Each runner test waits until testharness.js has
// finished every subtest, then passes when its subtest's status is PASS.
//
// The test file's code runs after this module has loaded, a microtask after
// testharness.js's shell environment counts as loaded, so testharness.js is
// told to wait for that done() (explicit_done) before it can finish.
//
// expectations.js lists the subtests that are expected not to pass: a known
// failure names the issue that tracks it, and its runner test fails if the
// subtest passes, so the entry goes when the fix lands; a left-out subtest is
// skipped, with the reason it cannot run here. A last runner test, "harness
// status", checks testharness.js's own status: no harness error, no subtest
// declared after the file finished loading (which has no runner test), and no
// expectation that names a subtest the file does not have.
//
// testharness.js drops a subtest declared after it has completed without
// telling anyone (WPT reports none either), so the adapter wraps the global
// registration functions before the file runs and, once the suite has called
// endLoading() (just before done()), records every subtest they declare.
import { runnerExpect, runnerTest } from "./wpt-environment.js";
import "./testharness.js";
import expectations from "./expectations.js";

const SUBTEST_STATUS = ["PASS", "FAIL", "TIMEOUT", "NOTRUN", "PRECONDITION_FAILED"];
const HARNESS_STATUS = ["OK", "ERROR", "TIMEOUT", "PRECONDITION_FAILED"];

setup({ explicit_done: true });

// An exception a callback throws is reported to the global object's error
// event, and a promise left rejected to its unhandledrejection event, both of
// which testharness.js listens to (above, as it loads): before the file has
// completed either fails the harness status, unless the file allows uncaught
// exceptions, and after that it is ignored. A browser then only writes it to
// its console, so the adapter cancels the event once testharness.js has seen
// it; otherwise GocciaScript would make it the file's uncaught error
// (ADR 0260), or fail the runner test that left the rejection (ADR 0282).
globalThis.addEventListener("error", (event) => event.preventDefault());
globalThis.addEventListener("unhandledrejection", (event) => event.preventDefault());

const subtests = [];
// The names of the subtests declared after the file finished loading.
const late = new Set();
let loading = true;

// testharness.js reports a subtest's state when it is created and as it runs.
add_test_state_callback((subtest) => {
  if (loading) {
    if (!subtests.includes(subtest)) {
      subtests.push(subtest);
    }
  } else if (!subtests.includes(subtest)) {
    late.add(subtest.name);
  }
});

const DECLARES = {
  test: (func, name) => [name],
  async_test: (func, name) => [typeof func === "function" ? name : func],
  promise_test: (func, name) => [typeof func === "function" ? name : func],
  generate_tests: (func, args) => Array.from(args, (x) => x[0]),
};

// Wrapped before the file runs, so a registration function the file keeps a
// reference to is a wrapped one too.
for (const [key, namesOf] of Object.entries(DECLARES)) {
  const declare = globalThis[key];
  globalThis[key] = function (...args) {
    if (!loading) {
      for (const name of namesOf(...args)) {
        late.add(typeof name === "string" ? name : `(a subtest ${key} declared without a name)`);
      }
    }
    return declare.apply(this, args);
  };
}

// Ends the file's loading: the subtests declared so far are the file's. A
// suite calls it before done(), which can run completion callbacks that
// declare subtests too.
export const endLoading = () => {
  loading = false;
};

// What "harness status" checks, once testharness.js has completed: its own
// status, the subtests declared late, and the expectations for the file at
// path that name no subtest.
export const harnessProblems = async (path) => {
  const status = await completion;
  const harness = HARNESS_STATUS[status.status] ?? `status ${status.status}`;
  const names = new Set(subtests.map((subtest) => subtest.name));
  return {
    harness: status.message ? `${harness}: ${status.message}` : harness,
    late: [...late],
    stale: Object.keys(expectations[path] ?? {}).filter((name) => !names.has(name)),
  };
};

// The harness status as it was when testharness.js completed: its error
// listener still changes the live object for an exception reported later,
// which WPT's worker transport never sees, since it sends a copy.
const completion = new Promise((resolve) => {
  add_completion_callback((tests, harnessStatus) =>
    resolve({ status: harnessStatus.status, message: harnessStatus.message }),
  );
});

const outcome = (subtest) => {
  const status = SUBTEST_STATUS[subtest.status] ?? `status ${subtest.status}`;
  return subtest.message ? `${status}: ${subtest.message}` : status;
};

export const wptSubtests = (path) => {
  endLoading();
  const expected = expectations[path] ?? {};
  for (const subtest of subtests) {
    const name = subtest.name;
    const expectation = expected[name];
    if (expectation?.leftOut) {
      runnerTest.skip(name, () => {});
    } else if (expectation?.issue) {
      runnerTest(name, async () => {
        await completion;
        if (subtest.status === 0) {
          throw new Error(
            `passes now: remove its known failure (#${expectation.issue}) from tests/web-platform-tests/helpers/expectations.js`,
          );
        }
      });
    } else {
      runnerTest(name, async () => {
        await completion;
        runnerExpect(outcome(subtest)).toBe("PASS");
      });
    }
  }
  runnerTest("harness status", async () => {
    runnerExpect(await harnessProblems(path)).toEqual({ harness: "OK", late: [], stale: [] });
  });
};
