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
// created after the file finished loading (which has no runner test), and no
// expectation that names a subtest the file does not have.
import { runnerExpect, runnerTest } from "./wpt-environment.js";
import "./testharness.js";
import expectations from "./expectations.js";

const SUBTEST_STATUS = ["PASS", "FAIL", "TIMEOUT", "NOTRUN", "PRECONDITION_FAILED"];
const HARNESS_STATUS = ["OK", "ERROR", "TIMEOUT", "PRECONDITION_FAILED"];

setup({ explicit_done: true });

const subtests = [];
const late = [];
let loading = true;

// testharness.js reports a subtest's state when it is created and as it runs.
add_test_state_callback((subtest) => {
  if (!subtests.includes(subtest) && !late.includes(subtest)) {
    (loading ? subtests : late).push(subtest);
  }
});

const completion = new Promise((resolve) => {
  add_completion_callback((tests, harnessStatus) => resolve(harnessStatus));
});

const outcome = (subtest) => {
  const status = SUBTEST_STATUS[subtest.status] ?? `status ${subtest.status}`;
  return subtest.message ? `${status}: ${subtest.message}` : status;
};

export const wptSubtests = (path) => {
  loading = false;
  const expected = expectations[path] ?? {};
  const named = new Set();
  for (const subtest of subtests) {
    const name = subtest.name;
    named.add(name);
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
    const status = await completion;
    const harness = HARNESS_STATUS[status.status] ?? `status ${status.status}`;
    runnerExpect(status.message ? `${harness}: ${status.message}` : harness).toBe("OK");
    runnerExpect(late.map((subtest) => subtest.name)).toEqual([]);
    runnerExpect(Object.keys(expected).filter((name) => !named.has(name))).toEqual([]);
  });
};
