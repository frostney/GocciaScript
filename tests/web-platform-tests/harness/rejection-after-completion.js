/*---
description: helpers/wpt-harness.js keeps the harness status testharness.js completed with when a promise is left rejected later
---*/

// Not generated: a regression test of the adapter itself. testharness.js's
// unhandledrejection listener changes its status object for a rejection
// reported after it completed; WPT's worker transport has sent a copy by then,
// so the file's result stays the completed one, and the canceled event fails
// no runner test.
import { runnerDescribe, runnerExpect, runnerTest } from "../helpers/wpt-environment.js";
import { endLoading, harnessProblems } from "../helpers/wpt-harness.js";

test(() => {}, "a passing subtest");
endLoading();
done();
setTimeout(() => {
  Promise.reject(new Error("after completion"));
}, 0);

runnerDescribe("helpers/wpt-harness.js", () => {
  runnerTest("a promise left rejected after completion leaves the harness status OK", async () => {
    // the rejecting timer was queued first, so its rejection has been notified about by the time this one runs
    await new Promise((resolve) => setTimeout(resolve, 0));
    runnerExpect(await harnessProblems("harness/rejection-after-completion.js")).toEqual({
      harness: "OK",
      late: [],
      stale: [],
    });
  });
});
