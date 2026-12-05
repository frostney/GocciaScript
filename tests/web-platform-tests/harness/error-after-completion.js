/*---
description: helpers/wpt-harness.js keeps the harness status testharness.js completed with when a callback throws later
---*/

// Not generated: a regression test of the adapter itself. testharness.js's
// error listener changes its status object for an exception reported after it
// completed; WPT's worker transport has sent a copy by then, so the file's
// result stays the completed one.
import { runnerDescribe, runnerExpect, runnerTest } from "../helpers/wpt-environment.js";
import { endLoading, harnessProblems } from "../helpers/wpt-harness.js";

test(() => {}, "a passing subtest");
endLoading();
done();
setTimeout(() => {
  throw new Error("after completion");
}, 0);

runnerDescribe("helpers/wpt-harness.js", () => {
  runnerTest("an exception reported after completion leaves the harness status OK", async () => {
    // the throwing timer was queued first, so it has run by the time this one does
    await new Promise((resolve) => setTimeout(resolve, 0));
    runnerExpect(await harnessProblems("harness/error-after-completion.js")).toEqual({
      harness: "OK",
      late: [],
      stale: [],
    });
  });
});
