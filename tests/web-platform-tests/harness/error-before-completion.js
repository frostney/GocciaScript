/*---
description: helpers/wpt-harness.js reports the harness error of an exception reported before testharness.js completed
---*/

// Not generated: a regression test of the adapter itself. An uncaught
// exception before completion fails the harness status and completes it, as
// in a browser; the adapter cancels the error event only after testharness.js
// has seen it.
import { runnerDescribe, runnerExpect, runnerTest } from "../helpers/wpt-environment.js";
import { endLoading, harnessProblems } from "../helpers/wpt-harness.js";

test(() => {}, "a passing subtest");
endLoading();
setTimeout(() => {
  throw new Error("before completion");
}, 0);

runnerDescribe("helpers/wpt-harness.js", () => {
  runnerTest("an exception reported before completion makes the harness status ERROR", async () => {
    runnerExpect(await harnessProblems("harness/error-before-completion.js")).toEqual({
      harness: "ERROR: Uncaught Error: before completion",
      late: [],
      stale: [],
    });
  });
});
