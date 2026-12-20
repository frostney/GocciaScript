/*---
description: helpers/wpt-harness.js reports the harness error of a promise left rejected before testharness.js completed
---*/

// Not generated: a regression test of the adapter itself. A promise left
// rejected before completion fires unhandledrejection, which fails the harness
// status and completes it, as in a browser; the adapter cancels the event only
// after testharness.js has seen it, so the rejection fails no runner test.
import { runnerDescribe, runnerExpect, runnerTest } from "../helpers/wpt-environment.js";
import { endLoading, harnessProblems } from "../helpers/wpt-harness.js";

test(() => {}, "a passing subtest");
endLoading();
Promise.reject(new Error("before completion"));

runnerDescribe("helpers/wpt-harness.js", () => {
  runnerTest("a promise left rejected before completion makes the harness status ERROR", async () => {
    runnerExpect(await harnessProblems("harness/rejection-before-completion.js")).toEqual({
      harness: "ERROR: Unhandled rejection: before completion",
      late: [],
      stale: [],
    });
  });
});
