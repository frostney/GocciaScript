/*---
description: helpers/wpt-harness.js reports the subtests declared after a WPT test file finished loading
---*/

// Not generated: a regression test of the adapter itself. testharness.js
// drops a subtest declared after it has completed, so the adapter records the
// declarations made once the file has loaded, through a saved reference to a
// registration function or a completion callback too.
import { runnerDescribe, runnerExpect, runnerTest } from "../helpers/wpt-environment.js";
import { endLoading, harnessProblems } from "../helpers/wpt-harness.js";

const savedTest = test;
test(() => {}, "declared while loading");
add_completion_callback(() => {
  test(() => {}, "declared in a completion callback");
});
endLoading();
test(() => {}, "declared after loading");
Promise.resolve().then(() => {
  test(() => {}, "declared after completion");
  savedTest(() => {}, "declared after completion through a saved reference");
  async_test("an async_test declared after completion");
  promise_test(async () => {}, "a promise_test declared after completion");
  generate_tests(() => {}, [["generated after completion"]]);
});
done();

runnerDescribe("helpers/wpt-harness.js", () => {
  runnerTest("reports each subtest declared after loading, before and after testharness.js completed", async () => {
    runnerExpect(await harnessProblems("harness/late-subtests.js")).toEqual({
      harness: "OK",
      late: [
        "declared after loading",
        "declared in a completion callback",
        "declared after completion",
        "declared after completion through a saved reference",
        "an async_test declared after completion",
        "a promise_test declared after completion",
        "generated after completion",
      ],
      stale: [],
    });
  });
});
