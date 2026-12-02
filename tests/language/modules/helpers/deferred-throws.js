// Throws during module evaluation. GocciaTestRunner does not collect files in
// helpers/, so only the tests that import it evaluate it.
throw new Error("deferred module failed");

export const unreached = true;
