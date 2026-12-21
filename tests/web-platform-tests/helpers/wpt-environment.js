// The global environment testharness.js (helpers/testharness.js) runs in. It
// is evaluated before testharness.js, which wpt-harness.js imports after it.
//
// testharness.js replaces the global test() with its own, so the runner's
// registrars are kept here first. testharness.js reads the global object as
// `self`, and the suites read `GLOBAL` as the wrappers web-platform-tests
// itself serves set it (tools/serve/serve.py). GocciaScript is neither a
// window nor a worker, so testharness.js picks its ShellTestEnvironment.
export const runnerDescribe = globalThis.describe;
export const runnerTest = globalThis.test;
export const runnerExpect = globalThis.expect;

globalThis.self = globalThis;
globalThis.GLOBAL = {
  isWindow: () => false,
  isWorker: () => false,
  isShadowRealm: () => false,
};
