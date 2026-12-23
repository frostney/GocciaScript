// The engines of the Performance Barometer's AWFY and JetStream reports that
// joined after the first reports: the Goccia interpreter (GOCCIA_JIT=0, ADR
// 0226), the interpreter-class comparators (ADR 0178) and JSC with its JIT
// (ADR 0234). A report is held to them only when it lists them, so older
// reports are not failed for lacking them.
export const LATER_REPORT_ENGINES = [
  "goccia-interpreter",
  "node-jitless",
  "jsc",
  "jsc-jit",
] as const;

// The names the Performance page and its Markdown alternate give the suites and
// the engines they compare with QuickJS.
export const PERFORMANCE_SUITE_LABELS = {
  awfy: "Are We Fast Yet",
  jetstream: "JetStream 3",
} as const;

export const PERFORMANCE_ENGINE_LABELS = {
  gocciaInterpreterOverQuickjs: "Goccia interpreter",
  gocciaJitOverQuickjs: "Goccia with JIT",
  nodeJitlessOverQuickjs: "Node.js --jitless (no JIT)",
  jscOverQuickjs: "JSC (no JIT)",
  nodeOverQuickjs: "Node.js with JIT",
  jscJitOverQuickjs: "JSC with JIT",
} as const;

// Each engine's geomean ratio over QuickJS, as a daily summary carries it.
// `goccia` is the default production build (with the JIT on Linux x86-64) and
// `gocciaInterpreter` the same binary with GOCCIA_JIT=0. `jsc` is JSC with its
// JIT off and `jscJit` with it on (ADR 0234).
export type QuickjsRatios = {
  goccia: number | null;
  gocciaInterpreter: number | null;
  nodeJitless: number | null;
  jsc: number | null;
  node: number | null;
  jscJit: number | null;
};

// Main CI's `goccia` engine is the default production build, measured on
// Linux x86-64. That build has run hot code through the JIT since #2187
// (e938dfa5). Its merge commit was pushed at this time, which is the run time
// CI records for it (`repository.pushed_at`, a second before GitHub's
// merged_at); every earlier run's build had no JIT, so a
// `goccia` result from an earlier run measured the interpreter. CI has
// measured the interpreter of a JIT build on its own, as `goccia-interpreter`
// (GOCCIA_JIT=0), since ADR 0226.
export const GOCCIA_JIT_DEFAULT_SINCE = "2026-11-26T19:53:49Z";

// The moment above as the page states it. A literal, so the server and the
// browser render the same text whatever their Intl data; a test checks that
// it names the same minute as GOCCIA_JIT_DEFAULT_SINCE.
export const GOCCIA_JIT_DEFAULT_SINCE_LABEL =
  "#2187 merged (November 26, 2026 at 19:53 UTC)";

// A ratio or measurement worth showing: a finite positive number, else null.
export function finitePositive(value: unknown): number | null {
  return typeof value === "number" && Number.isFinite(value) && value > 0
    ? value
    : null;
}
