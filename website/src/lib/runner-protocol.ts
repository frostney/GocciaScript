/**
 * How the playground talks to a runner: the arguments it passes and how it
 * turns the runner's JSON output into the response body the playground reads.
 *
 * Two hosts use it, so the two produce the same request and the same shape:
 *
 *   - the API routes (`goccia-api.ts`), which spawn a vendored native binary;
 *   - the browser runner (`wasm-runner.ts`), which runs the same version's
 *     WebAssembly module in a Web Worker.
 *
 * It has no Node or DOM imports, so it bundles into both.
 */

import { buildEngineArgs, type EngineArgsOptions } from "@/lib/engine-args";
import type { MemoryJson } from "@/lib/format-memory";
import { isFlagSupported, type VendorFeatureSet } from "@/lib/vendor-manifest";

export type RunnerKind = "execute" | "test";

/** The byte cap on each of stdout and stderr. Past it on stdout the run is
 *  stopped and marked truncated; past it on stderr the rest is dropped. */
export const MAX_OUTPUT_BYTES = 256 * 1024;

/** The test runner's input file name, which the response shows in place of
 *  the private path the host wrote it to. */
export const TEST_FILE_NAME = "inline-test.js";
export const TEST_RESULT_FILE_NAME = "results.json";
export const PUBLIC_TEST_FILE_NAME = `<${TEST_FILE_NAME}>`;

export type TimingJson = {
  lex_ms?: number;
  parse_ms?: number;
  compile_ms?: number;
  exec_ms?: number;
  total_ms?: number;
  lex_ns?: number;
  parse_ns?: number;
  compile_ns?: number;
  exec_ns?: number;
  total_ns?: number;
};

/** Where a test run's private files live, so the response can hide them:
 *  `privateFileName` becomes `publicFileName` and `privateDirectory` becomes
 *  `<tmp>`. An execute run reads stdin and has none. */
export type InvocationPaths = {
  privateDirectory?: string;
  privateFileName?: string;
  publicFileName?: string;
};

export function runnerBinaryKind(kind: RunnerKind): "loader" | "testRunner" {
  return kind === "execute" ? "loader" : "testRunner";
}

/** The runner's argument list, after the binary name. Each infrastructure
 *  flag is gated on the binary's advertised `features`.
 *
 *  - execute: the source arrives on stdin; `--output=json` (when supported)
 *    makes stdout the JSON report.
 *  - test: the source is the file `testFile`; `--output=<resultFile>` (when
 *    supported) writes the report there, and the host reads stdout
 *    otherwise. `resultFile` is `undefined` in the result when the binary
 *    takes no `--output`. */
export function buildRunnerArgs(
  kind: RunnerKind,
  options: EngineArgsOptions,
  features: VendorFeatureSet | undefined,
  files: { testFile: string; resultFile: string },
): { args: string[]; resultFile?: string } {
  const engineArgs = buildEngineArgs(options, features, runnerBinaryKind(kind));

  if (kind === "execute") {
    const args: string[] = [];
    if (isFlagSupported(features, "--output", "loader")) {
      args.push("--output=json");
    }
    args.push(...engineArgs);
    return { args };
  }

  // Build the test-runner arg list defensively: each flag is gated against
  // the binary's probed feature set. When `--output=<path>` isn't supported
  // the host falls back to parsing stdout.
  const args: string[] = [files.testFile];
  if (isFlagSupported(features, "--no-progress", "testRunner")) {
    args.push("--no-progress");
  }
  if (isFlagSupported(features, "--no-results", "testRunner")) {
    args.push("--no-results");
  }
  let resultFile: string | undefined;
  if (isFlagSupported(features, "--output", "testRunner")) {
    args.push(`--output=${files.resultFile}`);
    resultFile = files.resultFile;
  }
  args.push(...engineArgs);
  return { args, resultFile };
}

export function asRecord(value: unknown): Record<string, unknown> | null {
  if (value && typeof value === "object" && !Array.isArray(value)) {
    return value as Record<string, unknown>;
  }
  return null;
}

function optionalString(value: unknown): string | undefined {
  return typeof value === "string" && value.length > 0 ? value : undefined;
}

function outputToText(value: unknown): string {
  if (typeof value === "string") return value;
  if (Array.isArray(value)) {
    return value
      .map((line) => (typeof line === "string" ? line : String(line)))
      .join("\n");
  }
  return "";
}

function numberField(
  record: Record<string, unknown>,
  key: string,
): number | undefined {
  const value = record[key];
  return typeof value === "number" && Number.isFinite(value)
    ? value
    : undefined;
}

export function normalizeTiming(value: unknown): TimingJson | null {
  const record = asRecord(value);
  if (!record) return null;

  const timing: TimingJson = {};
  for (const key of [
    "lex_ms",
    "parse_ms",
    "compile_ms",
    "exec_ms",
    "total_ms",
    "lex_ns",
    "parse_ns",
    "compile_ns",
    "exec_ns",
    "total_ns",
  ] as const) {
    const field = numberField(record, key);
    if (field !== undefined) timing[key] = field;
  }

  if (timing.lex_ms === undefined && timing.lex_ns !== undefined) {
    timing.lex_ms = timing.lex_ns / 1_000_000;
  }
  if (timing.parse_ms === undefined && timing.parse_ns !== undefined) {
    timing.parse_ms = timing.parse_ns / 1_000_000;
  }
  if (timing.compile_ms === undefined && timing.compile_ns !== undefined) {
    timing.compile_ms = timing.compile_ns / 1_000_000;
  }
  if (timing.exec_ms === undefined && timing.exec_ns !== undefined) {
    timing.exec_ms = timing.exec_ns / 1_000_000;
  }
  if (timing.total_ms === undefined && timing.total_ns !== undefined) {
    timing.total_ms = timing.total_ns / 1_000_000;
  }

  return Object.keys(timing).length > 0 ? timing : null;
}

/** Milliseconds the script itself spent (lex + parse + compile + execute),
 *  excluding engine startup. Falls back to `total_ms` when phase timings are
 *  absent (such as minimal or legacy reports). */
export function scriptDurationMs(
  timing: TimingJson | null | undefined,
): number | undefined {
  if (!timing) return undefined;
  if (
    timing.lex_ms !== undefined ||
    timing.parse_ms !== undefined ||
    timing.compile_ms !== undefined ||
    timing.exec_ms !== undefined
  ) {
    return (
      (timing.lex_ms ?? 0) +
      (timing.parse_ms ?? 0) +
      (timing.compile_ms ?? 0) +
      (timing.exec_ms ?? 0)
    );
  }
  return timing.total_ms;
}

export function normalizeMemory(value: unknown): MemoryJson | null {
  const record = asRecord(value);
  if (!record) return null;

  const result: MemoryJson = {};

  const gcRecord = asRecord(record.gc);
  if (gcRecord) {
    const gc: NonNullable<MemoryJson["gc"]> = {};
    for (const key of [
      "peakLiveBytes",
      "allocatedDuringRunBytes",
      "collections",
      "collectedObjects",
    ] as const) {
      const field = numberField(gcRecord, key);
      if (field !== undefined) gc[key] = field;
    }
    if (Object.keys(gc).length > 0) result.gc = gc;
  }

  // Preserve `heap.deltaAllocatedBytes` as a diagnostic field on the
  // normalized payload for API/older-version compatibility; the playground's
  // tail line renders `memory.gc` instead (see ADR 0253).
  const heapRecord = asRecord(record.heap);
  if (heapRecord) {
    const deltaAllocatedBytes = numberField(heapRecord, "deltaAllocatedBytes");
    if (deltaAllocatedBytes !== undefined) {
      result.heap = { deltaAllocatedBytes };
    }
  }

  if (!result.gc && !result.heap) return null;
  return result;
}

function firstFileResult(record: Record<string, unknown> | null): unknown {
  const files = record?.files;
  if (!Array.isArray(files)) return undefined;
  const first = asRecord(files[0]);
  return first?.result;
}

export function errorName(error: unknown): string | null {
  const record = asRecord(error);
  if (!record) return null;
  return optionalString(record.name) ?? optionalString(record.type) ?? null;
}

export function numericProperty(
  record: Record<string, unknown> | null,
  key: string,
): number | null {
  const value = record?.[key];
  return typeof value === "number" && Number.isFinite(value) ? value : null;
}

function replaceAllText(value: string, search: string, replacement: string) {
  return value.split(search).join(replacement);
}

function sanitizeInvocationString(
  value: string,
  invocation: InvocationPaths,
): string {
  let sanitized = value;
  if (invocation.privateFileName && invocation.publicFileName) {
    sanitized = replaceAllText(
      sanitized,
      invocation.privateFileName,
      invocation.publicFileName,
    );
  }
  if (invocation.privateDirectory) {
    sanitized = replaceAllText(sanitized, invocation.privateDirectory, "<tmp>");
  }
  return sanitized;
}

function sanitizeInvocationValue(
  value: unknown,
  invocation: InvocationPaths,
): unknown {
  if (typeof value === "string") {
    return sanitizeInvocationString(value, invocation);
  }
  if (Array.isArray(value)) {
    return value.map((item) => sanitizeInvocationValue(item, invocation));
  }
  const record = asRecord(value);
  if (!record) return value;
  return Object.fromEntries(
    Object.entries(record).map(([key, item]) => [
      key,
      sanitizeInvocationValue(item, invocation),
    ]),
  );
}

/** Parse the runner's report, or `null` when it is not JSON. */
export function parseRunnerReport(payload: string): unknown | null {
  try {
    return JSON.parse(payload);
  } catch {
    return null;
  }
}

function buildExecuteResponseBody(
  parsed: unknown | null,
  stdoutText: string,
  stderrText: string,
  exitCode: number | null,
  signal: string | null,
  truncated: boolean,
): Record<string, unknown> {
  const record = asRecord(parsed);
  const timing = normalizeTiming(record?.timing);
  const memory = normalizeMemory(record?.memory);
  return {
    ok: typeof record?.ok === "boolean" ? record.ok : false,
    value: record?.value ?? firstFileResult(record) ?? null,
    output: outputToText(record?.output),
    error: record?.error ?? null,
    timing,
    memory,
    exitCode,
    signal,
    truncated,
    stderr: stderrText || optionalString(record?.stderr),
    rawStdout: parsed ? undefined : stdoutText || undefined,
  };
}

function buildTestResponseBody(
  parsed: unknown | null,
  stdoutText: string,
  stderrText: string,
  exitCode: number | null,
  signal: string | null,
  truncated: boolean,
): Record<string, unknown> {
  const record = asRecord(parsed);
  if (!record) {
    return {
      ok: false,
      error: null,
      timing: null,
      memory: null,
      exitCode,
      signal,
      truncated,
      stderr: stderrText || undefined,
      rawStdout: stdoutText || undefined,
    };
  }

  return {
    ...record,
    output: outputToText(record.output),
    stdout: stdoutText || optionalString(record.stdout) || "",
    stderr: stderrText || optionalString(record.stderr),
    timing: normalizeTiming(record.timing),
    memory: normalizeMemory(record.memory),
    exitCode,
    signal,
    truncated,
  };
}

/** The response body for one run. `parsed` is the runner's report (or
 *  `null`), `exitCode`/`signal` how the process ended, and `truncated`
 *  whether output hit its cap or the host's kill timer stopped the run. A
 *  test run's strings have its private paths replaced. */
export function buildResponseBody(
  kind: RunnerKind,
  invocation: InvocationPaths,
  parsed: unknown | null,
  stdoutText: string,
  stderrText: string,
  exitCode: number | null,
  signal: string | null,
  truncated: boolean,
): Record<string, unknown> {
  const responseParsed =
    kind === "test" ? sanitizeInvocationValue(parsed, invocation) : parsed;
  const responseStdoutText =
    kind === "test"
      ? sanitizeInvocationString(stdoutText, invocation)
      : stdoutText;
  const responseStderrText =
    kind === "test"
      ? sanitizeInvocationString(stderrText, invocation)
      : stderrText;

  if (kind === "execute") {
    return buildExecuteResponseBody(
      responseParsed,
      responseStdoutText,
      responseStderrText,
      exitCode,
      signal,
      truncated,
    );
  }

  return buildTestResponseBody(
    responseParsed,
    responseStdoutText,
    responseStderrText,
    exitCode,
    signal,
    truncated,
  );
}
