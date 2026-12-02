/**
 * One playground run on a version's WebAssembly module: the same arguments,
 * input and response body as the API route that spawns the native binary
 * (`goccia-api.ts`), with `wasi-shim.ts` in place of the process.
 *
 * The browser runs this in a Web Worker (`src/workers/wasm-runner.worker.ts`);
 * the tests run it in Node against a real module. No Node or DOM imports.
 */

import type { EngineArgsOptions } from "@/lib/engine-args";
import {
  buildResponseBody,
  buildRunnerArgs,
  type InvocationPaths,
  MAX_OUTPUT_BYTES,
  PUBLIC_TEST_FILE_NAME,
  parseRunnerReport,
  type RunnerKind,
  TEST_FILE_NAME,
  TEST_RESULT_FILE_NAME,
} from "@/lib/runner-protocol";
import type { VendorFeatureSet } from "@/lib/vendor-manifest";
import { runWasi } from "@/lib/wasi-shim";

export type WasmRunRequest = {
  kind: RunnerKind;
  code: string;
  options: EngineArgsOptions;
  /** The version's advertised flags, from the manifest, as the API uses. */
  features: VendorFeatureSet | undefined;
};

/** The preopened directory a test run's file lives in. Like the API's
 *  temporary directory, the response shows it as `<tmp>`. */
export const GUEST_DIRECTORY = "/tmp/goccia-playground";

/** The most a file the module writes (the test report) may grow to. */
const MAX_GUEST_FILE_BYTES = 16 * 1024 * 1024;

const TEST_FILE = `${GUEST_DIRECTORY}/${TEST_FILE_NAME}`;
const RESULT_FILE = `${GUEST_DIRECTORY}/${TEST_RESULT_FILE_NAME}`;

function invocationPaths(kind: RunnerKind): InvocationPaths {
  return kind === "test"
    ? {
        privateDirectory: GUEST_DIRECTORY,
        privateFileName: TEST_FILE,
        publicFileName: PUBLIC_TEST_FILE_NAME,
      }
    : {};
}

/** Run `request` in a fresh instance of `module`. `onStart` fires once the
 *  module is instantiated, just before it runs, so a caller can start its
 *  wall-clock limit there rather than while the module loads. */
export async function runWasmRequest(
  module: WebAssembly.Module,
  request: WasmRunRequest,
  onStart?: () => void,
): Promise<Record<string, unknown>> {
  const encoder = new TextEncoder();
  const decoder = new TextDecoder();
  const { args, resultFile } = buildRunnerArgs(
    request.kind,
    request.options,
    request.features,
    { testFile: TEST_FILE, resultFile: RESULT_FILE },
  );
  const execute = request.kind === "execute";
  const source = encoder.encode(request.code);

  const result = await runWasi(module, {
    args: [execute ? "GocciaRunner" : "GocciaTestRunner", ...args],
    env: { NO_COLOR: "1" },
    stdin: execute ? source : new Uint8Array(0),
    preopen: {
      path: GUEST_DIRECTORY,
      files: execute ? {} : { [TEST_FILE_NAME]: source },
    },
    stdoutLimit: MAX_OUTPUT_BYTES,
    stderrLimit: MAX_OUTPUT_BYTES,
    fileSizeLimit: MAX_GUEST_FILE_BYTES,
    onStart,
  });

  const stdoutText = decoder.decode(result.stdout);
  const stderrText = decoder.decode(result.stderr);
  let parsed: unknown | null;
  if (resultFile) {
    // The API reads the report file; a run that never wrote it has none.
    const report = result.files[TEST_RESULT_FILE_NAME];
    parsed = report ? parseRunnerReport(decoder.decode(report)) : null;
  } else {
    parsed = parseRunnerReport(stdoutText);
  }

  const body = buildResponseBody(
    request.kind,
    invocationPaths(request.kind),
    parsed,
    stdoutText,
    stderrText,
    result.exitCode,
    result.killed ? "SIGKILL" : null,
    result.stdoutTruncated,
  );

  // A native binary has no equivalent: the module overflowed the host's
  // stack (or trapped otherwise), which ends the instance. Report it as the
  // run's error; the next run gets a fresh instance.
  if (result.trap && !body.error) {
    body.error = {
      type: result.trap.name,
      name: result.trap.name,
      message: `${result.trap.message} (the WebAssembly module trapped; the next run starts a fresh instance)`,
    };
  }
  return body;
}
