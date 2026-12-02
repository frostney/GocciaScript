/**
 * What the page and the browser runner's worker say to each other, and the
 * guest layout both need to read a run's output: where a test run's file
 * lives, and how a run's private paths are hidden. No Node or DOM imports,
 * and no WASI host, so the page's bundle stays small.
 */

import type { EngineArgsOptions } from "@/lib/engine-args";
import {
  buildResponseBody,
  buildRunnerArgs,
  type InvocationPaths,
  PUBLIC_TEST_FILE_NAME,
  parseRunnerReport,
  type RunnerKind,
  TEST_FILE_NAME,
  TEST_RESULT_FILE_NAME,
} from "@/lib/runner-protocol";
import type { VendorFeatureSet } from "@/lib/vendor-manifest";

export type WasmRunRequest = {
  kind: RunnerKind;
  code: string;
  options: EngineArgsOptions;
  /** The version's advertised flags, from the manifest, as the API uses. */
  features: VendorFeatureSet | undefined;
};

/** The page asks the worker for one run on the module at `moduleUrl`. */
export type WasmWorkerRequest = {
  type: "run";
  id: number;
  moduleUrl: string;
  request: WasmRunRequest;
};

/** What the worker reports back: `started` once the module is loaded and
 *  about to run (the page's wall-clock limit starts here), `output` with
 *  each piece of stdout or stderr as the module writes it, then `result`
 *  with the response body, or `failed` when the module could not be loaded
 *  or run at all. */
export type WasmWorkerResponse =
  | { type: "started"; id: number }
  | {
      type: "output";
      id: number;
      stream: "stdout" | "stderr";
      data: Uint8Array;
    }
  | { type: "result"; id: number; body: Record<string, unknown> }
  | { type: "failed"; id: number; message: string };

/** The preopened directory a test run's file lives in. Like the API's
 *  temporary directory, the response shows it as `<tmp>`. */
export const GUEST_DIRECTORY = "/tmp/goccia-playground";

export const GUEST_FILES = {
  testFile: `${GUEST_DIRECTORY}/${TEST_FILE_NAME}`,
  resultFile: `${GUEST_DIRECTORY}/${TEST_RESULT_FILE_NAME}`,
};

/** The private paths a run's response hides, as the API hides its own. */
export function guestInvocationPaths(kind: RunnerKind): InvocationPaths {
  return kind === "test"
    ? {
        privateDirectory: GUEST_DIRECTORY,
        privateFileName: GUEST_FILES.testFile,
        publicFileName: PUBLIC_TEST_FILE_NAME,
      }
    : {};
}

/** What the API route answers when its kill timer stops a run: the process
 *  was killed, the output it had written is kept, and the run counts as
 *  truncated. The report is read from that partial stdout where the API
 *  reads it from stdout too; a test report written to a file is not there.
 *  The browser runner answers the same when its wall-clock limit ends the
 *  worker, with the output the worker had passed on. */
export function killedRunBody(
  request: WasmRunRequest,
  stdoutText: string,
  stderrText: string,
): Record<string, unknown> {
  const { resultFile } = buildRunnerArgs(
    request.kind,
    request.options,
    request.features,
    GUEST_FILES,
  );
  return buildResponseBody(
    request.kind,
    guestInvocationPaths(request.kind),
    resultFile ? null : parseRunnerReport(stdoutText),
    stdoutText,
    stderrText,
    null,
    "SIGKILL",
    true,
  );
}
