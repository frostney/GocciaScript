/**
 * What the page and the browser runner's worker say to each other, and the
 * guest layout both need to read a run's output: where a test run's file
 * lives, and how a run's private paths are hidden. No Node or DOM imports,
 * and no WASI host, so the page's bundle stays small.
 */

import type { EngineArgsOptions } from "@/lib/engine-args";
import {
  buildResponseBody,
  type InvocationPaths,
  PUBLIC_TEST_FILE_NAME,
  parseRunnerReport,
  type RunnerKind,
  TEST_FILE_NAME,
  TEST_RESULT_FILE_NAME,
} from "@/lib/runner-protocol";
import type { VendorFeatureSet } from "@/lib/vendor-manifest";

export type PlaygroundRunRequest = {
  kind: RunnerKind;
  code: string;
  options: EngineArgsOptions;
  /** The version's advertised flags, from the manifest, as the API uses. */
  features: VendorFeatureSet | undefined;
};

/** A run as the Sandbox and Examples pages show it: the arguments are the ones
 *  on the page, relative to the directory with the files. */
export type SandboxRunRequest = {
  kind: "sandbox";
  /** GocciaRunner when it is left out. */
  program?: GuestProgram;
  args: string[];
  files: Record<string, string>;
  /** The hosts `args` allows, where the browser may send requests. */
  allowNet: string[];
  /** The run's time stands still while it waits for one of them. */
  hasFreeDownloads?: boolean;
  /** The most it may print on either stream, in bytes. */
  outputLimit?: number;
};

export type GuestProgram = "GocciaRunner" | "GocciaTestRunner";

export type WasmRunRequest = PlaygroundRunRequest | SandboxRunRequest;

/** The page asks the worker for one run on the module at `moduleUrl`,
 *  offering it ICU's data file at `icuDataUrl` when the version has one. */
export type WasmWorkerRequest = {
  type: "run";
  id: number;
  moduleUrl: string;
  icuDataUrl?: string;
  request: WasmRunRequest;
};

/** A version's module, and ICU's data file its archive carries, if any. */
export type BrowserModule = { url: string; icuDataUrl?: string };

/** What the worker reports back: `loading` when it takes the run and with
 *  each piece of the module that arrives, `started` once the module is loaded
 *  and about to run (the page's wall-clock limit starts here), `output` with
 *  each piece of stdout or stderr as the module writes it, then `result`
 *  with the response body, or `failed` when the module could not be loaded
 *  or run at all. */
export type WasmWorkerResponse =
  | { type: "loading"; id: number }
  | { type: "started"; id: number }
  | {
      type: "output";
      id: number;
      stream: "stdout" | "stderr";
      data: Uint8Array;
    }
  | { type: "result"; id: number; body: Record<string, unknown> }
  /** The host is loading a file for the module (ICU's data, or the `url` the
   *  script asked for) and the run's time stands still until `waiting` is false
   *  again. */
  | { type: "waiting"; id: number; waiting: boolean; url?: string }
  /** `status` is the server's answer to the request for the module. A 404
   *  usually means a newer deployment replaced the module the page has. */
  | { type: "failed"; id: number; message: string; status?: number };

/** The preopened directory a test run's file lives in. Like the API's
 *  temporary directory, the response shows it as `<tmp>`. */
export const GUEST_DIRECTORY = "/tmp/goccia-playground";

/** The directory a sandbox run's files are in. */
export const SANDBOX_DIRECTORY = "/work";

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

export type GuestRunOutcome = {
  /** The runner's report as written (the result file, or stdout when the
   *  report goes there), or `null` when there is none to read. */
  report: string | null;
  stdout: string;
  stderr: string;
  exitCode: number | null;
  signal: string | null;
  truncated: boolean;
  /** The files of its directory when it ended. */
  files?: Record<string, string>;
  /** What the module trapped with, if it did. */
  trap?: { name: string; message: string } | null;
};

/** The response body for one browser run, built as the API builds it, with
 *  a trap, which a native binary never has, reported as the run's error. */
export function guestRunBody(
  request: WasmRunRequest,
  outcome: GuestRunOutcome,
): Record<string, unknown> {
  if (request.kind === "sandbox") {
    const { stdout, stderr, exitCode, signal, trap, files } = outcome;
    return {
      stdout,
      stderr: trap ? `${stderr}${trap.name}: ${trap.message}\n` : stderr,
      exitCode,
      signal,
      ...(files ? { files } : {}),
    };
  }
  const body = buildResponseBody(
    request.kind,
    guestInvocationPaths(request.kind),
    outcome.report === null ? null : parseRunnerReport(outcome.report),
    outcome.stdout,
    outcome.stderr,
    outcome.exitCode,
    outcome.signal,
    outcome.truncated,
  );
  // The module overflowed the host's stack (or trapped otherwise), which
  // ends the instance; the next run gets a fresh one.
  if (outcome.trap && !body.error) {
    body.error = {
      type: outcome.trap.name,
      name: outcome.trap.name,
      message: `${outcome.trap.message} (the WebAssembly module trapped; the next run starts a fresh instance)`,
    };
  }
  return body;
}

/** What the API route answers when its kill timer stops a run: the process
 *  was killed, the output it had written is kept, and the run counts as
 *  truncated. An execute run's report is read from that partial stdout, as
 *  the API reads it; a test run's report goes to a file (every test runner
 *  with WebAssembly modules takes `--output`), which went with the worker.
 *  The browser runner answers so when its wall-clock limit ends the worker,
 *  with the output the worker had passed on. */
export function killedRunBody(
  request: WasmRunRequest,
  stdout: string,
  stderr: string,
): Record<string, unknown> {
  return guestRunBody(request, {
    report: request.kind === "execute" ? stdout : null,
    stdout,
    stderr,
    exitCode: null,
    signal: "SIGKILL",
    truncated: true,
  });
}
