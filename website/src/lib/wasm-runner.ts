/**
 * One playground run on a version's WebAssembly module: the same arguments,
 * input and response body as the API route that spawns the native binary
 * (`goccia-api.ts`), with `wasi-shim.ts` in place of the process.
 *
 * The browser runs this in a Web Worker (`src/workers/wasm-runner.worker.ts`);
 * the tests run it in Node against a real module. No Node or DOM imports.
 */

import { ALLOWED_HOSTS } from "@/lib/engine-args";
import {
  buildRunnerArgs,
  MAX_OUTPUT_BYTES,
  TEST_FILE_NAME,
  TEST_RESULT_FILE_NAME,
} from "@/lib/runner-protocol";
import {
  GUEST_DIRECTORY,
  GUEST_FILES,
  guestRunBody,
  type WasmRunRequest,
} from "@/lib/wasm-worker-protocol";
import {
  createXhrFetchDevice,
  type XhrConstructor,
} from "../../../packages/gocciascript/src/fetch-device";
import { runWasi } from "../../../packages/gocciascript/src/wasi-shim";
import { onlyTo } from "../../../scripts/lib/fetch-device-net.mjs";

/** The most a file the module writes (the test report) may grow to. */
const MAX_GUEST_FILE_BYTES = 16 * 1024 * 1024;

/** Whether the arguments let the script reach the network: then the module
 *  is offered the fetch device, for the hosts the server allows too. */
function allowsNetwork(args: string[]): boolean {
  return args.some(
    (arg) => arg.startsWith("--allow-net=") || arg === "--allowed-host",
  );
}

/** Run `request` in a fresh instance of `module`. `onStart` fires once the
 *  module is instantiated, just before it runs, so a caller can start its
 *  wall-clock limit there rather than while the module loads; `onOutput`
 *  receives stdout and stderr as the module writes them. A run that allows
 *  the network performs the script's requests with `XMLHttpRequest` (the
 *  worker's own, or the one given) through the fetch device. `icuData`
 *  offers ICU's data file, which `load` gives on the module's first use of
 *  ICU (`docs/webassembly.md#icu`). */
export async function runWasmRequest(
  module: WebAssembly.Module,
  request: WasmRunRequest,
  hooks: {
    onStart?: () => void;
    onOutput?: (stream: "stdout" | "stderr", data: Uint8Array) => void;
    XMLHttpRequest?: XhrConstructor;
    icuData?: { name: string; load: () => Uint8Array | null };
    onHostWait?: (waiting: boolean) => void;
  } = {},
): Promise<Record<string, unknown>> {
  const encoder = new TextEncoder();
  const decoder = new TextDecoder();
  const { args, resultFile } = buildRunnerArgs(
    request.kind,
    request.options,
    request.features,
    GUEST_FILES,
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
    fetchDevice: allowsNetwork(args)
      ? createXhrFetchDevice({
          net: [onlyTo(ALLOWED_HOSTS)],
          XMLHttpRequest: hooks.XMLHttpRequest,
        })
      : undefined,
    icuData: hooks.icuData,
    onHostWait: hooks.onHostWait,
    onStart: hooks.onStart,
    onOutput: hooks.onOutput,
  });

  const stdout = decoder.decode(result.stdout);
  // The API reads the report file when the runner writes one; a run that
  // never wrote it has none.
  const reportFile = result.files[TEST_RESULT_FILE_NAME];
  return guestRunBody(request, {
    report: resultFile
      ? reportFile
        ? decoder.decode(reportFile)
        : null
      : stdout,
    stdout,
    stderr: decoder.decode(result.stderr),
    exitCode: result.exitCode,
    signal: result.killed ? "SIGKILL" : null,
    truncated: result.stdoutTruncated,
    trap: result.trap,
  });
}
