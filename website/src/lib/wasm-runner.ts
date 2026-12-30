/**
 * One run on a version's WebAssembly module, with `wasi-shim.ts` in place of
 * the process. A playground run has the same arguments, input and response body
 * as the API route that spawns the native binary (`goccia-api.ts`). A run of the
 * Sandbox or the Examples page has the arguments and files that page shows.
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
  SANDBOX_DIRECTORY,
  type WasmRunRequest,
} from "@/lib/wasm-worker-protocol";
import {
  createXhrFetchDevice,
  type FetchDeviceHandler,
  parseFetchDeviceRequest,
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

/** What the module is started with. `hosts` are the ones a script may reach, or
 *  null when it has no network. */
function invocation(request: WasmRunRequest) {
  const encoder = new TextEncoder();
  const empty = new Uint8Array(0);
  if (request.kind === "sandbox") {
    return {
      program: request.program ?? "GocciaRunner",
      args: request.args,
      resultFile: null,
      stdin: empty,
      directory: SANDBOX_DIRECTORY,
      files: Object.fromEntries(
        Object.entries(request.files).map(([name, text]) => [
          name,
          encoder.encode(text),
        ]),
      ),
      hosts: request.allowNet.length > 0 ? request.allowNet : null,
    };
  }
  const { args, resultFile } = buildRunnerArgs(
    request.kind,
    request.options,
    request.features,
    GUEST_FILES,
  );
  const source = encoder.encode(request.code);
  const execute = request.kind === "execute";
  return {
    program: execute ? "GocciaRunner" : "GocciaTestRunner",
    args,
    resultFile,
    stdin: execute ? source : empty,
    directory: GUEST_DIRECTORY,
    files: (execute ? {} : { [TEST_FILE_NAME]: source }) as Record<
      string,
      Uint8Array
    >,
    hosts: allowsNetwork(args) ? ALLOWED_HOSTS : null,
  };
}

/** `device`, saying which address it waits for. */
const announced =
  (
    device: FetchDeviceHandler,
    onHostWait: (waiting: boolean, url?: string) => void,
  ): FetchDeviceHandler =>
  (bytes) => {
    onHostWait(true, parseFetchDeviceRequest(bytes)?.url);
    try {
      return device(bytes);
    } finally {
      onHostWait(false);
    }
  };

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
    onHostWait?: (waiting: boolean, url?: string) => void;
  } = {},
): Promise<Record<string, unknown>> {
  const decoder = new TextDecoder();
  const { program, args, resultFile, stdin, directory, files, hosts } =
    invocation(request);

  const device = hosts
    ? createXhrFetchDevice({
        net: [onlyTo(hosts)],
        XMLHttpRequest: hooks.XMLHttpRequest,
      })
    : undefined;
  const isSandbox = request.kind === "sandbox";
  const hasFreeDownloads = isSandbox && request.hasFreeDownloads;
  const outputLimit = (isSandbox && request.outputLimit) || MAX_OUTPUT_BYTES;

  const result = await runWasi(module, {
    args: [program, ...args],
    env: { NO_COLOR: "1" },
    stdin,
    preopen: { path: directory, files },
    stdoutLimit: outputLimit,
    stderrLimit: outputLimit,
    fileSizeLimit: MAX_GUEST_FILE_BYTES,
    fetchDevice:
      device && hasFreeDownloads && hooks.onHostWait
        ? announced(device, hooks.onHostWait)
        : device,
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
    files: isSandbox
      ? Object.fromEntries(
          Object.entries(result.files).map(([name, bytes]) => [
            name,
            decoder.decode(bytes),
          ]),
        )
      : undefined,
    trap: result.trap,
  });
}
