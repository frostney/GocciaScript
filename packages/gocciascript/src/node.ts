/**
 * `gocciascript` on Node.
 */

import { readFile } from "node:fs/promises";
import { availableParallelism } from "node:os";
import { setFlagsFromString } from "node:v8";
import { MessageChannel, Worker } from "node:worker_threads";
import { brotliDecompressSync } from "node:zlib";
import {
  networkErrorAnswer,
  parseFetchDeviceRequest,
} from "../../../scripts/lib/fetch-device-codec.mjs";
import { answer as performRequest } from "../../../scripts/lib/fetch-device-perform.mjs";
import { createRunner, type WorkerHandle } from "./runner";
import type { RunOptions, RunResult, RunSourceOptions } from "./types";
import { browserSupportsWasmExceptions } from "./wasm-capabilities";
import { CELL, type RunMessage, type WorkerMessage } from "./worker-messages";

/** The file beside this one or, where a bundler left it behind, the same bytes
 *  from the JavaScript file the package has for that. */
async function readAsset(
  url: () => URL,
  embedded: () => Promise<{ default: string }>,
): Promise<Uint8Array> {
  try {
    return await readFile(url());
  } catch {
    const { default: text } = await embedded();
    return brotliDecompressSync(Buffer.from(text, "base64"));
  }
}

async function compileModule(): Promise<WebAssembly.Module> {
  // Node 22 and 24 up to 24.14 have the module's exceptions behind a flag.
  if (
    !browserSupportsWasmExceptions() &&
    Number.parseInt(process.versions.node, 10) >= 22
  )
    setFlagsFromString("--experimental-wasm-exnref");
  if (!browserSupportsWasmExceptions())
    throw new Error(
      `gocciascript needs Node 22.12 or newer, and this is ${process.version}`,
    );
  const bytes = await readAsset(
    () => new URL("./GocciaRunner.wasm", import.meta.url),
    // @ts-expect-error scripts/build.ts writes the file
    () => import("./GocciaRunner.wasm.js"),
  );
  return await WebAssembly.compile(bytes as Uint8Array<ArrayBuffer>);
}

/** ICU's data in memory every worker reads. */
async function readIcuData(): Promise<Uint8Array> {
  const bytes = await readAsset(
    () => new URL(ICU_DATA_PATH, import.meta.url),
    // @ts-expect-error scripts/build.ts writes the file
    () => import("./icu-data.js"),
  );
  const shared = new Uint8Array(new SharedArrayBuffer(bytes.length));
  shared.set(bytes);
  return shared;
}

/** `load`'s result, loaded once; a failed load is tried again. */
function once<T>(load: () => Promise<T>): () => Promise<T> {
  let loaded: Promise<T> | undefined;
  return () => {
    loaded ??= load().catch((error) => {
      loaded = undefined;
      throw error;
    });
    return loaded;
  };
}
const icuData = once(readIcuData);

function startWorker(): WorkerHandle {
  const { port1: answers, port2: workerEnd } = new MessageChannel();
  const worker = new Worker(WORKER_SOURCE, {
    eval: true,
    workerData: workerEnd,
    transferList: [workerEnd],
    env: {},
    execArgv: [],
    // the engine's own stack limit ends a deep recursion first
    resourceLimits: { stackSizeMb: 32 },
  });
  const handle: WorkerHandle = {
    post: (message: RunMessage) => worker.postMessage(message),
    answer(bytes, cells) {
      answers.postMessage(bytes);
      Atomics.store(cells, CELL.ANSWERED, 1);
      Atomics.notify(cells, CELL.ANSWERED);
    },
    hold: (held) => (held ? worker.ref() : worker.unref()),
    terminate: () => void worker.terminate(),
    onMessage: () => {},
    onError: () => {},
  };
  answers.unref();
  worker.on("message", (message: WorkerMessage) => handle.onMessage(message));
  worker.on("error", (error) => handle.onError(error as Error));
  return handle;
}

const runner = createRunner({
  maxWorkers: Math.max(2, availableParallelism()),
  startWorker,
  loadModule: once(compileModule),
  icuUrl: null,
  createCells: () => new Int32Array(new SharedArrayBuffer(8)),
  async answer(question, { allowNet = [] }, signal) {
    if (question.about === "icu") return await icuData();
    try {
      const request = parseFetchDeviceRequest(question.request);
      // The request says what the engine allows; what the host allows holds
      // whatever a request says.
      request.net.push({
        allowAll: false,
        allow: [...allowNet],
        denyAll: false,
        deny: [],
      });
      return await performRequest(request, { signal });
    } catch {
      return networkErrorAnswer("fetch device failed");
    }
  },
});

/** Runs `source`, a JavaScript or TypeScript module, in a sandbox of its own. */
export const run: (
  source: string,
  options?: RunSourceOptions,
) => Promise<RunResult> = runner.run;

/** Runs the file at `path` among `options.files` in a sandbox of its own. */
export const runFile: (
  path: string,
  options?: RunOptions,
) => Promise<RunResult> = runner.runFile;

export { guidance } from "./guidance";
export type {
  CompatName,
  Limits,
  RunOptions,
  RunResult,
  RunSourceOptions,
} from "./types";
