/**
 * `gocciascript` on Node.
 */

import { AsyncLocalStorage } from "node:async_hooks";
import { readFile } from "node:fs/promises";
import { availableParallelism } from "node:os";
import { MessageChannel, Worker } from "node:worker_threads";
import { brotliDecompressSync } from "node:zlib";
import { onlyTo } from "../../../scripts/lib/fetch-device-net.mjs";
import { answer as performRequest } from "../../../scripts/lib/fetch-device-perform.mjs";
import { enableWasmExceptions } from "./node-exceptions";
import { once } from "./once";
import { createRunner, type Place, type WorkerHandle } from "./runner";
import type { RunOptions, RunResult, RunSourceOptions } from "./types";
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
  enableWasmExceptions();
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
    answer(answer, cells) {
      if (!cells) return;
      answers.postMessage(answer);
      Atomics.add(cells, CELL.ANSWERED, 1);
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

/** The place of the run a function was called for. */
const places = new AsyncLocalStorage<Place>();

const runner = createRunner({
  maxWorkers: Math.max(2, availableParallelism()),
  startWorker,
  loadModule: once(compileModule),
  icu: null,
  createCells: () => new Int32Array(new SharedArrayBuffer(8)),
  // a worker's messages arrive in the context of the run that started it
  inContext: (place, call) =>
    places.run(place, () => AsyncLocalStorage.bind(call)),
  placeAround: () => places.getStore(),
  checkFunctions: () => {},
  async answer(question, { allowNet }, signal) {
    if (question.about === "icu") return await icuData();
    // The request says what the engine allows; what the host allows holds
    // whatever a request says.
    const net = [onlyTo(allowNet)];
    return await performRequest(question.request, { net, signal });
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
  HostFunction,
  Limits,
  RunOptions,
  RunResult,
  RunSourceOptions,
} from "./types";
