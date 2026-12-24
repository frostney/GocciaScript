/**
 * `gocciascript` in a browser.
 */

import { createBrowserRunner } from "./browser-runner";
import type { RunOptions, RunResult, RunSourceOptions } from "./types";

/** `url` for a request from anywhere: a bundler may have made it relative to
 *  the page, and the worker is not at the page's address. */
const absolute = (url: URL) => new URL(url.href, globalThis.location.href).href;

function createWorker(): Worker {
  const url = URL.createObjectURL(
    new Blob([WORKER_SOURCE], { type: "text/javascript" }),
  );
  const worker = new Worker(url);
  // By its first message, or its failure, the worker has read its source.
  for (const event of ["message", "error"])
    worker.addEventListener(event, () => URL.revokeObjectURL(url), {
      once: true,
    });
  return worker;
}

const runner = createBrowserRunner({
  moduleUrl: () => absolute(new URL("./GocciaRunner.wasm", import.meta.url)),
  icu: () => ({
    name: ICU_DATA_FILE,
    url: absolute(new URL(ICU_DATA_PATH, import.meta.url)),
  }),
  createWorker,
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
