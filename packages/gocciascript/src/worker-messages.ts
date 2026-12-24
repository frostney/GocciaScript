/** What the page or process that called `run` and its worker tell each other. */

import type { RunOutput, RunRequest } from "./run-request";

/** The run's shared memory, an `Int32Array` of these two cells. */
export const CELL = {
  /** Not 0 once the run is told to stop (`WasiHostOptions.stop`). */
  STOP: 0,
  /** Not 0 once the answer to the worker's question is there. */
  ANSWERED: 1,
} as const;
export type Cells = Int32Array<SharedArrayBuffer>;

/** ICU's data file: the name ICU looks for, and an address, in which a bundler
 *  may have changed that name. */
export type IcuFile = { name: string; url: string };

export type RunMessage = {
  module: WebAssembly.Module;
  request: RunRequest;
  /** `null` where memory cannot be shared: a page that is not cross-origin
   *  isolated. */
  cells: Cells | null;
  /** Where the worker itself reads ICU's data, when it does. */
  icu: IcuFile | null;
};

/** What a worker that cannot do it itself asks for, while its run waits. */
export type Question =
  | { about: "icu" }
  | { about: "fetch"; request: Uint8Array };

export type WorkerMessage =
  /** The module is about to run. */
  | { type: "started" }
  /** The run waits for its host to load ICU's data, or goes on. */
  | { type: "waiting"; waiting: boolean }
  | { type: "question"; question: Question }
  | { type: "output"; output: RunOutput }
  /** The module could not run at all. */
  | { type: "failed"; message: string };
