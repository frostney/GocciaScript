/** The part of a run that happens in the worker, on Node and in a browser. */

import type { FetchDeviceHandler } from "./fetch-device";
import { createHostDevice, type Until } from "./host-device";
import type { Inbox } from "./inbox";
import { toOutput } from "./run-request";
import { runWasi } from "./wasi-shim";
import { CELL, type RunMessage, type WorkerMessage } from "./worker-messages";

const NO_ICU =
  "gocciascript: the ICU data file did not load, so Intl ran without locale data";

/** Run the module once and post what it left behind. Each run is a new
 *  instance with files of its own, so nothing of it reaches the next. */
export async function runInWorker(
  { module, request, cells }: RunMessage,
  post: (message: WorkerMessage) => void,
  services: {
    /** ICU's data under its file's name, when the run is offered it. */
    icu?: { name: string; load: () => Uint8Array | null };
    fetch: FetchDeviceHandler;
    /** For the program's functions: ask for a call, what came back, and wait
     *  for it. */
    call(request: Uint8Array): number;
    inbox: Inbox;
    until: Until;
    /** Whether `until` gives promises. */
    suspends: boolean;
  },
): Promise<void> {
  let noIcu = false;
  const { icu, inbox } = services;
  const device = createHostDevice({
    names: request.hostNames,
    call: services.call,
    take: (id) => inbox.take(id) ?? undefined,
    takeNext: inbox.takeNext,
    onTaken: (id) => post({ type: "taken", id }),
    until: services.until,
  });
  const icuData = icu && {
    name: icu.name,
    load: () => {
      const data = icu.load();
      noIcu = data === null;
      return data;
    },
  };
  try {
    const result = await runWasi(module, {
      args: request.args,
      env: { NO_COLOR: "1" },
      stdin: new Uint8Array(0),
      preopen: { path: request.hostDirectory, files: request.files },
      stdoutLimit: request.outputLimit,
      stderrLimit: request.outputLimit,
      stdoutOverflow: "drop",
      fileSizeLimit: request.hostFileLimit,
      stop: cells?.subarray(CELL.STOP, CELL.STOP + 1),
      icuData,
      fetchDevice: request.allowNet.length > 0 ? services.fetch : undefined,
      hostDevice: device.handler,
      suspends: request.hasFunctions && services.suspends,
      onHostWait: (waiting) => post({ type: "waiting", waiting }),
      onStart: () => post({ type: "started" }),
    });
    const output = toOutput(result, device.left);
    if (noIcu) output.note ??= NO_ICU;
    post({ type: "output", output });
  } catch (error) {
    post({
      type: "failed",
      message: error instanceof Error ? error.message : String(error),
    });
  }
}
