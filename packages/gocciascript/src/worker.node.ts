/** The worker on Node: it asks the thread that started it for ICU's data and
 *  for each request of the script, and blocks until the answer is there. */

import {
  type MessagePort,
  parentPort,
  receiveMessageOnPort,
  workerData,
} from "node:worker_threads";
import {
  CELL,
  type Cells,
  type Question,
  type RunMessage,
  type WorkerMessage,
} from "./worker-messages";
import { runInWorker } from "./worker-run";

const port = parentPort as MessagePort;
const answers = workerData as MessagePort;
const post = (message: WorkerMessage) => port.postMessage(message);

port.on("message", (message: RunMessage) => {
  const cells = message.cells as Cells;
  const ask = (question: Question): Uint8Array | null => {
    Atomics.store(cells, CELL.ANSWERED, 0);
    post({ type: "question", question });
    Atomics.wait(cells, CELL.ANSWERED, 0);
    return receiveMessageOnPort(answers)?.message ?? null;
  };
  void runInWorker(message, post, {
    icu: { name: ICU_DATA_FILE, load: () => ask({ about: "icu" }) },
    fetch: (request) => ask({ about: "fetch", request }) ?? new Uint8Array(0),
  });
});
