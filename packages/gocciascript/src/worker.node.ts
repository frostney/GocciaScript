/** The worker on Node: it asks the thread that started it for ICU's data, for
 *  each request of the script and for the program's functions, and blocks until
 *  the answer is there. */

import {
  type MessagePort,
  parentPort,
  receiveMessageOnPort,
  workerData,
} from "node:worker_threads";
import { createInbox } from "./inbox";
import {
  type Answer,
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
const inbox = createInbox();

port.on("message", (message: RunMessage) => {
  const cells = message.cells as Cells;
  inbox.clear();
  const until = <T>(poll: () => T | undefined, ms: number): T | undefined => {
    const end = performance.now() + ms;
    for (;;) {
      // read before the port, so that a message after that ends the wait
      const seen = Atomics.load(cells, CELL.ANSWERED);
      for (;;) {
        const received = receiveMessageOnPort(answers);
        if (!received) break;
        inbox.put(received.message as Answer);
      }
      const found = poll();
      const left = end - performance.now();
      if (found !== undefined || left <= 0) return found;
      Atomics.wait(cells, CELL.ANSWERED, seen, left);
    }
  };
  const question = (asked: Question): number => {
    const id = inbox.nextId();
    post({ type: "question", id, question: asked });
    return id;
  };
  const ask = (asked: Question): Uint8Array | null => {
    const id = question(asked);
    return until(() => inbox.take(id), Number.POSITIVE_INFINITY) ?? null;
  };
  void runInWorker(message, post, {
    icu: { name: ICU_DATA_FILE, load: () => ask({ about: "icu" }) },
    fetch: (request) => ask({ about: "fetch", request }) ?? new Uint8Array(0),
    call: (request) => question({ about: "call", request }),
    take: inbox.take,
    until,
    suspends: false,
  });
});
