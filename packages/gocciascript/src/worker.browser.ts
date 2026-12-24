/** The worker in a browser: a synchronous `XMLHttpRequest`, which a worker may
 *  make, reads ICU's data and performs the script's requests. */

import { createXhrFetchDevice } from "./fetch-device";
import { createIcuDataLoader } from "./icu-data";
import type { RunMessage, WorkerMessage } from "./worker-messages";
import { runInWorker } from "./worker-run";

const scope = globalThis as unknown as {
  onmessage: (event: MessageEvent<RunMessage>) => void;
  postMessage: (message: WorkerMessage) => void;
};
const loadIcu = createIcuDataLoader();

scope.onmessage = ({ data }) => {
  void runInWorker(data, (message) => scope.postMessage(message), {
    icu: () => (data.icuUrl ? loadIcu(data.icuUrl) : null),
    fetch: createXhrFetchDevice({}),
  });
};
