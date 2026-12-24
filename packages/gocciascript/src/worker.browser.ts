/** The worker in a browser: a synchronous `XMLHttpRequest`, which a worker may
 *  make, reads ICU's data and performs the script's requests. */

import { onlyTo } from "../../../scripts/lib/fetch-device-net.mjs";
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
  const { icu } = data;
  void runInWorker(data, (message) => scope.postMessage(message), {
    icu: icu ? { name: icu.name, load: () => loadIcu(icu.url) } : undefined,
    fetch: createXhrFetchDevice({ net: [onlyTo(data.request.allowNet)] }),
  });
};
