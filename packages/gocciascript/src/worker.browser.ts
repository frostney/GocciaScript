/** The worker in a browser: a synchronous `XMLHttpRequest`, which a worker may
 *  make, reads ICU's data and performs the script's requests. The page calls
 *  its own functions, and the module is suspended meanwhile. */

import { onlyTo } from "../../../scripts/lib/fetch-device-net.mjs";
import { createXhrFetchDevice } from "./fetch-device";
import { createIcuDataLoader } from "./icu-data";
import { createInbox } from "./inbox";
import type { Answer, RunMessage, WorkerMessage } from "./worker-messages";
import { runInWorker } from "./worker-run";

const scope = globalThis as unknown as {
  onmessage: (event: MessageEvent<RunMessage | Answer>) => void;
  postMessage: (message: WorkerMessage) => void;
};
const loadIcu = createIcuDataLoader();
const inbox = createInbox();
/** Looks again for what the module waits for. */
let look = () => {};

const until = <T>(poll: () => T | undefined, ms: number) => {
  const found = poll();
  if (found !== undefined || ms <= 0) return found;
  return new Promise<T | undefined>((resolve) => {
    const finish = (value: T | undefined) => {
      look = () => {};
      clearTimeout(timer);
      resolve(value);
    };
    const timer =
      ms === Number.POSITIVE_INFINITY ? undefined : setTimeout(finish, ms);
    look = () => {
      const value = poll();
      if (value !== undefined) finish(value);
    };
  });
};

scope.onmessage = ({ data }) => {
  if ("bytes" in data) {
    inbox.put(data);
    look();
    return;
  }
  const { icu } = data;
  inbox.clear();
  void runInWorker(data, (message) => scope.postMessage(message), {
    icu: icu ? { name: icu.name, load: () => loadIcu(icu.url) } : undefined,
    fetch: createXhrFetchDevice({ net: [onlyTo(data.request.allowNet)] }),
    call(request) {
      const id = inbox.nextId();
      const question = { about: "call", request } as const;
      scope.postMessage({ type: "question", id, question });
      return id;
    },
    take: inbox.take,
    until,
    suspends: true,
  });
};
