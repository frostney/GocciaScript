import { describe, expect, test } from "bun:test";
import { readFileSync } from "node:fs";
import path from "node:path";
import { packageOutput } from "@/lib/package-engine";
import type { RunSample } from "@/lib/run-sample";
import {
  FIRST_RUN,
  FIRST_RUN_WITHOUT_FUNCTIONS,
  NEEDS,
  type PackageOption,
} from "@/lib/webassembly";
import { createXhrFetchDevice } from "../../../packages/gocciascript/src/fetch-device";
import { createInbox } from "../../../packages/gocciascript/src/inbox";
import {
  createRunner,
  type WorkerHandle,
} from "../../../packages/gocciascript/src/runner";
import { runInWorker } from "../../../packages/gocciascript/src/worker-run";
import { onlyTo } from "../../../scripts/lib/fetch-device-net.mjs";
import { stubXhr } from "./fetch-device-xhr";
import {
  WASM_ICU_DATA_AVAILABLE,
  WASM_ICU_DATA_PATH,
  WASM_RUNNER_PATH,
} from "./wasm-test-env";

const SAMPLES: readonly RunSample<PackageOption>[] = [
  FIRST_RUN,
  FIRST_RUN_WITHOUT_FUNCTIONS,
  ...NEEDS,
];

/** What `worker.browser.ts` does, on this thread and with a network of the
 *  test's. */
function startWorker(): WorkerHandle {
  const { XMLHttpRequest } = stubXhr({
    "https://icanhazdadjoke.com/": { status: 200 },
  });
  const inbox = createInbox();
  const handle: WorkerHandle = {
    post(message) {
      void runInWorker(message, (one) => handle.onMessage(one), {
        icu: {
          name: path.basename(WASM_ICU_DATA_PATH as string),
          load: () => readFileSync(WASM_ICU_DATA_PATH as string),
        },
        fetch: createXhrFetchDevice({
          net: [onlyTo(message.request.allowNet)],
          XMLHttpRequest,
        }),
        call(request) {
          const id = inbox.nextId();
          const question = { about: "call", request } as const;
          handle.onMessage({ type: "question", id, question });
          return id;
        },
        inbox,
        async until(poll, ms) {
          const end = performance.now() + ms;
          for (;;) {
            const found = poll();
            if (found !== undefined || performance.now() >= end) return found;
            await Bun.sleep(1);
          }
        },
        suspends: true,
      });
    },
    answer: (answer) => inbox.put(answer),
    hold: () => {},
    terminate: () => {},
    onMessage: () => {},
    onError: () => {},
  };
  return handle;
}

describe.skipIf(!WASM_ICU_DATA_AVAILABLE)(
  "the WebAssembly page's samples",
  () => {
    const { runFile } = createRunner({
      maxWorkers: 1,
      startWorker,
      loadModule: async () =>
        new WebAssembly.Module(readFileSync(WASM_RUNNER_PATH as string)),
      icu: null,
      createCells: () => null,
      inContext: (_place, call) => call,
      placeAround: () => undefined,
      checkFunctions: () => {},
      answer: async () => null,
    });

    test.each(
      SAMPLES.flatMap((sample) =>
        sample.options.map(
          (option) => [sample.id, option.label, sample, option] as const,
        ),
      ),
    )("print what the page shows: %s, %s", async (_id, _label, sample, option) => {
      const result = await runFile(sample.files[0].name, {
        ...option.options,
        files: Object.fromEntries(
          sample.files.map(({ name, text }) => [name, text]),
        ),
      });
      expect(packageOutput(result)).toEqual(option.output);
    });
  },
);
