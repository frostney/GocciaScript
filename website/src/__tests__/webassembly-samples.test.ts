import { describe, expect, test } from "bun:test";
import { readFileSync } from "node:fs";
import { packageOutput } from "@/lib/package-engine";
import type { RunSample } from "@/lib/run-sample";
import { FIRST_RUN, NEEDS, type PackageOption } from "@/lib/webassembly";
import { createXhrFetchDevice } from "../../../packages/gocciascript/src/fetch-device";
import {
  toRequest,
  toResult,
} from "../../../packages/gocciascript/src/run-request";
import type { WorkerMessage } from "../../../packages/gocciascript/src/worker-messages";
import { runInWorker } from "../../../packages/gocciascript/src/worker-run";
import { stubXhr } from "./fetch-device-xhr";
import {
  WASM_ICU_DATA_AVAILABLE,
  WASM_ICU_DATA_PATH,
  WASM_RUNNER_PATH,
} from "./wasm-test-env";

const SAMPLES: readonly RunSample<PackageOption>[] = [FIRST_RUN, ...NEEDS];

describe.skipIf(!WASM_ICU_DATA_AVAILABLE)(
  "the WebAssembly page's samples",
  () => {
    const module = () =>
      new WebAssembly.Module(readFileSync(WASM_RUNNER_PATH as string));

    test.each(
      SAMPLES.flatMap((sample) =>
        sample.options.map(
          (option) => [sample.id, option.label, sample, option] as const,
        ),
      ),
    )("print what the page shows: %s, %s", async (_id, _label, sample, option) => {
      const { XMLHttpRequest } = stubXhr({
        "https://icanhazdadjoke.com/": { status: 200 },
      });
      const messages: WorkerMessage[] = [];
      await runInWorker(
        {
          module: module(),
          request: toRequest(sample.files[0].name, {
            ...option.options,
            files: Object.fromEntries(
              sample.files.map(({ name, text }) => [name, text]),
            ),
          }),
          cells: null,
          icu: null,
        },
        (message) => messages.push(message),
        {
          icu: {
            name: "icudt79l.dat",
            load: () => readFileSync(WASM_ICU_DATA_PATH as string),
          },
          fetch: createXhrFetchDevice({ net: [], XMLHttpRequest }),
        },
      );
      const last = messages.at(-1);
      if (last?.type !== "output") throw new Error(JSON.stringify(last));
      expect(packageOutput(toResult(last.output, false))).toEqual(
        option.output,
      );
    });
  },
);
