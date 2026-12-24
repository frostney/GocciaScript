import { describe, expect, test } from "bun:test";
import { readFileSync } from "node:fs";
import type { RunSample } from "@/lib/run-sample";
import {
  type CommandOption,
  LIMITS,
  sandboxRequest,
  TASK,
} from "@/lib/sandbox";
import { runWasmRequest } from "@/lib/wasm-runner";
import { stubXhr } from "./fetch-device-xhr";
import { WASM_MODULES_AVAILABLE, WASM_RUNNER_PATH } from "./wasm-test-env";

const SAMPLES: readonly RunSample<CommandOption>[] = [TASK, ...LIMITS];

describe.skipIf(!WASM_MODULES_AVAILABLE)("the Sandbox page's samples", () => {
  const module = () =>
    new WebAssembly.Module(readFileSync(WASM_RUNNER_PATH as string));

  test.each(
    SAMPLES.flatMap((sample) =>
      sample.options.map(
        (option) => [sample.id, option.label, sample, option] as const,
      ),
    ),
  )("prints what the page shows: %s, %s", async (_id, _label, sample, option) => {
    const { XMLHttpRequest } = stubXhr({
      "https://icanhazdadjoke.com/": { status: 200 },
    });
    const { stdout, stderr, exitCode } = await runWasmRequest(
      module(),
      sandboxRequest(sample, option),
      { XMLHttpRequest },
    );
    expect({ stdout, stderr, exitCode }).toEqual(option.output);
  });
});
