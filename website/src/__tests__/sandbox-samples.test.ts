import { describe, expect, test } from "bun:test";
import { readFileSync } from "node:fs";
import { EXAMPLE, HOSTS } from "@/lib/home";
import { LIMITS, type RunSample, sandboxRequest, TASK } from "@/lib/sandbox";
import { runWasmRequest } from "@/lib/wasm-runner";
import { stubXhr } from "./fetch-device-xhr";
import { WASM_MODULES_AVAILABLE, WASM_RUNNER_PATH } from "./wasm-test-env";

const [{ code: command, output = [] }] = HOSTS;

/** The example of the home page, with the options of its command. */
const HOME_EXAMPLE: RunSample = {
  id: "home",
  files: [EXAMPLE.script.sample, EXAMPLE.file.sample].map(
    ({ label, language, code }) => ({ name: label, language, text: code }),
  ),
  options: [
    {
      label: "Command line",
      args: command.replace("\\\n", "").split(/\s+/).slice(2),
      output: {
        stdout: output.map(({ text }) => `${text}\n`).join(""),
        stderr: "",
        exitCode: 0,
      },
    },
  ],
};

const SAMPLES: readonly RunSample[] = [HOME_EXAMPLE, TASK, ...LIMITS];

describe.skipIf(!WASM_MODULES_AVAILABLE)(
  "the samples of Home and the Sandbox page",
  () => {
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
  },
);
