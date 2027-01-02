import { describe, expect, test } from "bun:test";
import { readFileSync } from "node:fs";
import { CONTROLS, choiceCommand, HOSTS } from "@/lib/home";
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

/** What a command of the page pipes to the runner, and its options. */
const PIPED =
  /^echo '(.+)' \|\s+(?:wasmtime run )?GocciaRunner(?:\.wasm)? (--\S+)$/;

/** A request that runs a script of the home page, with any file its options
 *  name. */
const homeRequest = (
  files: readonly { name: string; code: string }[],
  options: readonly string[],
) =>
  sandboxRequest(
    {
      files: files.map(({ name, code }) => ({
        name,
        language: "ts",
        text: code,
      })),
    },
    { args: options },
  );

/** A line in which the runner names the script or its times. */
const RUN_LINE = /^(?:Running script \(| {2}Lex: )/;

/** What stays the same in a line about the machine's time and a random
 *  number. */
const shapeOf = (text: string) => text.replace(/\d+/g, "0");

const SAMPLES: readonly RunSample<CommandOption>[] = [TASK, ...LIMITS];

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

    // Home shows the first line of an error, and leaves out the lines about
    // the run, as its text on the command line says.
    test.each(
      CONTROLS.flatMap((control) =>
        control.choices.map(
          (choice) => [control.label, choice.label, control, choice] as const,
        ),
      ),
    )("prints what Home shows: %s, %s", async (_control, _choice, control, choice) => {
      const { file, output, isDifferentEachTime } = choice;
      const [program, script, ...options] = choiceCommand(
        control,
        choice,
      ).split(" ");
      expect([program, script]).toEqual(["GocciaRunner", control.script]);
      for (const option of options) {
        expect(control.flags).toContain(option.split("=")[0]);
      }
      const { XMLHttpRequest } = stubXhr({
        "https://icanhazdadjoke.com/": { status: 200 },
      });
      const { stdout, stderr, exitCode } = await runWasmRequest(
        module(),
        homeRequest(
          [{ name: script, code: control.code }, ...(file ? [file] : [])],
          options,
        ),
        { XMLHttpRequest },
      );
      const hasFailed = output.tone === "failed";
      const [line, ...rest] = `${stdout}${stderr}`
        .split("\n")
        .filter((text) => text && !RUN_LINE.test(text));
      if (isDifferentEachTime) {
        expect(shapeOf(line)).toBe(shapeOf(output.text));
        expect(control.choices.map((one) => one.output.text)).not.toContain(
          line,
        );
      }
      if (!isDifferentEachTime) expect(line).toBe(output.text);
      if (!hasFailed) expect(rest).toEqual([]);
      expect(exitCode).toBe(hasFailed ? 1 : 0);
    });

    test.each(
      HOSTS.map((host) => [host.label, host] as const),
    )("prints what Home shows: %s", async (_label, { code, output = [] }) => {
      const [, script, option] = PIPED.exec(code) ?? [];
      const { XMLHttpRequest } = stubXhr({});
      const { stdout, exitCode } = await runWasmRequest(
        module(),
        homeRequest([{ name: "home.js", code: script }], [option]),
        { XMLHttpRequest },
      );
      // The two lines about the run come before the script's.
      expect(String(stdout).trimEnd().split("\n").at(-1)).toBe(output[0].text);
      expect(output).toHaveLength(1);
      expect(exitCode).toBe(0);
    });
  },
);
