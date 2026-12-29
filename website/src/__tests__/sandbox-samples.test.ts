import { describe, expect, test } from "bun:test";
import { readFileSync } from "node:fs";
import { CONTROLS, HOSTS } from "@/lib/home";
import { LIMITS, type RunSample, sandboxRequest, TASK } from "@/lib/sandbox";
import { runWasmRequest } from "@/lib/wasm-runner";
import { stubXhr } from "./fetch-device-xhr";
import { WASM_MODULES_AVAILABLE, WASM_RUNNER_PATH } from "./wasm-test-env";

/** The scripts of the home page, with the option its text names. A sample in
 *  Pascal is a part of a program, which no test here can build. */
const HOME_OPTIONS: Record<string, readonly string[]> = {
  language: ["--compat-var"],
  network: [],
  time: ["--timeout=500"],
};
const HOME = CONTROLS.filter(({ language }) => language === "ts");
/** What a command of the page pipes to the runner, and its options. */
const PIPED =
  /^echo '(.+)' \|\s+(?:wasmtime run )?GocciaRunner(?:\.wasm)? (--\S+)$/;

/** A request that runs a script of the home page. */
const homeRequest = (name: string, code: string, options: readonly string[]) =>
  sandboxRequest(
    { files: [{ name, language: "ts", text: code }] },
    { args: ["--sandbox", ...options] },
  );

const SAMPLES: readonly RunSample[] = [TASK, ...LIMITS];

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

    // Home shows the first line of an error. Outside the sandbox the runner
    // puts "Fatal error: " before the one of a run that took too long, which
    // the sandbox does not.
    test.each(
      HOME.map((control) => [control.label, control] as const),
    )("prints what Home shows: %s", async (_label, {
      id,
      code,
      flag,
      output = [],
    }) => {
      for (const option of HOME_OPTIONS[id]) expect(flag).toContain(option);
      const { XMLHttpRequest } = stubXhr({});
      const { stdout, stderr, exitCode } = await runWasmRequest(
        module(),
        homeRequest("home.ts", code, HOME_OPTIONS[id]),
        { XMLHttpRequest },
      );
      const hasFailed = output[0].tone === "failed";
      const [line] = String(hasFailed ? stderr : stdout).split("\n");
      expect(output[0].text).toBe(
        `${id === "time" ? "Fatal error: " : ""}${line}`,
      );
      expect(output).toHaveLength(1);
      expect(exitCode).toBe(hasFailed ? 1 : 0);
    });

    test.each(
      HOSTS.map((host) => [host.label, host] as const),
    )("prints what Home shows: %s", async (_label, { code, output = [] }) => {
      const [, script, option] = PIPED.exec(code) ?? [];
      const { XMLHttpRequest } = stubXhr({});
      const { stdout, exitCode } = await runWasmRequest(
        module(),
        homeRequest("home.js", script, [option]),
        { XMLHttpRequest },
      );
      // The two lines about the run come before the script's.
      expect(String(stdout).trimEnd().split("\n").at(-1)).toBe(output[0].text);
      expect(output).toHaveLength(1);
      expect(exitCode).toBe(0);
    });
  },
);
