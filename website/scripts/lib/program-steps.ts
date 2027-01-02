/** The programs whose steps the home page shows. Each does the same three things
 *  and prints `steps.txt`. CI builds and runs them: `package-test.sh` and
 *  `languages-test.sh` in `scripts/library`,
 *  `scripts/engine/embedding-examples-test.py` the Pascal one, and
 *  `packages/gocciascript/scripts/test.ts` the JavaScript one. */
import { readFileSync } from "node:fs";
import path from "node:path";

const PROGRAMS = {
  pascal: "examples/embedding/Steps.pas",
  c: "examples/libgoccia/c/steps.c",
  rust: "examples/libgoccia/rust/src/steps.rs",
  csharp: "examples/libgoccia/csharp/Steps.cs",
  nim: "examples/libgoccia/nim/steps.nim",
  javascript: "examples/npm-package/steps.mjs",
} as const;
const OUTPUT = "scripts/library/languages/steps.txt";

export type StepId = "run" | "say" | "shout";
/** The steps in the order the programs print them. */
const STEP_IDS: readonly StepId[] = ["run", "say", "shout"];

export type ProgramSteps = {
  /** What each step prints, the same in every program. */
  output: Record<StepId, string>;
  programs: Record<
    keyof typeof PROGRAMS,
    { file: string; steps: Record<StepId, string> }
  >;
};

/** A comment on a line of its own that says which step the lines after it
 *  belong to; without a name, they belong to none. */
const MARKER = /^\s*(?:\{|\/\*|\/\/|#)\s*step:\s*(\w*)\s*(?:\}|\*\/)?\s*$/;
/** A comment that was meant to be one. */
const NEARLY_A_MARKER = /^\s*(?:\{|\/\*|\/\/|#)\s*steps?\b/i;

/** Without the indentation all lines share, or empty lines around them. */
const flushLeft = (lines: readonly string[]) => {
  const indents = lines
    .filter((line) => line.trim())
    .map((line) => line.search(/\S/));
  const indent = Math.min(...indents);
  return lines
    .map((line) => line.slice(indent))
    .join("\n")
    .replace(/^\n+|\s+$/g, "");
};

/** The code of each step. A step can have parts in several places, such as a
 *  function before the main program. The last part of each is in the main
 *  program, so these are in the steps' order. */
export function stepsOf(source: string, file: string): Record<StepId, string> {
  const parts = new Map<string, string[][]>();
  let lasts: string[] = [];
  let part: string[] = [];
  for (const line of source.split("\n")) {
    const name = MARKER.exec(line)?.[1];
    if (name === undefined) {
      if (NEARLY_A_MARKER.test(line))
        throw new Error(`${file} has a step comment to correct: ${line}`);
      part.push(line);
      continue;
    }
    part = [];
    if (!name) continue;
    parts.set(name, [...(parts.get(name) ?? []), part]);
    lasts = [...lasts.filter((one) => one !== name), name];
  }
  const code = (id: StepId) => {
    const found = parts.get(id);
    if (!found) throw new Error(`${file} has no step "${id}"`);
    if (found.some((lines) => !lines.join("").trim()))
      throw new Error(`${file} has nothing in a part of the step "${id}"`);
    return found.map(flushLeft).join("\n\n");
  };
  for (const name of parts.keys())
    if (!STEP_IDS.some((id) => id === name))
      throw new Error(`${file} has a step "${name}" that the page doesn't`);
  const steps = byStep(code);
  if (lasts.join() !== STEP_IDS.join())
    throw new Error(`${file} has its steps in another order: ${lasts}`);
  return steps;
}

const byStep = (value: (id: StepId, index: number) => string) =>
  Object.fromEntries(
    STEP_IDS.map((id, index) => [id, value(id, index)]),
  ) as Record<StepId, string>;

export function readProgramSteps(root: string): ProgramSteps {
  const read = (file: string) => readFileSync(path.join(root, file), "utf8");
  const lines = read(OUTPUT).trimEnd().split("\n");
  if (lines.length !== STEP_IDS.length)
    throw new Error(`${OUTPUT} should have one line for each step`);
  return {
    output: byStep((_, index) => lines[index]),
    programs: Object.fromEntries(
      Object.entries(PROGRAMS).map(([id, file]) => [
        id,
        { file, steps: stepsOf(read(file), file) },
      ]),
    ) as ProgramSteps["programs"],
  };
}
