import { expect, test } from "bun:test";
import path from "node:path";
import { EXAMPLE, samplesOf } from "@/lib/home";
import { readProgramSteps, stepsOf } from "../../scripts/lib/program-steps";

const ROOT = path.join(import.meta.dirname, "../../..");

test("a step is its parts from the whole program, flush left", () => {
  const source = `/* step: say */
void say(void) {
  hello();
}

/* step: */
int main(void) {
  /* step: run */
  run();

  // step: say
  give(say);
  # step: shout
    shout();
  { step: }
}
`;
  expect(stepsOf(source, "a.c")).toEqual({
    run: "run();",
    say: "void say(void) {\n  hello();\n}\n\ngive(say);",
    shout: "shout();",
  });
});

test("a program without one of the steps, or with another, is refused", () => {
  const all = "# step: run\na\n# step: say\nb\n# step: shout\nc\n";
  expect(() => stepsOf(all.replace("shout", ""), "a.nim")).toThrow(
    'a.nim has no step "shout"',
  );
  expect(() => stepsOf(`${all}# step: whisper\nd\n`, "a.nim")).toThrow(
    'a.nim has a step "whisper"',
  );
  expect(() => stepsOf(all.replace("\nb", ""), "a.nim")).toThrow(
    'a.nim has nothing in a part of the step "say"',
  );
  expect(() => stepsOf(all.replace("step: say", "step say"), "a.nim")).toThrow(
    "a.nim has a step comment to correct: # step say",
  );
  expect(() =>
    stepsOf("# step: say\nb\n# step: run\na\n# step: shout\nc\n", "a.nim"),
  ).toThrow("a.nim has its steps in another order: say,run,shout");
});

test("the page has each program's code, with what it prints", () => {
  const { programs, output } = readProgramSteps(ROOT);
  expect(EXAMPLE.languages.map(({ id }) => id).sort()).toEqual(
    (Object.keys(programs) as (keyof typeof programs)[]).sort(),
  );
  for (const step of EXAMPLE.steps) {
    const samples = samplesOf(step);
    for (const [index, { id }] of EXAMPLE.languages.entries()) {
      expect(samples[index].code).toBe(programs[id].steps[step.id]);
      expect(samples[index].output).toEqual([{ text: output[step.id] }]);
      // What a panel shows without scrolling sideways on a wide screen.
      for (const line of samples[index].code.split("\n"))
        expect(line.length).toBeLessThanOrEqual(62);
      // Nothing of the program around the step.
      expect(samples[index].code).not.toMatch(/step:/);
      for (const [open, close] of ["()", "{}", "[]"])
        expect(samples[index].code.split(open).length).toBe(
          samples[index].code.split(close).length,
        );
      if (id !== "pascal") continue;
      const words = samples[index].code.match(/\b(begin|end|var|program)\b/g);
      expect(words ?? []).toEqual(
        step.id === "say" ? ["var", "begin", "end"] : [],
      );
    }
  }
});
