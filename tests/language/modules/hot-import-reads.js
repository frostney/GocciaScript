// Imported bindings read on paths hot enough for the VM's fast paths and its
// compiled tiers: each read is still live (ES2026 9.1.1.5.1 GetBindingValue
// of a module environment reads the target binding), and a read in the
// temporal dead zone still throws a ReferenceError.
import { counter, bump, absPlusEpsilon, step, replaceStep } from "./helpers/hot-import-reads-source.js";
import {
  late,
  addLate,
  addErrorsBeforeInit,
  addErrorsInOwnBody,
  errorsBeforeInit,
  errorsInOwnBody,
  topLevelErrorsBeforeInit,
  readLate,
} from "../../../fixtures/modules/hot-import-reads-cycle-a.js";

const range = Array.from({ length: 5000 }, (_, k) => k);

describe("imported bindings read in hot loops", () => {
  test("a read in a function sees the exporter's every assignment", () => {
    const start = counter;
    const readCounter = () => counter;
    const addCounter = (x) => counter + x;
    let seen = 0;
    for (const i of range) {
      bump();
      if (readCounter() === start + i + 1 && addCounter(i) === start + 2 * i + 1) seen = seen + 1;
    }
    expect(seen).toBe(5000);
    expect(counter).toBe(start + 5000);
  });

  test("a read in a loop body sees the exporter's every assignment", () => {
    const start = counter;
    let seen = 0;
    for (const i of range) {
      bump();
      if (counter === start + i + 1) seen = seen + 1;
    }
    expect(seen).toBe(5000);
  });

  test("an imported function that reads globals computes the same result", () => {
    const run = () => {
      let s = 0;
      for (const i of range) s = s + absPlusEpsilon(-i);
      return s;
    };
    let expected = 0;
    for (const i of range) expected = expected + (i + Number.EPSILON);
    expect(run()).toBe(expected);
  });

  test("a call through an imported binding follows its reassignment", () => {
    const run = () => {
      let s = 0;
      for (const i of range) s = s + step(i);
      return s;
    };
    const before = run();
    replaceStep((x) => x * 2);
    const after = run();
    replaceStep((x) => x + 1);
    expect(before).toBe(12502500);
    expect(after).toBe(24995000);
  });

  test("reads before the exporter's body runs throw on every call", () => {
    expect(errorsBeforeInit).toBe(5000);
    expect(addErrorsBeforeInit).toBe(5000);
    expect(topLevelErrorsBeforeInit).toBe(5000);
  });

  test("reads while the exporter's body runs, before the declaration, throw on every call", () => {
    expect(errorsInOwnBody).toBe(5000);
    expect(addErrorsInOwnBody).toBe(5000);
  });

  test("the same reads see the binding once it is initialized", () => {
    let s = 0;
    for (const i of range) s = s + readLate() + late + addLate(i);
    expect(s).toBe(5000 * 21 + 12497500);
  });
});
