// An import of an export const is read through a cache the first initialized
// read fills (ES2026 16.2.1.7.3.1 InitializeEnvironment makes a const export's
// binding with CreateImmutableBinding, so its value never changes once
// initialized). Every other import stays live: 9.1.1.5.1 GetBindingValue reads
// an indirect binding through its target on each read, so the exporter's
// assignments to a let, function or class binding show at once.
import { fixed, answer, counter, bump, named, replaceNamed, Shape, replaceShape, left, right } from "./helpers/cached-import-reads-source.js";
import { renamedAnswer, renamedCounter } from "./helpers/cached-import-reads-reexport.js";

const range = Array.from({ length: 5000 }, (_, k) => k);

let topLevelSame = 0;
for (const _ of range) if (fixed === fixed && answer === 42) topLevelSame = topLevelSame + 1;

describe("cached reads of const imports", () => {
  test("a const import reads the same value at the top level and in a function", () => {
    expect(topLevelSame).toBe(5000);
    const read = () => fixed;
    let same = 0;
    for (const _ of range) if (read() === fixed && read().tag === "fixed") same = same + 1;
    expect(same).toBe(5000);
  });

  test("a const import read in a nested function's loop", () => {
    const outer = () => {
      const inner = () => {
        let s = 0;
        for (const i of range) s = s + answer + i;
        return s;
      };
      return inner();
    };
    expect(outer()).toBe(5000 * 42 + 12497500);
    expect(outer()).toBe(5000 * 42 + 12497500);
  });

  test("a const import through a renaming re-export", () => {
    let s = 0;
    for (const _ of range) s = s + renamedAnswer;
    expect(s).toBe(5000 * 42);
  });

  test("const bindings from a destructuring export", () => {
    const read = () => left + right;
    let same = 0;
    for (const _ of range) if (read() === "LR") same = same + 1;
    expect(same).toBe(5000);
  });

  test("a let import stays live, read directly and through a re-export", () => {
    const start = counter;
    const read = () => counter;
    let seen = 0;
    for (const i of range) {
      bump();
      if (read() === start + i + 1 && counter === start + i + 1 && renamedCounter === start + i + 1) seen = seen + 1;
    }
    expect(seen).toBe(5000);
  });

  test("an import of a let arrow follows the exporter's reassignment", () => {
    const call = () => named();
    let first = 0;
    for (const _ of range) if (call() === "first") first = first + 1;
    replaceNamed();
    let second = 0;
    for (const _ of range) if (call() === "second" && named() === "second") second = second + 1;
    expect(first).toBe(5000);
    expect(second).toBe(5000);
  });

  test("a class import follows the exporter's reassignment", () => {
    const kind = () => Shape.kind();
    let first = 0;
    for (const _ of range) if (kind() === "first") first = first + 1;
    replaceShape();
    let second = 0;
    for (const _ of range) if (kind() === "second") second = second + 1;
    expect(first).toBe(5000);
    expect(second).toBe(5000);
  });

  test("an assignment to a const import is still a TypeError", () => {
    const assign = () => {
      answer = 1;
    };
    expect(assign).toThrow(TypeError);
    expect(answer).toBe(42);
  });
});
