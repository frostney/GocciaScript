/*---
description: A loop whose first step reads a typed array gets the element, wherever its compiled code starts
features: [TypedArray, Function]
---*/

// The compiler leaves out the load of an element's index and address when the
// access just before took the same ones. At a loop's start it knows of no such
// access, and must not take one from where the code compiled before it ended:
// the loop then read through what its last step had left, `ones` at that
// step's index. That needs the loop to start exactly there, so loops that
// start further and further on are compiled here, each after the same small
// function, and with up to three parameters more to check before the loop.
describe("a loop that starts with a typed array access", () => {
  const view = new Int32Array(8);
  const ones = new Int32Array(8);
  view[0] = 1000;
  ones.fill(1);
  const calls = Array.from({ length: 1200 });

  const smallFunction = () =>
    new Function("n", "let s = 0; let i = 0; do { s = s + i; i = i + 1; } while (i < n); return s;");

  const loopAfter = (steps, parameters) =>
    new Function("view", "ones", "n", "at", "p", "q", "r", `
      let i = 0;
      let mixed = 0;
      let sum = (view[at]${[" + p", " + q", " + r"].slice(0, parameters).join("")}) | 0;
      ${"mixed = mixed ^ n; mixed = mixed | 1; ".repeat(steps)}
      do {
        sum = (sum + view[at]) | 0;
        sum = (sum + ones[i]) | 0;
        i = i + 1;
      } while (i < n);
      return sum + mixed;`);

  test.each([0, 1, 2, 3])("reads its element with %i parameters more", (parameters) => {
    const wrong = [];
    for (const [round] of Array.from({ length: 30 }).entries()) {
      const small = smallFunction();
      for (const _ of calls) small(8);

      const steps = round * 6;
      const loop = loopAfter(steps, parameters);
      const mixed = Array.from({ length: steps }).reduce((value) => (value ^ 8) | 1, 0);
      const results = new Set(calls.map(() => loop(view, ones, 8, 0, 0, 0, 0)));
      if (results.size !== 1 || !results.has(9008 + mixed)) wrong.push([steps, [...results]]);
    }
    expect(wrong).toEqual([]);
  });
});
