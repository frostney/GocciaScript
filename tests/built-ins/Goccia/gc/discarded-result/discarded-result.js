/*---
description: >
  A value that an expression statement, a for head or a comma's left operand
  discards is not kept alive while the code after it runs. Each loop below
  allocates more than half of the memory limit on every turn and drops it, in
  the same function, so a turn fits only when the turn before it left nothing
  behind. A program that keeps what it allocates is still refused.
features: [Goccia.gc]
---*/

const SIZE = Math.floor(Goccia.gc.maxBytes * 0.55);
const RUNS = 6;

// each case loops in its own frame: a callback's frame would start with fresh
// registers on every call and hide a value its last run left
describe("a discarded result", () => {
  test("of new, as a statement", () => {
    let refused = 0;
    for (const _ of Array.from({ length: RUNS })) {
      try { new ArrayBuffer(SIZE); } catch (error) { refused++; }
    }
    expect(refused).toBe(0);
  });

  test("of new of a class, whose object the constructor's this holds too", () => {
    class Box { constructor(buffer) { this.buffer = buffer; } }
    let refused = 0;
    for (const _ of Array.from({ length: RUNS })) {
      try { new Box(new ArrayBuffer(SIZE)); } catch (error) { refused++; }
    }
    expect(refused).toBe(0);
  });

  test("of an array literal, as a statement", () => {
    let refused = 0;
    for (const _ of Array.from({ length: RUNS })) {
      try { [new ArrayBuffer(SIZE)]; } catch (error) { refused++; }
    }
    expect(refused).toBe(0);
  });

  test("of an object literal, as a statement", () => {
    let refused = 0;
    for (const _ of Array.from({ length: RUNS })) {
      try { ({ buffer: new ArrayBuffer(SIZE) }); } catch (error) { refused++; }
    }
    expect(refused).toBe(0);
  });

  test("of a binary expression, as a statement", () => {
    // a string's characters take about two and a half bytes of the limit each, so the operand and one result fit
    // and the operand and two results do not
    const text = "x".repeat(Math.floor(Goccia.gc.maxBytes * 0.17));
    let refused = 0;
    for (const _ of Array.from({ length: RUNS })) {
      try { text + Math.random(); } catch (error) { refused++; }
    }
    expect(refused).toBe(0);
  });

  test("of a call, before a statement that writes its register last", () => {
    // a native call, which leaves nothing but its result: what a script function's own registers leave in its
    // caller's is #3695's
    const length = Math.floor(Goccia.gc.maxBytes * 0.3);
    let refused = 0;
    for (const _ of Array.from({ length: RUNS })) {
      try { "x".repeat(length); } catch (error) { refused++; }
      try { [new ArrayBuffer(SIZE)]; } catch (error) { refused++; }
    }
    expect(refused).toBe(0);
  });

  test("of a call's argument", () => {
    const size = (buffer) => buffer.byteLength;
    let refused = 0;
    for (const _ of Array.from({ length: RUNS })) {
      try { size(new ArrayBuffer(SIZE)); } catch (error) { refused++; }
    }
    expect(refused).toBe(0);
  });

  test("of a method's receiver", () => {
    let refused = 0;
    for (const _ of Array.from({ length: RUNS })) {
      try { new ArrayBuffer(SIZE).slice(0, 0); } catch (error) { refused++; }
    }
    expect(refused).toBe(0);
  });

  test("of a comma's left operand", () => {
    let refused = 0;
    for (const _ of Array.from({ length: RUNS })) {
      try { ([new ArrayBuffer(SIZE)], 0); } catch (error) { refused++; }
    }
    expect(refused).toBe(0);
  });

  test("of an expression with a comma on a branch not taken", () => {
    const make = () => new ArrayBuffer(SIZE);
    const first = (value) => 0;
    const flags = { taken: false };
    let refused = 0;
    for (const _ of Array.from({ length: RUNS })) {
      try {
        [first(make()), flags.taken && (make(), 0)];
        new ArrayBuffer(SIZE);
      } catch (error) { refused++; }
    }
    expect(refused).toBe(0);
  });

  test("of await, as a statement", async () => {
    let refused = 0;
    for (const _ of Array.from({ length: RUNS })) {
      try { await [new ArrayBuffer(SIZE)]; } catch (error) { refused++; }
    }
    expect(refused).toBe(0);
  });

  test("of a for head's init", () => {
    let refused = 0;
    for (const _ of Array.from({ length: RUNS })) {
      try {
        for ([new ArrayBuffer(SIZE)]; ;) { new ArrayBuffer(SIZE); break; }
      } catch (error) { refused++; }
    }
    expect(refused).toBe(0);
  });

  test("of a for head's update", () => {
    // a refusal in the update would end the loop with its RangeError
    let refused = 0;
    for (let i = 0; i < RUNS; i++, [new ArrayBuffer(SIZE)]) {
      try { new ArrayBuffer(SIZE); } catch (error) { refused++; }
    }
    expect(refused).toBe(0);
  });

  test("in a statement list, before the statement after it", () => {
    let refused = 0;
    for (const _ of Array.from({ length: RUNS })) {
      try {
        [new ArrayBuffer(SIZE)];
        new ArrayBuffer(SIZE);
      } catch (error) { refused++; }
    }
    expect(refused).toBe(0);
  });

  test("at the top level of the script", () => {
    expect(topLevelRefused).toBe(0);
  });
});

describe("a kept result", () => {
  test("is still refused", () => {
    const held = [];
    let refused = 0;
    for (const _ of Array.from({ length: RUNS })) {
      try { held.push(new ArrayBuffer(SIZE)); } catch (error) { refused++; }
    }
    expect(refused).toBe(RUNS - 1);
  });
});

let topLevelRefused = 0;
for (const _ of Array.from({ length: RUNS })) {
  try { [new ArrayBuffer(SIZE)]; } catch (error) { topLevelRefused++; }
}
