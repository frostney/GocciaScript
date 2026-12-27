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

  test("of an array or object literal, as a statement", () => {
    let refused = 0;
    for (const _ of Array.from({ length: RUNS })) {
      try { [new ArrayBuffer(SIZE)]; } catch (error) { refused++; }
      try { ({ buffer: new ArrayBuffer(SIZE) }); } catch (error) { refused++; }
    }
    expect(refused).toBe(0);
  });

  test("of a call, before a statement that writes its register last", () => {
    const make = () => new ArrayBuffer(SIZE);
    let refused = 0;
    for (const _ of Array.from({ length: RUNS })) {
      try { make(); } catch (error) { refused++; }
      try { [new ArrayBuffer(SIZE)]; } catch (error) { refused++; }
    }
    expect(refused).toBe(0);
  });

  test("of a comma's left operand", () => {
    let refused = 0;
    for (const _ of Array.from({ length: RUNS })) {
      try { (new ArrayBuffer(SIZE), 0); } catch (error) { refused++; }
    }
    expect(refused).toBe(0);
  });

  test("of await, as a statement", async () => {
    let refused = 0;
    for (const _ of Array.from({ length: RUNS })) {
      try { await new ArrayBuffer(SIZE); } catch (error) { refused++; }
    }
    expect(refused).toBe(0);
  });

  test("of a for head's init and update", () => {
    let refused = 0;
    for (const _ of Array.from({ length: RUNS })) {
      try { for (new ArrayBuffer(SIZE); false; ); } catch (error) { refused++; }
    }
    expect(refused).toBe(0);
    // a refusal in the update would end the loop with its RangeError
    refused = 0;
    for (let i = 0; i < RUNS; i++, new ArrayBuffer(SIZE)) {
      try { new ArrayBuffer(SIZE); } catch (error) { refused++; }
    }
    expect(refused).toBe(0);
  });

  test("in a statement list, before the statement after it", () => {
    let refused = 0;
    for (const _ of Array.from({ length: RUNS })) {
      try {
        new ArrayBuffer(SIZE);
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
  try { new ArrayBuffer(SIZE); } catch (error) { topLevelRefused++; }
}
