/*---
description: >
  A value that an expression statement, a for head or a comma's left operand
  discards is not kept alive while the code after it runs. Each loop below
  allocates so much on every turn and drops it, in the same function, that a
  turn fits only when the turn before it left nothing behind. A program that
  keeps what it allocates is still refused.
features: [generators, pattern-matching, Goccia.gc]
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
    // sized, as measured, so that the operand and one result fit under the limit and the operand and two do not
    const text = "x".repeat(Math.floor(Goccia.gc.maxBytes * 0.17));
    let refused = 0;
    for (const _ of Array.from({ length: RUNS })) {
      try { text + Math.random(); } catch (error) { refused++; }
    }
    expect(refused).toBe(0);
  });

  test("of a call, before a statement that writes its register last", () => {
    // a native call, which leaves nothing but its result: what a script function's own registers leave in its
    // caller's is #3695's, which dropped-value.js tests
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

  test("of an argument to a call through Function.prototype.call", () => {
    const slice = ArrayBuffer.prototype.slice;
    let refused = 0;
    for (const _ of Array.from({ length: RUNS })) {
      try { slice.call(new ArrayBuffer(SIZE), 0, 0); } catch (error) { refused++; }
      try { [new ArrayBuffer(SIZE)]; } catch (error) { refused++; }
    }
    expect(refused).toBe(0);
  });

  test("of an argument to a bound Function.prototype.call", () => {
    const slice = Function.prototype.call.bind(ArrayBuffer.prototype.slice);
    let refused = 0;
    for (const _ of Array.from({ length: RUNS })) {
      try { slice(new ArrayBuffer(SIZE), 0, 0); } catch (error) { refused++; }
    }
    expect(refused).toBe(0);
  });

  test("of a global getter's value, as a statement", () => {
    Object.defineProperty(globalThis, "freshDiscardedBuffer", {
      get: () => new ArrayBuffer(SIZE),
      configurable: true,
    });
    let refused = 0;
    for (const _ of Array.from({ length: RUNS })) {
      try { freshDiscardedBuffer; } catch (error) { refused++; }
      try { [new ArrayBuffer(SIZE)]; } catch (error) { refused++; }
    }
    delete globalThis.freshDiscardedBuffer;
    expect(refused).toBe(0);
  });

  test("of yield, as a statement, for the value next sends in", () => {
    let refused = 0;
    const source = {
      *produce() {
        for (;;) {
          try {
            yield 0;
            [yield 1, new ArrayBuffer(SIZE)];
          } catch (error) { refused++; }
        }
      },
    };
    const iterator = source.produce();
    iterator.next();
    for (const _ of Array.from({ length: RUNS })) {
      iterator.next([new ArrayBuffer(SIZE)]);
      iterator.next();
    }
    expect(refused).toBe(0);
  });

  test("of yield*, as a statement", () => {
    let refused = 0;
    const source = {
      *inner() { return [new ArrayBuffer(SIZE)]; },
      *produce() {
        for (;;) {
          try {
            yield* source.inner();
            [new ArrayBuffer(SIZE)];
          } catch (error) { refused++; }
          yield 0;
        }
      },
    };
    const iterator = source.produce();
    for (const _ of Array.from({ length: RUNS })) iterator.next();
    expect(refused).toBe(0);
  });

  test("of a match expression, passed on by the binding its clause declares", () => {
    let refused = 0;
    for (const _ of Array.from({ length: RUNS })) {
      try {
        match (new ArrayBuffer(SIZE)) { let buffer: Boolean(buffer); default: 1; };
      } catch (error) { refused++; }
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
      try { ([new ArrayBuffer(SIZE)], new ArrayBuffer(SIZE)); } catch (error) { refused++; }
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
