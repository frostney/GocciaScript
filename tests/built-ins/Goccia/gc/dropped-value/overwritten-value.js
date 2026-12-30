/*---
description: >
  The value a binding held on a loop's last turn is not kept alive while the
  instruction that gives the binding its next value runs. Each loop below
  binds a value so large that a turn fits only when the turn before it left
  nothing behind. A value the instruction reads, or that is read when it
  throws or a loop ends, is kept, and so is one a closure captures.
features: [Goccia.gc]
---*/

const SIZE = Math.floor(Goccia.gc.maxBytes * 0.55);
const RUNS = 6;
const makeBuffer = () => new ArrayBuffer(SIZE);

// each case binds in a loop of its own: a binding in a callback's frame would start with a fresh register on every call
describe("a loop binding's last value", () => {
  test("while + joins two strings", () => {
    const text = "x".repeat(Math.floor(Goccia.gc.maxBytes * 0.15));
    let refused = 0;
    let length = 0;
    for (const _ of Array.from({ length: RUNS * 2 })) {
      try { const joined = text + "!"; length = joined.length; } catch (error) { refused++; }
    }
    expect(length).toBe(text.length + 1);
    expect(refused).toBe(0);
  });

  test("while a getter runs", () => {
    const holder = { get buffer() { return makeBuffer(); } };
    let refused = 0;
    let length = 0;
    for (const _ of Array.from({ length: RUNS })) {
      try { const buffer = holder.buffer; length = buffer.byteLength; } catch (error) { refused++; }
    }
    expect(length).toBe(SIZE);
    expect(refused).toBe(0);
  });

  test("while a computed key's getter runs", () => {
    const holder = { get buffer() { return makeBuffer(); } };
    const keys = ["buffer"];
    let refused = 0;
    let length = 0;
    for (const _ of Array.from({ length: RUNS })) {
      try { const buffer = holder[keys[0]]; length = buffer.byteLength; } catch (error) { refused++; }
    }
    expect(length).toBe(SIZE);
    expect(refused).toBe(0);
  });

  test("while a private getter runs", () => {
    class Holder {
      get #buffer() { return makeBuffer(); }
      count() {
        let refused = 0;
        for (const _ of Array.from({ length: RUNS })) {
          try { const buffer = this.#buffer; if (buffer.byteLength !== SIZE) refused++; } catch (error) { refused++; }
        }
        return refused;
      }
    }
    expect(new Holder().count()).toBe(0);
  });

  test("while a parent class's getter runs", () => {
    class Parent { get buffer() { return makeBuffer(); } }
    class Child extends Parent {
      count() {
        let refused = 0;
        for (const _ of Array.from({ length: RUNS })) {
          try { const buffer = super.buffer; if (buffer.byteLength !== SIZE) refused++; } catch (error) { refused++; }
        }
        return refused;
      }
    }
    expect(new Child().count()).toBe(0);
  });

  test("while an operand is converted to a number", () => {
    const converted = { valueOf() { return makeBuffer().byteLength; } };
    let refused = 0;
    let length = 0;
    for (const _ of Array.from({ length: RUNS })) {
      try {
        let value = -converted;
        length = value;
        value = makeBuffer();
        if (value.byteLength !== SIZE) refused++;
      } catch (error) { refused++; }
    }
    expect(length).toBe(-SIZE);
    expect(refused).toBe(0);
  });

  test("while a proxy answers in", () => {
    const answers = new Proxy({}, { has: () => makeBuffer().byteLength === SIZE });
    let refused = 0;
    for (const _ of Array.from({ length: RUNS })) {
      try {
        let value = "key" in answers;
        if (value !== true) refused++;
        value = makeBuffer();
        if (value.byteLength !== SIZE) refused++;
      } catch (error) { refused++; }
    }
    expect(refused).toBe(0);
  });

  test("while a generator makes the next item", () => {
    const makers = { *buffers() { for (const _ of Array.from({ length: RUNS })) yield makeBuffer(); } };
    let turns = 0;
    for (const buffer of makers.buffers()) { if (buffer.byteLength === SIZE) turns++; }
    expect(turns).toBe(RUNS);
  });

  test("while an iterator's next makes the next item", () => {
    let made = 0;
    const buffers = {
      [Symbol.iterator]() { return this; },
      next() { return made++ < RUNS ? { value: makeBuffer(), done: false } : { value: undefined, done: true }; },
    };
    let turns = 0;
    for (const buffer of buffers) { if (buffer.byteLength === SIZE) turns++; }
    expect(turns).toBe(RUNS);
  });
});

describe("a value still read", () => {
  test("by a closure that captures the binding, while the next value is made", () => {
    let value = [1];
    const holder = { get next() { makeBuffer(); return [value[0] + 1]; } };
    for (const _ of Array.from({ length: RUNS })) value = holder.next;
    expect(value).toEqual([1 + RUNS]);
  });

  test("by the handler around a loop that the memory limit ends", () => {
    // the assignment no case reaches stands right before the loop, whose next turn is refused
    const fill = (start) => {
      const text = ["k", "ept"].join("");
      let kept = [text];
      let held = null;
      let turn = 0;
      try {
        switch (start) {
          case 1:
            break;
            kept = text + turn;
          case 2:
            for (; turn >= 0; turn++) held = { held, items: [turn, turn, turn, turn, turn, turn, turn, turn] };
        }
      } catch (error) {
        held = null;
        return kept;
      }
    };
    // a deep stack, so that the error's own stack text starts a collection
    const below = (depth) => (depth === 0 ? fill(2) : [below(depth - 1)][0]);
    expect(below(400)).toEqual(["kept"]);
  });

  test("by the instruction that replaces it", () => {
    // the join reads the text again after the object's toString() has started a collection
    const mark = { toString() { makeBuffer(); return "!"; } };
    let text = ["x", "y", "z"].join("-");
    makeBuffer();
    for (const _ of Array.from({ length: RUNS })) text = text + mark;
    expect(text).toBe("x-y-z!!!!!!");
  });

  test("by the handler of the instruction that would replace it", () => {
    const holder = { get value() { makeBuffer(); throw new Error("no value"); } };
    let kept = 0;
    for (const _ of Array.from({ length: RUNS })) {
      let value = [1, 2, 3];
      try { value = holder.value; } catch (error) { kept += value.length; }
    }
    expect(kept).toBe(RUNS * 3);
  });

  test("after the loop whose last step made no item", () => {
    const makers = { *items() { yield [1]; yield [1, 2]; makeBuffer(); } };
    let last = null;
    // dropped, so the buffer the last step makes starts a collection
    makeBuffer();
    for (last of makers.items()) { if (last.length === 0) throw new Error("empty"); }
    expect(last).toEqual([1, 2]);
  });
});
