/*---
description: >
  A value the script can no longer reach is not kept alive by a register: not
  by a temporary of the expression that made it once its binding drops it or
  its value has been used, and not by the registers a returned call shared with
  its caller or a native constructor's unused receiver slot. Each loop below
  allocates so much on every turn and drops it, in the same function, that a
  turn fits only when the turn before it left nothing behind. A program that
  keeps what it allocates is still refused.
features: [Goccia.gc]
---*/

const SIZE = Math.floor(Goccia.gc.maxBytes * 0.55);
const RUNS = 6;

// each case loops in its own frame: a callback's frame would start with fresh
// registers on every call and hide a value its last run left
describe("an assigned value the binding dropped", () => {
  test("an array literal's element", () => {
    let held = null;
    let refused = 0;
    for (const _ of Array.from({ length: RUNS })) {
      try { held = [new ArrayBuffer(SIZE)]; held = null; new ArrayBuffer(SIZE); } catch (error) { refused++; }
    }
    expect(held).toBe(null);
    expect(refused).toBe(0);
  });

  test("an intermediate value of the assigned expression", () => {
    const make = () => new ArrayBuffer(SIZE);
    let length = 0;
    let refused = 0;
    for (const _ of Array.from({ length: RUNS * 2 })) {
      try { length = [make()].length; new Uint8Array(SIZE); } catch (error) { refused++; }
    }
    expect(length).toBe(1);
    expect(refused).toBe(0);
  });

  test("a copy of the binding in a call's arguments", () => {
    const make = () => new ArrayBuffer(SIZE);
    const use = (a, b, c) => 0;
    let held = null;
    let refused = 0;
    for (const _ of Array.from({ length: RUNS * 2 })) {
      try { held = make(); use(1, 2, held); held = null; new Uint8Array(SIZE); } catch (error) { refused++; }
    }
    expect(refused).toBe(0);
  });

  test("a property's value", () => {
    const holder = { value: null };
    let refused = 0;
    for (const _ of Array.from({ length: RUNS })) {
      try { holder.value = [new ArrayBuffer(SIZE)]; holder.value = null; new ArrayBuffer(SIZE); } catch (error) { refused++; }
    }
    expect(refused).toBe(0);
  });
});

describe("a returned call's own value", () => {
  test("in the registers it shared with its caller", () => {
    const make = () => { const buffer = new ArrayBuffer(SIZE); return buffer.byteLength; };
    let refused = 0;
    for (const _ of Array.from({ length: RUNS })) {
      try { make(); new ArrayBuffer(SIZE); } catch (error) { refused++; }
    }
    expect(refused).toBe(0);
  });

  test("in the registers it shared with its caller, before a class's construction", () => {
    class Box { constructor(buffer) { this.size = buffer.byteLength; } }
    const make = () => { const buffer = new ArrayBuffer(SIZE); return buffer.byteLength; };
    let refused = 0;
    for (const _ of Array.from({ length: RUNS })) {
      try { make(); new Box(new ArrayBuffer(SIZE)); } catch (error) { refused++; }
    }
    expect(refused).toBe(0);
  });

  test("in the registers it shared with its caller, before an allocation that is no call", () => {
    // sized, as measured, so that the text and two results fit beside nothing else and not beside the buffer; the
    // buffer in a register of make's that the caller's own instructions never write
    const text = "x".repeat(Math.floor(Goccia.gc.maxBytes * 0.15));
    const make = () => { const a = 1, b = 2, c = 3; const buffer = new ArrayBuffer(SIZE); return buffer.byteLength + a + b + c; };
    let refused = 0;
    for (const _ of Array.from({ length: RUNS })) {
      try { make(); text + "!"; } catch (error) { refused++; }
    }
    expect(refused).toBe(0);
  });

  test("its argument, after a native getter read it, through a bound Function.prototype.call", () => {
    const size = (buffer) => buffer.byteLength;
    const call = Function.prototype.call.bind(size);
    let refused = 0;
    for (const _ of Array.from({ length: RUNS })) {
      try { call(null, new ArrayBuffer(SIZE)); } catch (error) { refused++; }
    }
    expect(refused).toBe(0);
  });
});

describe("a temporary of an expression whose value was used", () => {
  test("by a condition", () => {
    let refused = 0;
    for (const _ of Array.from({ length: RUNS })) {
      try { if ([new ArrayBuffer(SIZE)]) { } new ArrayBuffer(SIZE); } catch (error) { refused++; }
    }
    expect(refused).toBe(0);
  });

  test("by a declaration's initializer", () => {
    let refused = 0;
    for (const _ of Array.from({ length: RUNS })) {
      try { const n = [new ArrayBuffer(SIZE)].length; new ArrayBuffer(SIZE + n); } catch (error) { refused++; }
    }
    expect(refused).toBe(0);
  });

  test("by a switch head", () => {
    let refused = 0;
    for (const _ of Array.from({ length: RUNS })) {
      try { switch ([new ArrayBuffer(SIZE)].length) { default: } new ArrayBuffer(SIZE); } catch (error) { refused++; }
    }
    expect(refused).toBe(0);
  });

  test("by a conditional expression's test", () => {
    let refused = 0;
    for (const _ of Array.from({ length: RUNS })) {
      try { const n = [new ArrayBuffer(SIZE)] ? 1 : 0; new ArrayBuffer(SIZE + n); } catch (error) { refused++; }
    }
    expect(refused).toBe(0);
  });

  test("by a loop's condition", () => {
    let refused = 0;
    for (const _ of Array.from({ length: RUNS })) {
      try { for (; [new ArrayBuffer(SIZE)].length === 0;) { } new ArrayBuffer(SIZE); } catch (error) { refused++; }
    }
    expect(refused).toBe(0);
  });
});

describe("a kept value", () => {
  test("is still refused", () => {
    const held = [];
    let refused = 0;
    for (const _ of Array.from({ length: RUNS })) {
      try { held.push(new ArrayBuffer(SIZE)); } catch (error) { refused++; }
    }
    expect(refused).toBe(RUNS - 1);
  });
});
