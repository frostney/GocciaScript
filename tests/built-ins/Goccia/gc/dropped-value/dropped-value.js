/*---
description: >
  A value the script can no longer reach is not kept alive by a register: not
  by a temporary of the expression that made it once its binding drops it or
  its value has been used, and not by the registers a returned call shared with
  its caller or a native constructor's unused receiver slot, and not by what a
  finished part of a statement made: a loop's last item, super()'s arguments,
  a field initializer's call. Each loop below allocates so much on every turn
  and drops it, in the same function, that a turn fits only when the turn
  before it left nothing behind. A program that keeps what it allocates is
  still refused.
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

describe("a value a finished part of a statement made", () => {
  test("a for-of loop's last item, once the loop ends", () => {
    let refused = 0;
    for (const _ of Array.from({ length: RUNS })) {
      try {
        for (const chunk of [new ArrayBuffer(SIZE)]) {}
        new ArrayBuffer(SIZE);
      } catch (error) { refused++; }
    }
    expect(refused).toBe(0);
  });

  test("a local of a function that ends in a spread call", () => {
    const add = (a, b) => a + b;
    const pair = [1, 2];
    const spread = () => { const buffer = new ArrayBuffer(SIZE); buffer.byteLength; return add(...pair); };
    let sum = 0;
    let refused = 0;
    for (const _ of Array.from({ length: RUNS })) {
      try { sum += spread(); new ArrayBuffer(SIZE); } catch (error) { refused++; }
    }
    expect(sum).toBe(3 * RUNS);
    expect(refused).toBe(0);
  });

  test("a call's value, while a native class's subclass constructs", () => {
    class Buffer extends ArrayBuffer {}
    const make = () => { const buffer = new ArrayBuffer(SIZE); return buffer.byteLength; };
    const build = () => { make(); const buffer = new Buffer(SIZE); return buffer.byteLength; };
    let length = 0;
    let refused = 0;
    for (const _ of Array.from({ length: RUNS })) {
      try { length = build(); new ArrayBuffer(SIZE); } catch (error) { refused++; }
    }
    expect(length).toBe(SIZE);
    expect(refused).toBe(0);
  });

  test("a field initializer's call, once the instance is made", () => {
    const make = () => { const buffer = new ArrayBuffer(SIZE); return buffer.byteLength; };
    class Box { size = make(); }
    let refused = 0;
    for (const _ of Array.from({ length: RUNS })) {
      try { new Box(); make(); new ArrayBuffer(SIZE); } catch (error) { refused++; }
    }
    expect(refused).toBe(0);
  });

  test("super()'s argument, while the fields initialize", () => {
    const make = () => new ArrayBuffer(SIZE).byteLength;
    class Parent { constructor(buffer) { this.length = buffer.byteLength; } }
    class Child extends Parent {
      size = make();
      constructor() { super(new ArrayBuffer(SIZE)); }
    }
    let length = 0;
    let refused = 0;
    for (const _ of Array.from({ length: RUNS })) {
      try { length = new Child().length; } catch (error) { refused++; }
    }
    expect(length).toBe(SIZE);
    expect(refused).toBe(0);
  });

  test("a static field's call, while the next static field initializes", () => {
    const make = () => new ArrayBuffer(SIZE).byteLength;
    let size = 0;
    let refused = 0;
    for (const _ of Array.from({ length: RUNS })) {
      try {
        class Sizes { static first = make(); static second = new ArrayBuffer(SIZE).byteLength; }
        size = Sizes.second;
      } catch (error) { refused++; }
    }
    expect(size).toBe(SIZE);
    expect(refused).toBe(0);
  });
});

// A collection does not look again at the frames below one that has stayed on the stack since the collection before.
// Here the collecting call is another one on every turn, at the same place and depth, and the frame below it has run
// in between and dropped a value.
describe("a value the caller of the collecting call dropped", () => {
  const TURNS = 2; // the second meets the frames as the first left them
  const collect = () => new ArrayBuffer(SIZE).byteLength;
  const refusals = (call) => {
    let refused = 0;
    let total = 0;
    for (const _ of Array.from({ length: TURNS })) {
      try {
        const kept = new ArrayBuffer(SIZE);
        total += kept.byteLength;
        total += call();
      } catch (error) { refused++; }
    }
    return [refused, total];
  };
  const none = [0, 2 * TURNS * SIZE];
  class Made { constructor() { this.size = collect(); } }
  class Base { constructor(size) { this.size = size; } }
  class Derived extends Base { extra = collect(); constructor() { super(0); } }
  const realmCall = new ShadowRealm().evaluate("(call) => 0 + call()");
  const holder = { get size() { return collect(); }, *steps() { yield collect(); } };

  test.each([
    ["a function", collect],
    ["a function that calls another", () => 0 + collect()],
    ["a function with a rest parameter", () => ((...rest) => collect())(1, 2, 3)],
    ["a spread call", () => ((a, b) => collect())(...[1, 2])],
    ["a getter", () => holder.size],
    ["a constructor", () => new Made().size],
    ["a field initializer", () => new Derived().extra],
    ["a generator", () => { let sum = 0; for (const size of holder.steps()) sum += size; return sum; }],
    ["a native function's callback", () => [0].map(() => collect())[0]],
    ["a throw through calls a collection cleared, caught below them", () => {
      const fail = (depth) => { if (depth > 0) return 0 + fail(depth - 1); collect(); throw new Error("past the collection"); };
      try { fail(5); } catch (error) { if (error.message !== "past the collection") throw error; }
      return 0 + collect();
    }],
    ["a call that writes its waiting caller's variable", () => {
      let held = null;
      const inner = () => { held = new ArrayBuffer(SIZE); held = null; return 0 + collect(); };
      return inner() + (held === null ? 0 : 1);
    }],
    ["a function of another realm", () => realmCall(collect)],
    ["tail calls past the depth from which they reuse their frame", () => {
      const down = (depth) => (depth === 0 ? collect() : down(depth - 1));
      return down(2000);
    }],
  ])("%s", (_, call) => {
    expect(refusals(call)).toEqual(none);
  });

  test("an async function resumed between the collections", async () => {
    let refused = 0;
    let total = 0;
    for (const _ of Array.from({ length: TURNS })) {
      await null;
      try {
        const kept = new ArrayBuffer(SIZE);
        total += kept.byteLength;
        total += [0].map(() => collect())[0];
      } catch (error) { refused++; }
    }
    expect([refused, total]).toEqual(none);
  });

  test("below a thousand calls that wait", () => {
    const down = (depth) => (depth === 0 ? refusals(collect) : [...down(depth - 1)]);
    expect(down(1000)).toEqual(none);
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
