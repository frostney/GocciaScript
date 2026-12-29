/*---
description: Increment and decrement operators on BigInt values, and on objects that convert to one
features: [bigint, class-fields-private]
---*/

test("postfix increment on BigInt variable", () => {
  let i = 10n;
  const old = i++;
  expect(old).toBe(10n);
  expect(i).toBe(11n);
});

test("postfix decrement on BigInt variable", () => {
  let i = 10n;
  const old = i--;
  expect(old).toBe(10n);
  expect(i).toBe(9n);
});

test("prefix increment on BigInt variable", () => {
  let i = 10n;
  const result = ++i;
  expect(result).toBe(11n);
  expect(i).toBe(11n);
});

test("prefix decrement on BigInt variable", () => {
  let i = 10n;
  const result = --i;
  expect(result).toBe(9n);
  expect(i).toBe(9n);
});

test("increment BigInt zero", () => {
  let i = 0n;
  i++;
  expect(i).toBe(1n);
});

test("decrement BigInt zero", () => {
  let i = 0n;
  i--;
  expect(i).toBe(-1n);
});

test("increment negative BigInt", () => {
  let i = -5n;
  i++;
  expect(i).toBe(-4n);
});

test("decrement negative BigInt", () => {
  let i = -1n;
  i--;
  expect(i).toBe(-2n);
});

test("increment large BigInt", () => {
  let i = 9007199254740992n;
  i++;
  expect(i).toBe(9007199254740993n);
});

test("increment on BigInt object property", () => {
  const obj = { count: 5n };
  obj.count++;
  expect(obj.count).toBe(6n);
});

test("decrement on BigInt object property", () => {
  const obj = { count: 5n };
  obj.count--;
  expect(obj.count).toBe(4n);
});

test("prefix increment on BigInt computed property", () => {
  const obj = { x: 3n };
  const key = "x";
  const result = ++obj[key];
  expect(result).toBe(4n);
  expect(obj.x).toBe(4n);
});

test("postfix decrement on BigInt computed property", () => {
  const arr = [10n, 20n, 30n];
  const old = arr[1]--;
  expect(old).toBe(20n);
  expect(arr[1]).toBe(19n);
});

let conversions = 0;
const five = () => ({ valueOf() { conversions++; return 5n; } });

describe("++ and -- on an object that converts to a BigInt", () => {
  beforeEach(() => { conversions = 0; });

  test("on a variable", () => {
    let a = five(), b = five(), c = five(), d = five();
    expect([a++, a]).toEqual([5n, 6n]);
    expect([b--, b]).toEqual([5n, 4n]);
    expect([++c, c]).toEqual([6n, 6n]);
    expect([--d, d]).toEqual([4n, 4n]);
    expect(conversions).toBe(4);
  });

  test("with the hint number", () => {
    let a = { [Symbol.toPrimitive]: (hint) => (hint === "number" ? 5n : 1) };
    expect([a++, a]).toEqual([5n, 6n]);
  });

  test("on a variable a closure captures", () => {
    let a = five(), b = five();
    const step = () => a++;
    const stepBefore = () => ++b;
    expect([step(), step(), a]).toEqual([5n, 6n, 7n]);
    expect([stepBefore(), stepBefore(), b]).toEqual([6n, 7n, 7n]);
    expect(conversions).toBe(2);
  });

  test("on a property", () => {
    const o = { a: five(), b: five(), c: five(), d: five(), e: five() };
    expect([o.a++, o.a]).toEqual([5n, 6n]);
    expect([o.b--, o.b]).toEqual([5n, 4n]);
    expect([++o.c, o.c]).toEqual([6n, 6n]);
    expect([--o.d, o.d]).toEqual([4n, 4n]);
    o.e++;
    expect(o.e).toBe(6n);
    expect(conversions).toBe(5);
  });

  test("on a computed key", () => {
    const o = { a: five(), b: five() };
    const list = [five(), five()];
    const a = "a", b = "b";
    expect([o[a]++, o.a]).toEqual([5n, 6n]);
    expect([--o[b], o.b]).toEqual([4n, 4n]);
    expect([list[0]--, list[0]]).toEqual([5n, 4n]);
    expect([++list[1], list[1]]).toEqual([6n, 6n]);
    expect(conversions).toBe(4);
  });

  test("on a private field", () => {
    class Counter {
      #value = five();
      #other = five();
      post() { return [this.#value++, this.#value]; }
      pre() { return [--this.#other, this.#other]; }
    }
    const counter = new Counter();
    expect(counter.post()).toEqual([5n, 6n]);
    expect(counter.pre()).toEqual([4n, 4n]);
    expect(conversions).toBe(2);
  });

  test("on a super property", () => {
    class Parent { get value() { return five(); } set value(next) { this.stored = next; } }
    class Child extends Parent {
      post() { return [super.value++, this.stored]; }
      pre() { return [--super["value"], this.stored]; }
    }
    expect(new Child().post()).toEqual([5n, 6n]);
    expect(new Child().pre()).toEqual([4n, 4n]);
    expect(conversions).toBe(2);
  });

  test("in a loop that runs often", () => {
    let sum = 0n;
    for (const _ of Array.from({ length: 2000 })) { let y = five(); sum += y++; sum += y; }
    expect(sum).toBe(22000n);
    expect(conversions).toBe(2000);
  });
});

describe("other operands", () => {
  test("an object that converts to a number gives a number", () => {
    let a = { valueOf: () => 5 };
    expect([a++, a]).toEqual([5, 6]);
  });

  test("an object that converts to a numeric string gives a number", () => {
    let a = { valueOf: () => "7" };
    expect([a--, a]).toEqual([7, 6]);
  });

  test("a Symbol throws a TypeError and leaves the operand", () => {
    const symbol = Symbol("s");
    let a = symbol;
    expect(() => a++).toThrow(TypeError);
    expect(a).toBe(symbol);
  });

  test("an object that converts to a Symbol throws a TypeError and stays the operand", () => {
    const o = { a: { valueOf: () => Symbol("s") } };
    const kept = o.a;
    expect(() => o.a--).toThrow(TypeError);
    expect(o.a).toBe(kept);
  });

  test("unary plus throws a TypeError for an object that converts to a BigInt", () => {
    expect(() => +five()).toThrow(TypeError);
  });

  test("Number() gives a number for an object that converts to a BigInt", () => {
    expect(Number(five())).toBe(5);
  });
});
