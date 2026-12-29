/*---
description: >
  `++` and `--` keep the BigInt that an object operand converts to
  (ToNumeric), before and after the operand, on every kind of reference.
features: [BigInt, class-fields-private]
---*/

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

  test("on a variable a closure captures", () => {
    let a = five();
    const step = () => a++;
    expect([step(), step(), a]).toEqual([5n, 6n, 7n]);
    expect(conversions).toBe(1);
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
  test("an object that converts to a number or a string gives a number", () => {
    let a = { valueOf: () => 5 }, b = { valueOf: () => "7" }, c = { [Symbol.toPrimitive]: (hint) => hint };
    expect([a++, a]).toEqual([5, 6]);
    expect([b--, b]).toEqual([7, 6]);
    expect([c++, c]).toEqual([NaN, NaN]);
  });

  test("a Symbol throws a TypeError and leaves the operand", () => {
    const symbol = Symbol("s");
    let a = symbol;
    const o = { a: { valueOf: () => symbol } };
    const kept = o.a;
    expect(() => a++).toThrow(TypeError);
    expect(() => o.a--).toThrow(TypeError);
    expect(a).toBe(symbol);
    expect(o.a).toBe(kept);
  });

  test("Number() and unary plus still treat a BigInt as before", () => {
    expect(() => +five()).toThrow(TypeError);
    expect(Number(five())).toBe(5);
  });
});
