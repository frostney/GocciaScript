/*---
description: >
  A chained assignment stores from right to left: x = o.p = v writes x after
  o.p, so x still has its old value while o.p's setter runs and when that
  store throws.
features: [assignment-operators]
---*/

const refusing = () => ({ set p(value) { throw new RangeError("refused"); } });

describe("x = target = value", () => {
  test.each([
    ["o.p", (x) => { const o = refusing(); try { x = o.p = 5; } catch {} return x; }],
    ["o[k]", (x) => { const o = refusing(), k = "p"; try { x = o[k] = 5; } catch {} return x; }],
    ["o.#p", (x) => {
      class C {
        set #p(value) { throw new RangeError("refused"); }
        run(y) { try { y = this.#p = 5; } catch {} return y; }
      }
      return new C().run(x);
    }],
    ["super.p", (x) => {
      const o = { __proto__: refusing(), run(y) { try { y = super.p = 5; } catch {} return y; } };
      return o.run(x);
    }],
    ["a frozen object's property", (x) => {
      const o = Object.freeze({ p: 1 });
      try { x = o.p = 5; } catch {}
      return x;
    }],
    ["a const", (x) => { const c = 0; try { x = c = 5; } catch {} return x; }],
    ["a variable not initialized yet", (x) => { try { x = later = 5; } catch {} let later; return x; }],
    ["a global that does not exist", (x) => { try { x = noSuchGlobal = 5; } catch {} return x; }],
  ])("a store to %s that throws leaves x", (_, run) => {
    expect(run(1)).toBe(1);
  });

  test("a store that throws keeps an update the value made", () => {
    const run = (o, x) => { try { x = o.p = x++; } catch (error) { return [error.name, x]; } };
    expect(run(refusing(), 1)).toEqual(["RangeError", 2]);
  });

  test("a setter reads x's old value", () => {
    let x = 1, seen = null;
    const o = { set p(value) { seen = [value, x]; } };
    x = o.p = 5;
    expect(seen).toEqual([5, 1]);
    expect(x).toBe(5);
  });

  test("a setter reads the update the value made, and x gets the old value", () => {
    let x = 1, seen = null;
    const o = { set p(value) { seen = [value, x]; } };
    x = o.p = x++;
    expect(seen).toEqual([1, 2]);
    expect(x).toBe(1);
  });

  test("a setter that reads the variable being declared throws a ReferenceError", () => {
    let seen = null;
    const read = () => x;
    const o = { set p(value) { try { read(); } catch (error) { seen = error; } } };
    let x = o.p = 5;
    expect(seen).toBeInstanceOf(ReferenceError);
    expect(x).toBe(5);
  });

  test("the target uses x's old value as its object", () => {
    const first = { n: 1 };
    let x = first;
    x = x.next = { n: 2 };
    expect(first).toEqual({ n: 1, next: { n: 2 } });
    expect(x).toBe(first.next);
  });

  test("a setter reads the last value at each step of a loop that runs often", () => {
    const o = { sum: 0, set p(value) { this.sum += x; } };
    let x = 0;
    for (const _ of Array.from({ length: 3000 })) x = o.p = x + 1;
    expect([x, o.sum]).toEqual([3000, 4498500]);
  });
});
