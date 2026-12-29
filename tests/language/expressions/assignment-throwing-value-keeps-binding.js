/*---
description: When the value of an assignment or compound assignment throws, the binding keeps its previous value
features: [assignment, compound-assignment-operators, accessor-properties, Proxy, let, class]
---*/

const throwing = {
  get p() {
    throw new Error("read");
  },
};

describe("a throwing value leaves the binding as it was", () => {
  test("x = y.p and x = x.p", () => {
    const run = () => {
      const source = throwing;
      let x = 1;
      try {
        x = source.p;
      } catch (error) {
        expect(error.message).toBe("read");
      }
      const before = x;
      let base = throwing;
      try {
        base = base.p;
      } catch {
        // base keeps the object it held
      }
      return [before === 1, base === throwing];
    };
    expect(run()).toEqual([true, true]);
  });

  test("x = a[i] through a throwing Proxy and x = a + b with a throwing valueOf", () => {
    const run = () => {
      const trap = new Proxy([], {
        get() {
          throw new Error("trap");
        },
      });
      const bad = { valueOf() { throw new Error("valueOf"); } };
      let x = "kept";
      let y = 2;
      try { x = trap[0]; } catch { /* x unchanged */ }
      try { y = y + bad; } catch { /* y unchanged */ }
      try { y += bad; } catch { /* y unchanged */ }
      return [x, y];
    };
    expect(run()).toEqual(["kept", 2]);
  });

  test("this.x op= v keeps the property when the value throws", () => {
    class Counter {
      constructor() {
        this.count = 5;
      }
      bump(source) {
        this.count += source.p;
      }
    }
    const counter = new Counter();
    expect(() => counter.bump(throwing)).toThrow(Error);
    expect(counter.count).toBe(5);
  });

  // seen(x): a lost value may be none that script can name
  const seen = (x) => [typeof x, x === undefined, x ?? "nullish"];

  test("x = later, a variable not initialized yet", () => {
    let x = 1;
    expect(() => { x = later; }).toThrow(ReferenceError);
    const direct = (y) => { try { y = later; } catch {} return seen(y); };
    expect(seen(x)).toEqual(["number", false, 1]);
    expect(direct(1)).toEqual(["number", false, 1]);
    let later = 2;
    expect(direct(1)).toEqual(["number", false, 2]);
  });

  test("x = later in the same function", () => {
    const run = (x) => { try { x = later; } catch {} let later = 2; return [...seen(x), later]; };
    expect(run(1)).toEqual(["number", false, 1, 2]);
  });

  test("x = flag ? later : 0", () => {
    const run = (x) => { try { x = x ? later : 0; } catch {} let later = 2; return [...seen(x), later]; };
    expect(run(1)).toEqual(["number", false, 1, 2]);
  });

  test("a parameter default that reads a later parameter", () => {
    let kept = null;
    const keep = (x) => { kept = seen(x); return 5; };
    const run = (a = 1, b = [() => { try { a = c; } catch {} return keep(a); }][0](), c = 3) => [a, b, c];
    expect(run()).toEqual([1, 5, 3]);
    expect(kept).toEqual(["number", false, 1]);
  });

  test("x = this before super()", () => {
    let kept = null;
    class Derived extends Object {
      constructor(x) {
        try { x = this; } catch {}
        kept = seen(x);
        super();
      }
    }
    expect(new Derived(1)).toBeInstanceOf(Derived);
    expect(kept).toEqual(["number", false, 1]);
  });

  test("x = this in an arrow function before super()", () => {
    class Derived extends Object {
      constructor() {
        const read = (x) => { try { x = this; } catch {} return x; };
        const before = seen(read(1));
        super();
        this.kept = [before, read(1) === this];
      }
    }
    expect(new Derived().kept).toEqual([["number", false, 1], true]);
  });
});
