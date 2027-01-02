/*---
description: Under strict types a function with an enforced return type throws a TypeError instead of returning a value of another type
features: [types-as-comments, strict-type-enforcement]
---*/

const mismatch = (run) => {
  try {
    run();
  } catch (error) {
    return `${error.name}: ${error.message}`;
  }
  return "no error";
};

describe("the forms a return type is enforced for", () => {
  test("number", () => {
    const f = (value): number => value;
    expect(f(1)).toBe(1);
    expect(f(1.5)).toBe(1.5);
    expect(f(NaN)).toBeNaN();
    expect(mismatch(() => f("1"))).toBe("TypeError: Type 'string' is not assignable to type 'number'");
    expect(mismatch(() => f(1n))).toBe("TypeError: Type 'bigint' is not assignable to type 'number'");
    expect(mismatch(() => f(null))).toBe("TypeError: Type 'null' is not assignable to type 'number'");
    expect(mismatch(() => f(undefined))).toBe("TypeError: Type 'undefined' is not assignable to type 'number'");
    expect(() => f({ valueOf: () => 1 })).toThrow(TypeError);
  });

  test("string and boolean", () => {
    const text = (value): string => value;
    const flag = (value): boolean => value;
    expect(text("a")).toBe("a");
    expect(text("a" + "b".repeat(40))).toHaveLength(41);
    expect(() => text(5)).toThrow(TypeError);
    expect(flag(false)).toBe(false);
    expect(() => flag(0)).toThrow(TypeError);
    expect(() => flag("true")).toThrow(TypeError);
  });

  test("object, array, tuple, function and constructor types refuse a primitive", () => {
    const object = (value): object => value;
    const list = (value): string[] => value;
    const frozen = (value): readonly string[] => value;
    const pair = (value): [number, string] => value;
    const callback = (value): ((x: number) => number) => value;
    const constructor = (value): new () => object => value;
    for (const f of [object, list, frozen, pair, callback, constructor]) {
      expect(typeof f([])).toBe("object");
      expect(typeof f(() => 1)).toBe("function");
      expect(() => f("text")).toThrow(TypeError);
      expect(() => f(null)).toThrow(TypeError);
      expect(() => f(undefined)).toThrow(TypeError);
    }
  });

  test("a function, tuple or array type whose first name is `is` makes no predicate and refuses a primitive", () => {
    const fn = () => 0;
    const one = (value): (is: number) => number => value;
    const defaulted = (value): (is = a > b) => number => value;
    const optional = (value): (is?: number) => number => value;
    const generic = (value): <is>(x: is) => is => value;
    const tuple = (value): [is: number] => value;
    const list = (value): (is)[] => value;
    for (const f of [one, defaulted, optional, generic]) {
      expect(() => f(5)).toThrow(TypeError);
      expect(f(fn)).toBe(fn);
    }
    for (const f of [tuple, list]) {
      expect(() => f(5)).toThrow(TypeError);
      expect(f([1])).toEqual([1]);
    }
    class Box {
      m(): (is: number) => number { return 5; }
    }
    expect(() => new Box().m()).toThrow(TypeError);
  });
});

describe("return types that stay unenforced", () => {
  test("unions, names, any, unknown, void, undefined, never and literal types", () => {
    type Alias = number;
    const union = (value): string | number => value;
    const nullable = (value): object | null => value;
    const named = (value): Alias => value;
    const list = (value): Array<string> => value;
    const any = (value): any => value;
    const unknown = (value): unknown => value;
    const nothing = (value): void => value;
    const undef = (value): undefined => value;
    const never = (value): never => value;
    const literal = (value): "a" => value;
    const shape = (value): { x: number } => value;
    for (const f of [union, nullable, named, list, any, unknown, nothing, undef, never, literal, shape]) {
      expect(f(true)).toBe(true);
      expect(f(undefined)).toBe(undefined);
    }
  });

  test("a type predicate returns a boolean, whatever type it names", () => {
    const isList = (value): value is string[] => Array.isArray(value);
    const isEmpty = (value): value is [] => value.length === 0;
    const isText = (value): value is string => typeof value === "string";
    const isCallback = (value): value is () => void => typeof value === "function";
    const check = (value): asserts value => {};
    const checkList = (value): asserts value is string[] => {};
    const checkText = (value): asserts value is string => {};
    const checkNamed = (is): is is string[] => true;
    const checkReadonly = (readonly): readonly is [] => true;
    expect([isList([]), isEmpty([]), isText(1), isCallback(1)]).toEqual([true, true, false, false]);
    // `asserts value` alone has no `is`: it reads as an unknown name, which is not enforced.
    expect([check(1), checkList(1), checkText(1)]).toEqual([undefined, undefined, undefined]);
    expect(checkNamed(1)).toBe(true);
    // TypeScript reads `readonly is []` as a predicate on a value named `readonly`.
    expect(checkReadonly(1)).toBe(true);
    class Box {
      full = true;
      isFull(): this is Box[] { return this.full; }
      self(): this { return this; }
    }
    const box = new Box();
    expect(box.isFull()).toBe(true);
    expect(box.self()).toBe(box);
  });

  test("the element type of an array named by a type query is an array", () => {
    const is = 1;
    const list = (value): typeof is[] => value;
    expect(list([1])).toEqual([1]);
    expect(() => list(1)).toThrow(TypeError);
  });
});

describe("every kind of function", () => {
  test("arrow functions with a block body", () => {
    const f = (value): number => { return value; };
    expect(f(1)).toBe(1);
    expect(() => f("s")).toThrow(TypeError);
  });

  test("object methods and getters", () => {
    const key = "computed";
    const o = {
      held: "s",
      plain(): number { return this.held; },
      [key](): number { return this.held; },
      get read(): number { return this.held; },
      get [key + "Read"](): number { return this.held; },
      arrow: (): number => "s",
    };
    const reads = [
      () => o.plain(), () => o.computed(), () => o.read, () => o.computedRead,
    ];
    for (const read of reads) expect(read).toThrow(TypeError);
    expect(() => o.arrow()).toThrow(TypeError);
    o.held = 3;
    expect(reads.map((read) => read())).toEqual([3, 3, 3, 3]);
  });

  test("class methods and getters, static, private and computed", () => {
    const key = "computed";
    class C {
      static held = "s";
      static fixed(): number { return C.held; }
      static get fixedRead(): number { return C.held; }
      #hidden(): number { return C.held; }
      get #hiddenRead(): number { return C.held; }
      plain(): number { return C.held; }
      get read(): number { return C.held; }
      [key](): number { return C.held; }
      get [key + "Read"](): number { return C.held; }
      hidden() { return this.#hidden(); }
      hiddenRead() { return this.#hiddenRead; }
      field = (): number => C.held;
    }
    const c = new C();
    const reads = [
      () => C.fixed(), () => C.fixedRead, () => c.plain(), () => c.read, () => c.computed(),
      () => c.computedRead, () => c.hidden(), () => c.hiddenRead(), () => c.field(),
    ];
    for (const read of reads) expect(read).toThrow(TypeError);
    C.held = 4;
    expect(reads.map((read) => read())).toEqual(reads.map(() => 4));
  });

  test("an override is checked against its own annotation", () => {
    class Base { value(): number { return 1; } }
    class Loose extends Base { value() { return "s"; } }
    class Wrong extends Base { value(): number { return "s"; } }
    expect(new Loose().value()).toBe("s");
    expect(() => new Wrong().value()).toThrow(TypeError);
  });

  test("a call through a bound function, Reflect.apply or a callback", () => {
    const f = (value): number => value;
    expect(() => f.bind(null, "s")()).toThrow(TypeError);
    expect(() => Reflect.apply(f, null, ["s"])).toThrow(TypeError);
    expect(() => ["s"].map(f)).toThrow(TypeError);
    expect([1, 2].map(f)).toEqual([1, 2]);
  });

  test("nested functions keep their own types", () => {
    const outer = (): string => {
      const inner = (): number => 1;
      const loose = () => true;
      return `${inner()}${loose()}`;
    };
    expect(outer()).toBe("1true");
    const swapped = (): string => {
      const inner = (): number => "s";
      return inner();
    };
    expect(mismatch(swapped)).toBe("TypeError: Type 'string' is not assignable to type 'number'");
  });
});

describe("async functions and generators", () => {
  // the annotation is the type of the promise or generator object the call gives
  test("the value an async function resolves to is not checked", async () => {
    const named = async (): Promise<number> => "s";
    const direct = async (): object => "s";
    const text = async (): string => 1;
    expect(await named()).toBe("s");
    expect(await direct()).toBe("s");
    expect(await text()).toBe(1);
  });

  test("the values a generator method yields and returns are not checked", async () => {
    const o = {
      *values(): object { yield 1; return 2; },
      async *later(): object { yield 1; return 2; },
    };
    const values = o.values();
    expect([values.next().value, values.next().value]).toEqual([1, 2]);
    const later = o.later();
    expect([(await later.next()).value, (await later.next()).value]).toEqual([1, 2]);
  });

  test("a checked function inside an async function rejects its promise", async () => {
    const read = (): number => "s";
    const run = async () => read();
    let error;
    try { await run(); } catch (caught) { error = caught; }
    expect(error instanceof TypeError).toBe(true);
  });
});

describe("returning without a value", () => {
  test("running off the end or a bare return gives undefined, which is checked", () => {
    const end = (flag): number => { if (flag) { return 1; } };
    const bare = (flag): string => { if (flag) { return "s"; } return; };
    const empty = (): object => {};
    expect(end(true)).toBe(1);
    expect(bare(true)).toBe("s");
    expect(mismatch(() => end(false))).toBe("TypeError: Type 'undefined' is not assignable to type 'number'");
    expect(() => bare(false)).toThrow(TypeError);
    expect(empty).toThrow(TypeError);
  });

  test("a function that throws, or never reaches its end, is not checked", () => {
    const fail = (): number => { throw new RangeError("stop"); };
    const loop = (): number => { for (const value of [1, 2]) { if (value === 2) { return value; } } };
    expect(fail).toThrow(RangeError);
    expect(loop()).toBe(2);
  });
});

describe("the value checked is the one the caller gets", () => {
  test("a finally block that returns replaces the value before the check", () => {
    const f = (value): number => { try { return "s"; } finally { return value; } };
    expect(f(1)).toBe(1);
    expect(() => f("t")).toThrow(TypeError);
  });

  test("a finally block runs before the check fails", () => {
    const seen = [];
    const f = (value): number => { try { return value; } finally { seen.push(value); } };
    expect(f(1)).toBe(1);
    expect(() => f("s")).toThrow(TypeError);
    expect(seen).toEqual([1, "s"]);
  });

  test("each of many returns through one finally block is checked, at its own place", () => {
    const seen = [];
    const f = (n, value): number => {
      try {
        if (n === 0) return value;
        if (n === 1) return value;
        if (n === 2) return value;
        if (n === 3) return value;
        if (n === 4) return;
      } finally {
        seen.push(n);
      }
      return 0;
    };
    const line = (n) => {
      try {
        f(n, "s");
      } catch (error) {
        return Number(error.stack.match(/:(\d+):\d+/)[1]);
      }
    };
    expect([0, 1, 2, 3, 5].map((n) => f(n, 7))).toEqual([7, 7, 7, 7, 0]);
    const first = line(0);
    expect([0, 1, 2, 3, 4].map((n) => line(n) - first)).toEqual([0, 1, 2, 3, 4]);
    expect(seen).toEqual([0, 1, 2, 3, 5, 0, 0, 1, 2, 3, 4]);
  });

  test("an iterator that fails to close is located at the first of the returns that go on together", () => {
    const unclosable = { [Symbol.iterator]: () => ({ next: () => ({ done: false }), return: () => 1 }) };
    const run = (n): number => {
      try {
        for (const _ of unclosable) {
          try {
            if (n === 0) null.missing;
            if (n === 1) return n;
            if (n === 2) return n;
            if (n === 3) return n;
          } finally {
            try { n += 0; } finally { n += 0; }
          }
        }
      } finally {
        try { n += 0; } finally { n += 0; }
      }
      return 0;
    };
    const line = (n) => {
      try {
        run(n);
      } catch (error) {
        return Number(error.stack.match(/at run .*?:(\d+):\d+/)[1]);
      }
    };
    const first = line(0) + 1;

    expect([1, 2, 3].map(line)).toEqual([first, first, first]);
  });

  test("the function's own catch does not see the failed check", () => {
    const seen = [];
    const f = (): number => {
      try { return "s"; } catch (error) { seen.push(error); return 1; }
    };
    const fromCatch = (): number => { try { throw 1; } catch { return "s"; } };
    expect(f).toThrow(TypeError);
    expect(fromCatch).toThrow(TypeError);
    expect(seen).toEqual([]);
  });

  test("an iterator is closed before the check", () => {
    const seen = [];
    const values = {
      [Symbol.iterator]: () => ({
        next: () => ({ value: "s", done: false }),
        return: () => { seen.push("closed"); return {}; },
      }),
    };
    const f = (): number => { for (const value of values) { return value; } };
    expect(f).toThrow(TypeError);
    expect(seen).toEqual(["closed"]);
    // (a throw closes the iterator too: only an error of the close itself shows which came first)
    const refusing = {
      [Symbol.iterator]: () => ({
        next: () => ({ value: "s", done: false }),
        return: () => { throw new RangeError("close"); },
      }),
    };
    const g = (): number => { for (const value of refusing) { return value; } };
    expect(g).toThrow(RangeError);
  });

  test("a resource is disposed before the check", () => {
    const seen = [];
    const f = (): number => {
      using resource = { [Symbol.dispose]: () => { seen.push("disposed"); } };
      return "s";
    };
    expect(f).toThrow(TypeError);
    expect(seen).toEqual(["disposed"]);
    const g = (): number => {
      using resource = { [Symbol.dispose]: () => { throw new RangeError("dispose"); } };
      return "s";
    };
    expect(g).toThrow(RangeError);
  });

  test("a call in a return is checked past the depth where a tail call would reuse the frame", () => {
    const text = () => "s";
    const one = () => 1;
    const f = (n, end): number => n > 0 ? f(n - 1, end) : end();
    const outer = (n): number => n > 0 ? loose(n - 1) : 1;
    const loose = (n) => n > 0 ? loose(n - 1) : text();
    expect(f(2000, one)).toBe(1);
    expect(() => f(2000, text)).toThrow(TypeError);
    expect(() => outer(2000)).toThrow(TypeError);
    const checked = (): number => text();
    const deep = (n) => {
      if (n > 0) {
        const name = deep(n - 1);
        return name;
      }
      try {
        checked();
        return "none";
      } catch (e) {
        return e.name;
      }
    };
    expect(deep(1500)).toBe("TypeError");
  });

  test("a class constructor is not checked: its caller gets the object", () => {
    class Point {
      constructor(): number { this.x = 1; }
    }
    expect(new Point().x).toBe(1);
  });
});

describe("the value a checked call gives", () => {
  test("every branch of a conditional, logical or comma expression is checked", () => {
    const text = () => "s";
    const one = () => 1;
    const pick = (flag): number => flag ? one() : text();
    const or = (value): number => value || text();
    const nullish = (value): number => value ?? text();
    const last = (): number => (one(), text());
    expect([pick(true), or(2), nullish(0)]).toEqual([1, 2, 0]);
    expect(() => pick(false)).toThrow(TypeError);
    expect(() => or(0)).toThrow(TypeError);
    expect(() => nullish(null)).toThrow(TypeError);
    expect(last).toThrow(TypeError);
  });

  test("a parameter returned as it is", () => {
    const f = (value: string | number): number => value;
    expect(f(1)).toBe(1);
    expect(() => f("s")).toThrow(TypeError);
  });

  test("a binding with a type checks a result combined into it", () => {
    const text = () => "s";
    let total = 1;
    expect(() => { total += text(); }).toThrow(TypeError);
    expect(total).toBe(1);
  });

  test("a binding initialized from the call is not typed by the annotation", () => {
    const count = (): number => 1;
    let result = count();
    result = "s";
    expect(result).toBe("s");
  });

  test("a hot function stays checked", () => {
    const f = (value): number => value;
    let sum = 0;
    for (const _ of new Array(20000).fill(0)) sum = sum + f(1);
    expect(sum).toBe(20000);
    expect(() => f("s")).toThrow(TypeError);
    expect(f(2)).toBe(2);
  });
});
