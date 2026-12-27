/*---
description: In a JavaScript file a computed class member whose brackets hold a name alone or a conditional keeps its JavaScript meaning beside the index signatures types as comments erase
features: [types-as-comments, class, computed-property-names, pattern-matching]
---*/

// An index signature needs a `:` or a `?` after its parameter's name
// (TypeScript's isUnambiguouslyIndexSignature); a name alone in brackets, or
// one that an operator follows, is a computed name.

describe("a computed member that looks like an index signature", () => {
  test("a name alone, a conditional and a method", () => {
    const order = [];
    const k = "p";
    const a = true;
    const b = "q";
    const c = "r";
    const at = (key) => {
      order.push(key);
      return key;
    };
    class C {
      [k] = 1;
      [a ? at(b) : c];
      [at(c)]() {
        return 2;
      }
    }
    const o = new C();

    expect(order).toEqual(["q", "r"]);
    expect(Object.keys(o)).toEqual(["p", "q"]);
    expect(o.r()).toBe(2);
  });

  test("names that are not ASCII or are escaped", () => {
    const größe = "size";
    const k = "key";
    class C {
      [größe] = 1;
      [\u006B] = 2;
    }

    expect(Object.entries(new C())).toEqual([["size", 1], ["key", 2]]);
  });

  test("an async arrow function, whose `async` is no modifier there", () => {
    class C {
      [async x => x] = 1;
      static [async _ => 2]() {
        return 3;
      }
    }
    const keys = Object.keys(new C());
    const statics = Object.getOwnPropertyNames(C).filter((name) => name.includes("=>"));

    expect(keys.length).toBe(1);
    expect(keys[0].includes("=>")).toBe(true);
    expect(statics.length).toBe(1);
    expect(C[statics[0]]()).toBe(3);
  });

  test("a modifier word as an operand of is, as or satisfies", () => {
    const out = 1;
    const declare = "d";
    const readonly = "r";
    class C {
      [out is 1] = 1;
      [declare as string] = 2;
      [readonly satisfies string] = 3;
    }

    expect(Object.entries(new C())).toEqual([["true", 1], ["d", 2], ["r", 3]]);
  });

  test("beside an index signature, which is erased", () => {
    class C {
      [key: string]: number;
      x = 1;
    }

    expect(Object.keys(new C())).toEqual(["x"]);
  });
});
