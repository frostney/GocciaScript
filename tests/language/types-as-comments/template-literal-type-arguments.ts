/*---
description: Template literal types in call and new type arguments are erased; a substitution that is not a type keeps the comparison reading
features: [types-as-comments]
---*/

const identity = (value) => value;

class Box {
  value: number;

  constructor(value = 1) {
    this.value = value;
  }
}

describe("template literal type arguments", () => {
  test("on a call", () => {
    expect(identity<`t${string}`>(1)).toBe(1);
    expect(identity<`${string}-${number}`>(2)).toBe(2);
  });

  test("on a constructor, with and without arguments", () => {
    expect(new Box<`t${string}`>().value).toBe(1);
    expect(new Box<`id-${number}`>(5).value).toBe(5);
  });

  test("among other type arguments", () => {
    expect(identity<() => void, `t${string}`>(3)).toBe(3);
  });

  test("before a tagged template", () => {
    const tag = (strings) => strings.raw.join("|");

    expect(tag<`t${string}`>`a${1}b`).toBe("a|b");
  });

  test("with substitutions of every type a template literal type holds", () => {
    expect(identity<`a${`b${string}`}`>(1)).toBe(1);
    expect(identity<`${Uppercase<Lowercase<string>>}`>(2)).toBe(2);
    expect(identity<`${"x" | "y"}-${number}`>(3)).toBe(3);
    expect(identity<`${keyof { k: 1 }}`>(4)).toBe(4);
    expect(identity<`${{ k: "v" }["k"]}`>(5)).toBe(5);
    expect(identity<`${string extends string ? "a" : "b"}`>(6)).toBe(6);
    expect(identity<`${-1}`>(7)).toBe(7);
  });

  test("with function, array and tuple types as the arguments of a type in a substitution", () => {
    expect(identity<`${ReturnType<() => "a">}`>(1)).toBe(1);
    expect(identity<`${ReturnType<(x: string, ...rest: number[]) => "a">}`>(2)).toBe(2);
    expect(identity<`${[string, number][0]}`>(3)).toBe(3);
    expect(identity<`${[key: "x"][0]}`>(4)).toBe(4);
  });

  test("in nested type arguments with a trailing comma", () => {
    expect(identity<Array<`t${string}`,>>(7)).toBe(7);
  });

  test("in a union", () => {
    expect(identity<`a${string}` | "b">(5)).toBe(5);
  });

  test("inside function, tuple, readonly and object types in the list", () => {
    expect(identity<(x: `a${string}`) => void>(1)).toBe(1);
    expect(identity<[`a${string}`, number]>(2)).toBe(2);
    expect(identity<`${keyof { readonly a: 1 }}`>(3)).toBe(3);
    expect(identity<readonly `a${string}`[]>(4)).toBe(4);
  });

  test("with keyword member names, predicates and type parameter modifiers", () => {
    expect(identity<`${keyof { default: 1 }}`>(1)).toBe(1);
    // prettier-ignore
    expect(identity<`${keyof { a: 1
      b: 2 }}`>(2)).toBe(2);
    expect(identity<(x: string) => x is `prefix-${string}`>(3)).toBe(3);
    expect(identity< <const T extends `${string}`>() => T>(4)).toBe(4);
  });

  test("with import types, abstract constructors and contextual names", () => {
    expect(identity<`${typeof import("./types").default}`>(1)).toBe(1);
    expect(identity<abstract new (x: `${string}`) => object>(2)).toBe(2);
    expect(identity< <out>() => `${string}`>(3)).toBe(3);
    expect(identity<`${typeof from}`>(4)).toBe(4);
    expect(identity<`${keyof { readonly key: unique symbol }}`>(5)).toBe(5);
    expect(identity<(from: string) => `id-${string}`>(6)).toBe(6);
    expect(identity<[from: `id-${string}`]>(7)).toBe(7);
    expect(identity<(from: string) => from is `id-${string}`>(8)).toBe(8);
  });

  test("with a type query on this", () => {
    class Keyed {
      key = "k";

      read() {
        return identity<`${typeof this.key}`>(7);
      }
    }

    expect(new Keyed().read()).toBe(7);
  });

  test("as the constraint of a type parameter with a default", () => {
    expect(identity< <T extends `x${string}` = "x">() => T>(5)).toBe(5);
  });
});

describe("mapped types beside and around template literal types", () => {
  test("a template in the as clause, the key's type or the value's type", () => {
    expect(identity<{ [K in "a" as `x${K}`]: K }>(1)).toBe(1);
    expect(identity<{ [K in `x${string}`]: K }>(2)).toBe(2);
    expect(identity<{ [K in "a"]: `x${K}` }>(3)).toBe(3);
  });

  test("on a constructor, with and without an argument list", () => {
    expect(new Box<{ [K in "a" as `x${K}`]: K }>(5).value).toBe(5);
    expect((new Box<{ [K in "a" as `x${K}`]: K }>).value).toBe(1);
  });

  test("on a tagged template", () => {
    const tag = (strings) => strings.raw.join("|");

    expect(tag<{ [K in "a"]: `x${K}` }>`a${1}b`).toBe("a|b");
  });

  test("beside a template in another type argument", () => {
    expect(identity<{ [K in "a"]: K }, `x${string}`>(1)).toBe(1);
    expect(identity<`x${string}`, { [K in "a"]: K }>(2)).toBe(2);
  });

  test("with the readonly and ? modifiers, signed and unsigned", () => {
    expect(identity<{ readonly [K in "a"]?: `x${K}` }>(1)).toBe(1);
    expect(identity<{ +readonly [K in "a"]+?: `x${K}` }>(2)).toBe(2);
    expect(identity<{ -readonly [K in "a"]-?: `x${K}` }>(3)).toBe(3);
  });

  test("with a semicolon after the value type, and without a value type", () => {
    expect(identity<{ [K in "a"]: `x${K}`; }>(1)).toBe(1);
    // prettier-ignore
    expect(identity<{
      [K in "a" as `x${K}`]?
    }>(2)).toBe(2);
  });

  test("with a key named like a contextual keyword", () => {
    expect(identity<{ [as in "a" as `x${as}`]: as }>(1)).toBe(1);
  });

  test("nested in each other, in another type and in a substitution", () => {
    expect(identity<{ [K in "a"]: { [J in K as `x${J}`]: J } }>(1)).toBe(1);
    expect(identity<Array<{ [K in "a" as Uppercase<`x${K}`>]: K }>>(2)).toBe(2);
    expect(identity<{ [K in "a" as "b" | `x${K}`]: K }["b"]>(3)).toBe(3);
    expect(identity<`${keyof { [K in "a"]: 1 }}`>(4)).toBe(4);
  });

  test("after a comparison chain that fails at an expression", () => {
    const a = 1;
    const b = 2;
    const results = [
      a < `${a + b}` < b < a < b < a < b < a < b < a < b < a < b < a < b < a < b < a < b < a,
      identity<{ [K in "a" as `x${K}`]: K }>(6),
    ];

    expect(results).toEqual([false, 6]);
  });

  test("an object with a member named readonly is still read", () => {
    expect(identity<{ readonly: `x${string}` }>(1)).toBe(1);
  });
});

describe("comparisons with templates and calls", () => {
  const a = 1;
  const b = 2;
  const c = 0;
  const two = () => 2;

  test("an expression substitution keeps the comparison reading", () => {
    // prettier-ignore
    expect(a < `x${1 + 2}` > (c)).toBe(false);
    // prettier-ignore
    expect(a < `${two()}` > (c)).toBe(true);
    // prettier-ignore
    expect(a < `${a, b}` > (c)).toBe(true);
    // prettier-ignore
    expect(a < `${a ? b : c}` > (c)).toBe(true);
    // prettier-ignore
    expect(a < `${new Box()}` > (c)).toBe(false);
    // prettier-ignore
    expect(a < `${Math.max(1, 2)}` > (c)).toBe(true);
    // prettier-ignore
    expect(a < `${/x/.source}` > (c)).toBe(false);
  });

  test("an object type whose computed key holds in is a call's type argument", () => {
    const box = new Box();

    // TypeScript's parser reads the key as an expression, so the list holds a
    // type and the call takes it (#3598).
    // prettier-ignore
    expect(identity < { [(c in box) + "k"]: `${b}` } > (c)).toBe(c);
  });

  test("an expression where a mapped type has its value type keeps the comparison reading", () => {
    const box = new Box();

    // prettier-ignore
    expect(a < { [b in box]: `${two()}` } > (c)).toBe(false);
    // prettier-ignore
    expect(typeof (new Box < { [b in box]: `${two()}` } > (c))).toBe("boolean");
  });

  test("another member after what looks like a mapped type keeps the comparison reading", () => {
    const box = new Box();

    // prettier-ignore
    expect(a < { [b in box]: `${b}`, k: 1 } > (c)).toBe(false);
  });

  test("a tagged template in a substitution keeps the comparison reading", () => {
    const tag = (strings) => strings.raw.join("");

    // prettier-ignore
    expect(a < `${tag`x`}` > (c)).toBe(false);
  });

  test("a template without substitutions is a type", () => {
    const read = { read: () => "ready" };

    expect(identity<`plain`>(9)).toBe(9);
    expect(identity<{ read(): `ready` }>(read)).toBe(read);
  });

  test("an operator after a template keeps the comparison reading", () => {
    // TypeScript cannot read `+` after a type, so the span is not type arguments.
    // prettier-ignore
    expect(a < [`${b}` + 1] > (c)).toBe(true);
    // prettier-ignore
    expect(typeof (new Box < `${b}` + 1 > (c))).toBe("boolean");
  });

  test("a template inside brackets or after a tag keeps the comparison reading", () => {
    const tag = () => 7;

    // prettier-ignore
    expect(a < [0 + `${b}`] > (c)).toBe(true);
    // prettier-ignore
    expect(typeof (new Box < tag`${b}` > (c))).toBe("boolean");
  });

  test("a conditional or an index after a template keeps the comparison reading", () => {
    const zero = 0;

    // prettier-ignore
    expect(zero < `${b}` ? 7 : 1 > (c)).toBe(7);
    // prettier-ignore
    expect(typeof (a < `${b}`[0 + 1] > (c))).toBe("boolean");
  });

  test("an expression elsewhere in the list keeps the comparison reading", () => {
    const zero = 0;

    // prettier-ignore
    expect(zero < b ? 7 : `${b}` > (c)).toBe(7);
    // prettier-ignore
    expect(typeof (new Box < 1 + `${b}` > (c))).toBe("boolean");
  });

  test("a tag named infer keeps the comparison reading", () => {
    const infer = () => 9;

    // prettier-ignore
    expect(typeof (a < `${infer`2`}` > (c))).toBe("boolean");
  });

  test("a tag that is a member named with a keyword keeps the comparison reading", () => {
    const obj = { default: () => 5 };

    // prettier-ignore
    expect(typeof (a < obj.default`${b}` > (c))).toBe("boolean");
  });

  test("a tag that is a member named like a type keyword keeps the comparison reading", () => {
    const obj = { keyof: () => 5 };

    // prettier-ignore
    expect(typeof (a < obj.keyof`${b}` > (c))).toBe("boolean");
    // prettier-ignore
    expect(typeof (new Box < obj.keyof`${b}` > (c))).toBe("boolean");
  });

  test("a line break or a primitive type before '<' keeps the comparison reading", () => {
    const text = () => "s";
    const x = 1;
    const y = 2;
    const string = 3;

    // prettier-ignore
    expect((text() < `${b}`, x
      < y >> (0))).toBe(true);
    // prettier-ignore
    expect((text() < `${b}`, string < y >> (0))).toBe(false);
  });

  test("a line break before an index keeps the comparison reading", () => {
    // prettier-ignore
    expect(typeof (a < `${b
[0]}` > (c))).toBe("boolean");
  });

  test("type arguments before a template inside new belong to the tag", () => {
    const tag = (strings: TemplateStringsArray) => class {
      label = strings[0];
    };

    // prettier-ignore
    expect(new tag<`id-${string}`>`ok`().label).toBe("ok");
    // prettier-ignore
    expect(new (tag)<`id-${string}`>`ok`().label).toBe("ok");
  });

  test("a call between the angle brackets keeps the comparison reading", () => {
    // prettier-ignore
    expect(a < two() > (c)).toBe(true);
  });

  test("type arguments inside a substitution of a failed probe", () => {
    const z = "0";

    // prettier-ignore
    expect(a < `${identity<`t${string}`>(1)}${z}${z}${z}${z}${z}${z}${z}${z}${z}${z}${z}${z}` > b).toBe(false);
  });

  test("type arguments after a long comparison chain ending in templates", () => {
    const chainThenCall = a < b < a < b < a < b < a < b < a < b < a < b < a < b < a < `${identity<`t${string}`>(2)}` < identity<`u${number}`>(3);

    expect(chainThenCall).toBe(true);
  });

  test("type arguments after a chain that fails at an expression template", () => {
    const results = [
      a < `${a + b}` < b < a < b < a < b < a < b < a < b < a < b < a < `${identity<`v${string}`>(4)}${identity<`w${string}`>(5)}`,
      identity<`x${string}`>(6),
    ];

    expect(results).toEqual([true, 6]);
  });
});
