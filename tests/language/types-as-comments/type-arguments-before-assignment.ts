/*---
description: A '>' closes a type argument list when '=', '=>' or another closing '>' follows it without a space, and '>=', '>>=' and '>>>=' stay operators in expressions
features: [types-as-comments]
---*/

describe("a type argument list directly before '=' or '=>'", () => {
  test("a const annotation", () => {
    const xs:Array<number>=[1, 2];

    expect(xs).toEqual([1, 2]);
  });

  test("a let annotation", () => {
    let counts:Record<string,number>={};
    counts.a = 1;

    expect(counts.a).toBe(1);
  });

  test("a space after the '=' only", () => {
    const spaced:Array<number>= [3];

    expect(spaced[0]).toBe(3);
  });

  test("several declarators in one declaration", () => {
    let first:Array<number>=[4], second:Array<string>=["x"];

    expect(first[0]).toBe(4);
    expect(second[0]).toBe("x");
  });

  test("nested lists close before the '='", () => {
    const byName:Map<string,Array<number>>=new Map();
    byName.set("a", [1]);
    const deep:Array<Array<Array<number>>>=[[[7]]];

    expect(byName.get("a")).toEqual([1]);
    expect(deep[0][0][0]).toBe(7);
  });

  test("an arrow function's parameter default", () => {
    const head = (xs:Array<number>=[5]):number=>xs[0];

    expect(head()).toBe(5);
  });

  test("a destructured parameter's default", () => {
    const pick = ({ a }:Record<string,number>={ a: 7 }) => a;

    expect(pick()).toBe(7);
  });

  test("a class method's parameter default", () => {
    class Holder {
      head(xs:Array<number>=[4]) {
        return xs[0];
      }
    }

    expect(new Holder().head()).toBe(4);
  });

  test("an object method's parameter default", () => {
    const obj = {
      head(xs:Array<number>=[6]):number {
        return xs[0];
      },
    };

    expect(obj.head()).toBe(6);
  });

  test("an arrow function's return type", () => {
    const wrap = (a:number):Array<number>=>[a];

    expect(wrap(3)).toEqual([3]);
  });

  test("a nested list as an arrow function's return type", () => {
    const nested = (a:number):Array<Array<number>>=>[[a]];

    expect(nested(3)).toEqual([[3]]);
  });

  test("an async arrow function's return type", async () => {
    const later = async (a:number):Promise<number>=>a;

    expect(await later(2)).toBe(2);
  });

  test("an instance field", () => {
    class Box {
      items:Array<number>=[1];
    }

    expect(new Box().items).toEqual([1]);
  });

  test("a static field", () => {
    class Box {
      static tags:Set<string>=new Set(["t"]);
    }

    expect(Box.tags.has("t")).toBe(true);
  });

  test("a type alias's type parameter list", () => {
    type Pair<T>=[T, T];
    const pair:Pair<number>=[1, 2];

    expect(pair[0] + pair[1]).toBe(3);
  });

  test("a type parameter's default", () => {
    const same = <T extends Array<number>=Array<number>>(value:T) => value;

    expect(same([2])[0]).toBe(2);
  });

  test("a function type inside the list", () => {
    const steps:Array<(a:number)=>number>=[(a) => a + 1];

    expect(steps[0](1)).toBe(2);
  });

  test("a regular expression after the '='", () => {
    const patterns:Array<RegExp>=[/a>=b/];

    expect(patterns[0].test("a>=b")).toBe(true);
  });

  test("a division after the '='", () => {
    const halves:Array<number>=[4/2];

    expect(halves[0]).toBe(2);
  });
});

describe("'>=', '>>=' and '>>>=' in expressions", () => {
  test("a comparison chain without spaces", () => {
    const a = 1;
    const b = 2;
    const c = 1;

    expect(a<b>=c).toBe(true);
    expect(b<a>=c).toBe(false);
    expect((a<b>=(c))).toBe(true);
  });

  test("the alternate of a conditional after a parenthesised consequent", () => {
    // `(a) : b<c>=a` reads as an arrow's parameter list and return type until
    // no '=>' follows.
    const a = 1;
    const b = 2;
    const c = 3;
    const pick = (flag: boolean) => flag ? (a) : b<c>=a;
    const miss = (flag: boolean) => flag ? (a) : c<b>=a;

    expect(pick(true)).toBe(1);
    expect(pick(false)).toBe(true);
    expect(miss(false)).toBe(false);
  });

  test("a '>>=' after comparisons in a parenthesised alternate", () => {
    const a = 1;
    const b = 2;
    let n = 16;
    const signed = (flag: boolean) => flag ? (a) : (a < b < 3, n>>=1);

    expect(signed(false)).toBe(8);
    expect(n).toBe(8);
  });

  test("a '>>>=' after comparisons in a parenthesised alternate", () => {
    const a = 1;
    const b = 2;
    let u = -16;
    const unsigned = (flag: boolean) => flag ? (a) : (a < a < b < 3, u>>>=28);

    expect(unsigned(false)).toBe(15);
    expect(u).toBe(15);
  });

  test("a comparison chain as a call argument", () => {
    const a = 1;
    const b = 2;
    const c = 1;
    const same = (value: boolean) => value;

    expect(same(a<b>=c)).toBe(true);
  });
});
