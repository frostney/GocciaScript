/*---
description: Computed property keys and parameter or destructuring defaults inside type syntax are read as expressions rather than types
features: [types-as-comments, arrow-function]
---*/

describe("computed keys and defaults inside function and object types", () => {
  const a = 4;
  const b = 2;
  const c = 1;
  const d = 0;
  const combine = (x: any, y: any) => 1;
  const identity = <T>(x: T) => x;
  const pickFirst = <T, U>(x: T, _y: U) => x;

  describe("arrow return types with computed keys", () => {
    test("less-than in computed key of arrow return type", () => {
      const f = (): ({ [a < b]: z }) => number => 5;

      expect(f()).toBe(5);
    });

    test("greater-than in computed key of arrow return type", () => {
      const f = (): ({ [a > b]: z }) => number => 5;

      expect(f()).toBe(5);
    });

    test("right shift in computed key of arrow return type", () => {
      const f = (): ({ [a >> b]: z }) => number => 5;

      expect(f()).toBe(5);
    });

    test("unsigned right shift in computed key of arrow return type", () => {
      const f = (): ({ [a >>> b]: z }) => number => 5;

      expect(f()).toBe(5);
    });

    test("left shift in computed key of arrow return type", () => {
      const f = (): ({ [a << b]: z }) => number => 5;

      expect(f()).toBe(5);
    });

    test("left-shift assignment in computed key of arrow return type", () => {
      let local = 4;
      const f = (): ({ [local <<= b]: z }) => number => 5;

      expect(f()).toBe(5);
    });

    test("right-shift assignment in computed key of arrow return type", () => {
      let local = 4;
      const f = (): ({ [local >>= b]: z }) => number => 5;

      expect(f()).toBe(5);
    });

    test("division in computed key of arrow return type", () => {
      const f = (): ({ [a / b]: z }) => number => 5;

      expect(f()).toBe(5);
    });

    test("division assignment in computed key of arrow return type", () => {
      let local = 4;
      const f = (): ({ [local /= b]: z }) => number => 5;

      expect(f()).toBe(5);
    });

    test("division in typed computed key referenced by a later parameter type", () => {
      const f = (): (
        { [a / b]: z }: Record<number, string>,
        y: typeof z
      ) => number => () => 5;

      expect(f()({}, "")).toBe(5);
    });

    test("ternary with division in computed key of arrow return type", () => {
      const f = (): ({ [a > b ? a / b : b / c]: z }) => number => 5;

      expect(f()).toBe(5);
    });
  });

  describe("arrow return types with parameter defaults", () => {
    test("less-than in parameter default of arrow return type", () => {
      const f = (): (x = a < b) => number => 5;

      expect(f()).toBe(5);
    });

    test("greater-than in parameter default of arrow return type", () => {
      const f = (): (x = a > b) => number => 5;

      expect(f()).toBe(5);
    });

    test("division in parameter default of arrow return type", () => {
      const f = (): (x = a / b) => number => 5;

      expect(f()).toBe(5);
    });

    test("right shift in parameter default of arrow return type", () => {
      const f = (): (x = a >> b) => number => 5;

      expect(f()).toBe(5);
    });

    test("left shift in parameter default of arrow return type", () => {
      const f = (): (x = a << b) => number => 5;

      expect(f()).toBe(5);
    });

    test("less-than in array destructuring default of arrow return type", () => {
      const f = (): ([y = a < b]) => number => 5;

      expect(f()).toBe(5);
    });

    test("less-than in annotated parameter default of arrow return type", () => {
      const f = (): (x: number = a < b) => number => 5;

      expect(f()).toBe(5);
    });

    test("paired less-than and greater-than across two defaults in arrow return type", () => {
      const f = (): (x = a < b, y = c > a) => number => 5;

      expect(f()).toBe(5);
    });

    test("parenthesized less-than in parameter default of arrow return type", () => {
      const f = (): (x = (a < b)) => number => 5;

      expect(f()).toBe(5);
    });

    test("function call in parameter default of arrow return type", () => {
      const f = (): (x = Object(1)) => number => 5;

      expect(f()).toBe(5);
    });

    test("parameter type annotation beside a default holding less-than", () => {
      const f = (): (x: Array<number>, y = a < b) => void => 5 as any;

      expect(f()).toBe(5);
    });

    test("ternary with division in parameter default of arrow return type", () => {
      const f = (): (x = a > b ? a / b : b / c) => number => 5;

      expect(f()).toBe(5);
    });

    test("nested function type with less-than in computed key inside parameter type", () => {
      const f = (): (h: ({ [a < b]: z }) => number, y: number) => number => 5;

      expect(f()).toBe(5);
    });

    test("nested function type with less-than in default inside parameter type", () => {
      const f = (): (h: (x = a < b) => number, y: number) => number => 5;

      expect(f()).toBe(5);
    });
  });

  describe("parameter, variable, class member, and assertion annotations", () => {
    test("less-than in computed key of arrow parameter type", () => {
      const f = (h: ({ [a < b]: z }) => number) => 5;

      expect(f((() => 0) as any)).toBe(5);
    });

    test("division in default of arrow parameter type", () => {
      const f = (h: (x = a / b) => number) => 5;

      expect(f((() => 0) as any)).toBe(5);
    });

    test("division in typed computed key of arrow parameter type", () => {
      const f = (
        h: ({ [a / b]: z }: Record<number, string>, y: typeof z) => number
      ) => 5;

      expect(f((() => 0) as any)).toBe(5);
    });

    test("left shift in computed key of variable annotation", () => {
      let h: ({ [a << b]: z }) => number;

      expect(h).toBeUndefined();
    });

    test("left shift in computed key of method parameter", () => {
      class Holder {
        run(h: ({ [a << b]: z }) => number) {
          return 5;
        }
      }

      expect(new Holder().run((() => 0) as any)).toBe(5);
    });

    test("less-than in computed key of class field annotation", () => {
      class Box {
        field: ({ [a < b]: z }) => number;
        value = 7;
      }

      expect(new Box().value).toBe(7);
    });

    test("division in default of constructor parameter annotation", () => {
      class Box {
        value: number;

        constructor(h: (x = a / b) => number) {
          this.value = 7;
        }
      }

      expect(new Box((() => 0) as any).value).toBe(7);
    });

    test("left shift in computed key of getter return type annotation", () => {
      class Box {
        value = 7;

        get current(): ({ [a << b]: z }) => number {
          return this.value as any;
        }
      }

      expect(new Box().current).toBe(7);
    });

    test("greater-than in default of setter parameter annotation", () => {
      class Box {
        value = 0;

        set current(v: (x = a > b) => number) {
          this.value = v as any;
        }
      }

      const box = new Box();
      box.current = 7 as any;
      expect(box.value).toBe(7);
    });

    test("less-than in object type computed property key", () => {
      let value: { [a < b]: number };

      expect(value).toBeUndefined();
    });

    test("left shift in object type computed property key", () => {
      let value: { [a << b]: number };

      expect(value).toBeUndefined();
    });

    test("division in object type computed property key", () => {
      let value: { [a / b]: number };

      expect(value).toBeUndefined();
    });

    test("left shift in computed property key on a new line of an object type", () => {
      let shape: {
        name: string
        [a << b]: number
      };

      expect(shape).toBeUndefined();
    });

    test("division in computed property key on a new line of an object type", () => {
      let shape: {
        name: string
        [a / b]: number
      };

      expect(shape).toBeUndefined();
    });

    test("as assertion with less-than in parameter default", () => {
      const value = (5 as any) as (x = a < b) => number;

      expect(value).toBe(5);
    });

    test("as assertion with less-than in function-type computed key", () => {
      const value = (6 as any) as ({ [a < b]: z }) => number;

      expect(value).toBe(6);
    });

    test("as assertion with left shift in object-type computed key", () => {
      const value = (7 as any) as { [a << b]: number };

      expect(value).toBe(7);
    });

    test("satisfies assertion with less-than in parameter default", () => {
      const value = (8 as any) satisfies (x = a < b) => number;

      expect(value).toBe(8);
    });

    test("nested function type with greater-than default inside parameter type", () => {
      const fromParam = (): (h: (x = a > b, y = 1) => number) => number => 5;

      expect(fromParam()).toBe(5);
    });

    test("nested function type with less-than computed key inside return type", () => {
      const fromReturn = (): (h: number) => ({ [a < b]: z }) => number => 6;

      expect(fromReturn()).toBe(6);
    });

    test("conditional type extends clause holding less-than in computed key", () => {
      let picked: number extends ({ [a < b]: z }) => number ? string : number;

      expect(picked).toBeUndefined();
    });

    test("conditional type true branch holding division in parameter default", () => {
      let picked: number extends string ? (x = a / b) => number : number;

      expect(picked).toBeUndefined();
    });

    test("conditional type false branch holding left shift in computed key", () => {
      let picked: number extends string ? number : { [a << b]: number };

      expect(picked).toBeUndefined();
    });
  });

  describe("type parameters, interfaces, ambient classes, and member boundaries", () => {
    test("less-than in computed key of interface type parameter keeps following statement", () => {
      let ran = "before";
      interface Box<T = ({ [a < b]: z }) => number> {
        v: T;
      }
      ran = "after";

      expect(ran).toBe("after");
    });

    test("less-than in default of interface type parameter keeps following statement", () => {
      let ran = "before";
      interface Box<T = (x = a < b) => number> {
        v: T;
      }
      ran = "after";

      expect(ran).toBe("after");
    });

    test("division in computed key of interface type parameter keeps following statement", () => {
      let ran = "before";
      interface Box<T = ({ [a / b]: z }) => number> {
        v: T;
      }
      ran = "after";

      expect(ran).toBe("after");
    });

    test("division in multi-line computed key of interface type parameter keeps following statement", () => {
      let ran = "before";
      interface Box<T = {
        m: string
        [a / b]: number
      }> {
        v: T;
      }
      ran = "after";

      expect(ran).toBe("after");
    });

    test("less-than in computed key of declare class type parameter keeps following statement", () => {
      let ran = "before";
      declare class Box<T = ({ [a < b]: z }) => number> {
        v: T;
      }
      ran = "after";

      expect(ran).toBe("after");
    });

    test("division in computed key of declare class type parameter keeps following statement", () => {
      let ran = "before";
      declare class Box<T = ({ [a / b]: z }) => number> {
        v: T;
      }
      ran = "after";

      expect(ran).toBe("after");
    });

    test("division in multi-line computed key of declare class type parameter keeps following statement", () => {
      let ran = "before";
      declare class Box<T = {
        m: string
        [a / b]: number
      }> {
        v: T;
      }
      ran = "after";

      expect(ran).toBe("after");
    });

    test("greater-than before object return type in declare class type parameter", () => {
      let ran = "before";
      declare class Box<T = (x = a > b) => { k: number }> {
        v: T;
      }
      ran = "after";

      expect(ran).toBe("after");
    });

    test("less-than in class type parameter default", () => {
      class Box<T = ({ [a < b]: z }) => number> {
        v = 5;
      }

      expect(new Box().v).toBe(5);
    });

    test("greater-than in class type parameter constraint", () => {
      class Box<T extends ({ [a > b]: z }) => number> {
        v = 5;
      }

      expect(new Box().v).toBe(5);
    });

    test("right shift in class type parameter default", () => {
      class Box<T = ({ [a >> b]: z }) => number> {
        v = 5;
      }

      expect(new Box().v).toBe(5);
    });

    test("division in class type parameter default", () => {
      class Box<T = ({ [a / b]: z }) => number> {
        v = 5;
      }

      expect(new Box().v).toBe(5);
    });

    test("division in multi-line computed key of class type parameter default", () => {
      class Box<T = {
        m: string
        [a / b]: number
      }> {
        v = 5;
      }

      expect(new Box().v).toBe(5);
    });

    test("less-than in generic arrow type parameter default", () => {
      const f = <T = ({ [a < b]: z }) => number>(q: T) => 5;

      expect(f(1 as any)).toBe(5);
    });

    test("division in generic arrow type parameter constraint", () => {
      const f = <T extends ({ [a / b]: z }) => number>(q: T) => 5;

      expect(f(1 as any)).toBe(5);
    });

    test("less-than in method type parameter default", () => {
      class Box {
        run<T = ({ [a < b]: z }) => number>(q: T) {
          return 5;
        }
      }

      expect(new Box().run(1 as any)).toBe(5);
    });

    test("division in interface member computed key keeps following statement", () => {
      let ran = "before";
      interface Shape {
        [a / b]: number;
      }
      ran = "after";

      expect(ran).toBe("after");
    });

    test("division in interface method parameter default keeps following statement", () => {
      let ran = "before";
      interface Shape {
        m(x: ({ [a / b]: z }) => number, y = a / b): void;
      }
      ran = "after";

      expect(ran).toBe("after");
    });
  });

  describe("types and literals inside computed keys and defaults", () => {
    test("arrow function with type annotations and multi-argument return type in default", () => {
      const f = (): (
        y = (q: Array<number>): Record<string, number> => ({})
      ) => void => 5 as any;

      expect(f()).toBe(5);
    });

    test("arrow function with type annotations and less-than in computed key", () => {
      const f = (): ({
        [(q: Array<number>): Array<number> => (q < (b as any) ? q : q)]: z
      }) => number => 5;

      expect(f()).toBe(5);
    });

    test("as assertion with multi-argument generic type in default", () => {
      const f = (): (y = a as Record<string, number>) => void => 5 as any;

      expect(f()).toBe(5);
    });

    test("as assertion with conditional type in default", () => {
      const f = (): (
        y = a as number extends string ? Record<string, number> : number
      ) => void => 5 as any;

      expect(f()).toBe(5);
    });

    test("satisfies assertion with multi-argument generic type in default", () => {
      const f = (): (y = a satisfies Record<string, number>) => void => 5 as any;

      expect(f()).toBe(5);
    });

    test("async generic arrow function with type defaults in parameter default", () => {
      const f = (): (y = async <T = number, U = string>(v: T, _w: U) => v) => void => 5 as any;

      expect(f()).toBe(5);
    });

    test("generic call inside parameter default", () => {
      const f = (): (y = identity<number>(a)) => number => 6;

      expect(f()).toBe(6);
    });

    test("multi-argument generic constructor call in arrow return type default", () => {
      const f = (): (y = new Map<string, number>()) => void => () => {};

      expect(typeof f()).toBe("function");
    });

    test("multi-argument generic call in arrow return type default", () => {
      const f = (): (y = pickFirst<string, number>("x", 1)) => void => () => {};

      expect(typeof f()).toBe("function");
    });

    test("division after multi-argument generic constructor call in default", () => {
      let f: (y = (new Map<string, number>() as any) / 2) => void = () => {};

      expect(typeof f).toBe("function");
    });
  });

  describe("interactions with operator-named types, modifiers, non-null assertions, and template type parameters", () => {
    const is = 1;
    const holder: { n?: number } = { n: 4 };

    test("computed key with division on the line after a member typed as typeof is", () => {
      let value: {
        m: typeof is
        [a / b]: number
      } = { m: 1, 2: 7 } as any;

      expect(value.m).toBe(1);
    });

    test("computed key with division on the line after an asserts predicate spanning lines", () => {
      let value: {
        m(v: unknown): asserts v
          is string
        [a / b]: number
      } = { m: () => {}, 2: 7 } as any;

      expect(typeof value.m).toBe("function");
    });

    test("computed key with division in an interface type parameter after a member typed as typeof is", () => {
      let ran = "before";
      interface Box<T = {
        m: typeof is
        [a / b]: number
      }> {
        v: T;
      }
      ran = "after";

      expect(ran).toBe("after");
    });

    test("computed key with left shift on a method signature carrying an out type parameter modifier", () => {
      let value: { [a << b]<out T>(): T } = { 16: () => 9 } as any;

      expect(value[16]()).toBe(9);
    });

    test("non-null assertion before division inside a computed key in an arrow return type", () => {
      const f = (): ({ [holder.n! / 2]: z }) => number => (() => 5) as any;

      expect(f()({ 2: 0 })).toBe(5);
    });

    test("non-null assertion before division inside a parameter default in an arrow return type", () => {
      const f = (): (x = holder.n! / 2) => number => (() => 5) as any;

      expect(f()(0)).toBe(5);
    });

    test("non-null assertion before division inside an interface type parameter", () => {
      let ran = "before";
      interface Box<T = ({ [holder.n! / 2]: z }) => number> {
        v: T;
      }
      ran = "after";

      expect(ran).toBe("after");
    });

    test("non-null assertion before division inside an interface body", () => {
      let ran = "before";
      interface Box {
        m(x = holder.n! / 2): void;
      }
      ran = "after";

      expect(ran).toBe("after");
    });

    test("template literal type with substitution in a generic arrow type parameter constraint", () => {
      const tag = <T extends `a${string}b`>(v: T) => v;

      expect(tag("ab")).toBe("ab");
    });

    test("template literal type with substitution in a generic arrow type parameter default", () => {
      const tag = <T = `id-${number}`>(v: T) => v;

      expect(tag("id-7")).toBe("id-7");
    });

    test("template literal type with substitution in a class type parameter constraint", () => {
      class Box<T extends `id-${number}`> {
        v: T;
        constructor(v: T) {
          this.v = v;
        }
      }

      expect(new Box("id-3").v).toBe("id-3");
    });

    test("template literal type with substitution in a class type parameter default", () => {
      class Box<T = `id-${number}`> {
        v: T;
        constructor(v: T) {
          this.v = v;
        }
      }

      expect(new Box("id-3").v).toBe("id-3");
    });
  });

  describe("guards for existing forms and neighbouring type syntax", () => {
    test("less-than-or-equal in computed key of arrow return type keeps running", () => {
      const f = (): ({ [a <= b]: z }) => number => 1;

      expect(f()).toBe(1);
    });

    test("greater-than-or-equal in computed key of arrow return type keeps running", () => {
      const f = (): ({ [a >= b]: z }) => number => 2;

      expect(f()).toBe(2);
    });

    test("chained division in computed key of arrow return type keeps running", () => {
      const f = (): ({ [a / b / c]: z }) => number => 3;

      expect(f()).toBe(3);
    });

    test("regular expression literal in computed key of arrow return type keeps running", () => {
      const f = (): ({ [/x/.source]: z }) => number => 4;

      expect(f()).toBe(4);
    });

    test("regular expression holding less-than in computed key keeps running", () => {
      const f = (): ({ [/</.source]: z }) => number => 5;

      expect(f()).toBe(5);
    });

    test("string literal holding greater-than in parameter default keeps running", () => {
      const f = (): (w = "a>b") => number => 5;

      expect(f()).toBe(5);
    });

    test("template literal holding division inside parameter default keeps running", () => {
      const f = (): (y = `a<b${a / b}`) => number => 5;

      expect(f()).toBe(5);
    });

    test("satisfies assertion with division in parameter default keeps running", () => {
      const value = (8 as any) satisfies (x = a / b) => number;

      expect(value).toBe(8);
    });

    test("as assertion with multi-argument generic type in computed key keeps running", () => {
      const f = (): ({ [a as Record<string, number>]: z }) => void => 6 as any;

      expect(f()).toBe(6);
    });

    test("generic call inside computed key keeps running", () => {
      const f = (): ({ [identity<number>(a)]: z }) => number => 5;

      expect(f()).toBe(5);
    });

    test("type alias with less-than in parameter default keeps running", () => {
      type FromDefault = (x = a < b) => number;
      const fromDefault: FromDefault = () => 5;

      expect(fromDefault()).toBe(5);
    });

    test("type alias with less-than in computed key keeps running", () => {
      type FromKey = ({ [a < b]: z }) => number;
      const fromKey: FromKey = () => 6;

      expect(fromKey({} as any)).toBe(6);
    });

    test("type alias with division in computed key keeps running", () => {
      let ran = "before";
      type First = ({ [a / b]: z }) => number;
      ran = "after";

      expect(ran).toBe("after");
    });

    test("type alias with division in parameter default keeps running", () => {
      let ran = "before";
      type Second = (x = a / b) => number;
      ran = "after";

      expect(ran).toBe("after");
    });

    test("variable annotation with right shift in computed key keeps running", () => {
      let shifted: ({ [a >> b]: z }) => number;

      expect(shifted).toBeUndefined();
    });

    test("real arrow function parameter default with less-than keeps running", () => {
      const realDefault = (x = a < b) => (x ? 1 : 5);

      expect(realDefault()).toBe(5);
    });

    test("interface method with less-than in computed key keeps running", () => {
      let ran = "before";
      interface Service {
        m(x: ({ [a < b]: z }) => number): void;
      }
      ran = "after";

      expect(ran).toBe("after");
    });

    test("generic type alias with less-than in computed key keeps running", () => {
      let ran = "before";
      type Alias<T = ({ [a < b]: z }) => number> = T;
      ran = "after";

      expect(ran).toBe("after");
    });

    test("left shift in class type parameter default keeps running", () => {
      class Box<T = ({ [a << b]: z }) => number> {
        v = 5;
      }

      expect(new Box().v).toBe(5);
    });

    test("left shift in interface type parameter default keeps following statement", () => {
      let ran = "before";
      interface Box<T = ({ [a << b]: z }) => number> {
        v: T;
      }
      ran = "after";

      expect(ran).toBe("after");
    });

    test("left shift in declare class type parameter default keeps following statement", () => {
      let ran = "before";
      declare class Box<T = ({ [a << b]: z }) => number> {
        v: T;
      }
      ran = "after";

      expect(ran).toBe("after");
    });

    test("left shift inside call key in class type parameter default keeps running", () => {
      class Box<T = ({ [combine(a << b, c)]: z }) => number> {
        v = 5;
      }

      expect(new Box().v).toBe(5);
    });

    test("left shift inside call key in interface type parameter default keeps following statement", () => {
      let ran = "before";
      interface Box<T = ({ [combine(a << b, c)]: z }) => number> {
        v: T;
      }
      ran = "after";

      expect(ran).toBe("after");
    });

    test("left shift inside call key in declare class type parameter default keeps following statement", () => {
      let ran = "before";
      declare class Box<T = ({ [combine(a << b, c)]: z }) => number> {
        v: T;
      }
      ran = "after";

      expect(ran).toBe("after");
    });

    test("mixed relational and left shift key in class type parameter default keeps running", () => {
      class Box<T = ({ [a < b << c > (d)]: z }) => number> {
        v = 5;
      }

      expect(new Box().v).toBe(5);
    });

    test("mixed relational and left shift key in interface type parameter default keeps following statement", () => {
      let ran = "before";
      interface Box<T = ({ [a < b << c > (d)]: z }) => number> {
        v: T;
      }
      ran = "after";

      expect(ran).toBe("after");
    });

    test("mixed relational and left shift key in declare class type parameter default keeps following statement", () => {
      let ran = "before";
      declare class Box<T = ({ [a < b << c > (d)]: z }) => number> {
        v: T;
      }
      ran = "after";

      expect(ran).toBe("after");
    });

    test("index signature stays type syntax", () => {
      let value: { [k: string]: number } = { a: 2 };

      expect(value.a).toBe(2);
    });

    test("mapped type with indexed access stays type syntax", () => {
      let value: { [K in Extract<keyof { a: number }, string>]: { a: number }[Extract<K, string>] } = { a: 3 };

      expect(value.a).toBe(3);
    });

    test("tuple and array suffix with type parameter default stay type syntax", () => {
      const pick = <T = Array<number>>(sample: [T, string[]]): number => sample[0][1];

      expect(pick([[1, 2], ["ok"]])).toBe(2);
    });
  });

  describe("conditional expressions with return-typed arrows inside keys and defaults", () => {
    test("return-typed arrow in first branch of conditional inside computed property key", () => {
      let value: { [a ? (y: number): number => y : c]: number } = { 1: 7 };

      expect(value[1]).toBe(7);
    });

    test("parameterless void return-typed arrow in first branch of conditional inside parameter default", () => {
      const f = (h: (x = a ? (): void => 1 : c) => number) => 9;

      expect(f(() => 0)).toBe(9);
    });

    test("generic return-typed arrow in first branch of conditional inside parameter default", () => {
      const f = (): (x = a ? <T>(y: T): T => y : c) => number => 11;

      expect(f()).toBe(11);
    });

    test("async return-typed arrow with multi-argument generic return type in first branch of conditional", () => {
      let value: (x = a ? async (y: number): Map<string, number> => y : c) => number = () => 12;

      expect(value()).toBe(12);
    });

    test("return-typed arrow with closing angle directly before fat arrow in first branch of conditional", () => {
      let value: (x = a ? (y: number): Array<number>=> y : c) => number = () => 13;

      expect(value()).toBe(13);
    });

    test("return-typed arrow in nested conditional two levels deep inside computed key", () => {
      let value: { [a ? b ? (y: number): number => y : c : d]: number } = { 1: 14 };

      expect(value[1]).toBe(14);
    });

    test("return-typed arrow in first branch of conditional inside as assertion", () => {
      const value = ({ 1: 15 } as { [a ? (y: number): number => y : c]: number })[1];

      expect(value).toBe(15);
    });

    test("return-typed arrow in first branch of conditional inside satisfies assertion", () => {
      const value = ({ 1: 16 } satisfies { [a ? (y: number): number => y : c]: number })[1];

      expect(value).toBe(16);
    });

    test("return-typed arrow in first branch of conditional inside generic arrow type parameter", () => {
      const pick = <T = (x = a ? (y: number): number => y : c) => void>(v: T) => v;

      expect(pick(17)).toBe(17);
    });

    test("return-typed arrow in last branch of conditional inside computed key", () => {
      let value: { [a ? c : (y: number): number => y]: number } = { 1: 18 };

      expect(value[1]).toBe(18);
    });

    test("parenthesized first branch followed by spaced conditional colon stays valid", () => {
      let value: { [a ? (b) : c]: number } = { 2: 19 };

      expect(value[2]).toBe(19);
    });

    test("parenthesized first branch followed by adjacent conditional colon stays valid", () => {
      let value: { [a ? (b): c]: number } = { 2: 20 };

      expect(value[2]).toBe(20);
    });

    test("parenthesized first branch followed by arrow in alternate branch stays valid", () => {
      let value: { [a ? (b) : (x) => d]: number } = { 2: 21 };

      expect(value[2]).toBe(21);
    });

    test("parenthesized first branch followed by nested return-typed arrow in alternate branch stays valid", () => {
      let value: { [a ? (b) : (x) => (): void => 1]: number } = { 2: 22 };

      expect(value[2]).toBe(22);
    });

    test("nested conditional with parenthesized object arrow body followed by alternate arrow stays valid", () => {
      let value: { [a ? b ? (x) => ({ k: 1 }) : (y) => 2 : d]: number } = { 2: 23 };

      expect(value[2]).toBe(23);
    });

    test("async identifier compared with less-than inside parameter default stays a comparison", () => {
      const async = 4;
      let value: (x = async < b, y: number) => number = () => 24;

      expect(value(1, 2)).toBe(24);
    });

    test("async generic arrow with type parameter default inside parameter default", () => {
      let value: (x = async <T = number>(y: T) => y) => number = () => 25;

      expect(value()).toBe(25);
    });

    test("division after generic asserted type inside computed key", () => {
      let value: { [a as Array<number> / 2]: number } = { 2: 26 };

      expect(value[2]).toBe(26);
    });

    test("function expression with function return type after binary operator inside computed key", () => {
      let value: { [a + function (): () => number { return () => 1; }]: number } = { 1: 27 };

      expect(value[1]).toBe(27);
    });

    test("function expression with object return type in first branch of conditional inside computed key", () => {
      let value: { [a ? function (y: number): { k: number } { return { k: y }; } : c]: number } = { 1: 28 };

      expect(value[1]).toBe(28);
    });

    test("arrow return type with computed key holding less-than before adjacent closing angle and fat arrow", () => {
      const f = (): Array<{ [a < b]: number }>=>[{ 0: 29 }];

      expect(f()[0][0]).toBe(29);
    });
  });

  describe("ambient class extends clauses with expressions", () => {
    test("declare class extends parenthesized conditional with greater-than keeps following statement", () => {
      const X = class {};
      const Y = class {};
      let ran = "before";
      declare class C extends (a > b ? X : Y) {}
      ran = "after";

      expect(ran).toBe("after");
    });

    test("declare class extends call with greater-than argument keeps following statement", () => {
      const make = (_v: boolean) => class {};
      let ran = "before";
      declare class C extends make(a > b) {}
      ran = "after";

      expect(ran).toBe("after");
    });

    test("declare class extends parenthesized conditional with right shift keeps following statement", () => {
      const X = class {};
      const Y = class {};
      let ran = "before";
      declare class C extends (a >> b ? X : Y) {}
      ran = "after";

      expect(ran).toBe("after");
    });

    test("declare class extends call with less-than argument keeps following statement", () => {
      const make = (_v: boolean) => class {};
      let ran = "before";
      declare class C extends make(a < b) {}
      ran = "after";

      expect(ran).toBe("after");
    });

    test("declare abstract class with type parameters, generic extends expression and implements list keeps following statement", () => {
      const X = class {};
      const Y = class {};
      let ran = "before";
      declare abstract class C<T = ({ [a < b]: z }) => number> extends (a > b ? X : Y)<Array<number>> implements I<T> {}
      ran = "after";

      expect(ran).toBe("after");
    });

    test("declare class extends class expression holding comparison keeps following statement", () => {
      const X = class {};
      const Y = class {};
      let ran = "before";
      declare class C extends class extends (a > b ? X : Y) { m() { return a > b; } } implements I {}
      ran = "after";

      expect(ran).toBe("after");
    });

    test("declare class extends generic call holding shifts keeps following statement", () => {
      const make = <T>(_x: T, _y: number) => class {};
      let ran = "before";
      declare class C extends make<number>(a << b, c >>> d) {}
      ran = "after";

      expect(ran).toBe("after");
    });

    test("declare const initializer holding division keeps following statement", () => {
      let ran = "before";
      declare const ratio = a / b;
      ran = "after";

      expect(ran).toBe("after");
    });
  });

  describe("conditional first-branch arrows with function types inside type arguments", () => {
    test("Array holding function type in conditional first-branch arrow return type", () => {
      let f: (p = a ? (b): Array<() => void> => d : c) => number = () => 1;

      expect(f()).toBe(1);
    });

    test("Promise holding parameterized function type in conditional first-branch arrow return type", () => {
      let f: (p = a ? (b): Promise<(x: number) => void> => d : c) => number = () => 2;

      expect(f()).toBe(2);
    });

    test("Map holding function type as second type argument in conditional first-branch arrow return type", () => {
      let f: (p = a ? (b): Map<string, (c: number) => string> => d : c) => number = () => 3;

      expect(f()).toBe(3);
    });

    test("function type inside type arguments in conditional first-branch arrow inside computed key", () => {
      let v: { [a ? (b): Array<() => void> => d : c]: number } = { 1: 4 };

      expect(v[1]).toBe(4);
    });

    test("function type inside type arguments in conditional first-branch arrow inside parameter annotation", () => {
      const g = (h: (p = a ? (b): Promise<(x: number) => void> => d : c) => void) => 5;

      expect(g(() => {})).toBe(5);
    });

    test("function type inside type arguments in conditional first-branch arrow inside arrow return annotation", () => {
      const g = (): (p = a ? (b): Map<string, (c: number) => string> => d : c) => number => () => 6;

      expect(g()()).toBe(6);
    });

    test("function type inside type arguments in conditional first-branch arrow inside class field annotation", () => {
      class C {
        h: (p = a ? (b): Array<() => void> => d : c) => number = () => 7;
      }

      expect(new C().h()).toBe(7);
    });

    test("function type inside type arguments in conditional first-branch arrow inside class method annotation", () => {
      class C {
        m(h: (p = a ? (b): Map<string, (c: number) => string> => d : c) => void): number {
          return 8;
        }
      }

      expect(new C().m(() => {})).toBe(8);
    });

    test("function type inside type arguments in conditional first-branch arrow inside as assertion", () => {
      const v = (() => 9) as (p = a ? (b): Array<() => void> => d : c) => number;

      expect(v()).toBe(9);
    });

    test("function type inside type arguments in conditional first-branch arrow inside satisfies assertion", () => {
      const v = (() => 10) satisfies (p = a ? (b): Promise<(x: number) => void> => d : c) => number;

      expect(v()).toBe(10);
    });

    test("function type inside type arguments in conditional first-branch arrow inside generic arrow type parameter", () => {
      const g = <T = (p = a ? (b): Map<string, (c: number) => string> => d : c) => void>(v: T) => v;

      expect(g(11)).toBe(11);
    });

    test("function type inside type arguments in conditional first-branch arrow inside abstract method signature", () => {
      abstract class Base {
        abstract m(h: (p = a ? (b): Array<() => void> => d : c) => void): void;
        v = 12;
      }

      class Impl extends Base {
        m() {}
      }

      expect(new Impl().v).toBe(12);
    });

    test("three levels of type arguments holding constructor type in nested conditional first-branch arrow", () => {
      let f: (p = a ? b ? (x): Array<Map<string, Promise<new () => object>>> => d : c : d) => number = () => 13;

      expect(f()).toBe(13);
    });

    test("function type inside type arguments with adjacent closing angle and fat arrow in conditional first branch", () => {
      let f: (p = a ? (b): Array<() => void>=> d : c) => number = () => 14;

      expect(f()).toBe(14);
    });

    test("conditional return type with function type in true branch inside conditional expression first branch", () => {
      let f: (p = a ? <T>(b: T): T extends number ? () => void : () => string => d : c) => number = () => 15;

      expect(f()).toBe(15);
    });
  });

  describe("arrows with unparenthesized function or constructor return types inside keys and defaults", () => {
    test("parameterless arrow with unparenthesized function return type in parameter default", () => {
      let v: (x = (): () => void => 1) => number = () => 1;

      expect(v()).toBe(1);
    });

    test("parameterless arrow with unparenthesized function return type in computed key", () => {
      let v: { [(): () => void => 1]: number } = { 1: 2 };

      expect(v[1]).toBe(2);
    });

    test("single-parameter arrow with unparenthesized function return type in parameter default", () => {
      let v: (x = (y): () => void => 1) => number = () => 3;

      expect(v()).toBe(3);
    });

    test("arrow returning parameterized function type in parameter default", () => {
      let v: (x = (): (y) => void => 1) => number = () => 4;

      expect(v()).toBe(4);
    });

    test("async arrow with unparenthesized function return type in parameter default", () => {
      let v: (x = async (): () => void => 1) => number = () => 5;

      expect(v()).toBe(5);
    });

    test("arrow returning generic function type with void result in parameter default", () => {
      let v: (x = (): <T>() => void => 1) => number = () => 6;

      expect(v()).toBe(6);
    });

    test("arrow returning constructor type with union result in parameter default", () => {
      let v: (x = (): new () => string | number => 1) => number = () => 7;

      expect(v()).toBe(7);
    });

    test("arrow returning chained function types in parameter default", () => {
      let v: (x = (): () => () => void => 1) => number = () => 8;

      expect(v()).toBe(8);
    });

    test("async arrow returning chained function types in computed key", () => {
      let v: { [async (): () => () => void => 1]: number } = { 1: 9 };

      expect(v[1]).toBe(9);
    });

    test("arrow returning type predicate with function target in parameter default", () => {
      let v: (x = (y: unknown): y is () => void => true) => number = () => 10;

      expect(v()).toBe(10);
    });

    test("arrow returning assertion predicate with function target in parameter default", () => {
      let v: (x = (y: unknown): asserts y is () => void => {}) => number = () => 11;

      expect(v()).toBe(11);
    });

    test("arrow returning conditional type with function branches in parameter default", () => {
      let v: (x = <T>(): T extends number ? () => void : () => string => 1) => number = () => 12;

      expect(v()).toBe(12);
    });

    test("arrow with unparenthesized function return type in first branch of conditional", () => {
      let v: (x = a ? (): () => void => 1 : c) => number = () => 13;

      expect(v()).toBe(13);
    });

    test("arrow with unparenthesized function return type in last branch of conditional", () => {
      let v: (x = a ? c : (): () => void => 1) => number = () => 14;

      expect(v()).toBe(14);
    });

    test("arrow with parenthesized function return type stays valid in parameter default", () => {
      let v: (x = (): ((y: number) => void) => 1) => number = () => 15;

      expect(v()).toBe(15);
    });
  });
});
