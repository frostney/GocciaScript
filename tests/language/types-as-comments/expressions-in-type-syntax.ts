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

    test("operators in constructor parameter, class field, and accessor annotations", () => {
      class Box {
        field: ({ [a < b]: z }) => number;
        value: number;

        constructor(h: (x = a / b) => number) {
          this.value = 7;
        }

        get current(): ({ [a << b]: z }) => number {
          return this.value as any;
        }

        set current(v: (x = a > b) => number) {
          this.value = v as any;
        }
      }

      const box = new Box((() => 0) as any);
      expect(box.value).toBe(7);
      expect(box.current).toBe(7);
    });

    test("less-than, left shift, and division in object type computed property keys", () => {
      let first: { [a < b]: number };
      let second: { [a << b]: number };
      let third: { [a / b]: number };

      expect(first).toBeUndefined();
      expect(second).toBeUndefined();
      expect(third).toBeUndefined();
    });

    test("less-than in computed property key on a new line of an object type", () => {
      let shape: {
        name: string
        [a < b]: number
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

    test("as and satisfies assertions with computed keys and defaults", () => {
      const first = (5 as any) as (x = a < b) => number;
      const second = (6 as any) as ({ [a < b]: z }) => number;
      const third = (7 as any) as { [a < b]: number };
      const fourth = (8 as any) satisfies (x = a / b) => number;

      expect(first).toBe(5);
      expect(second).toBe(6);
      expect(third).toBe(7);
      expect(fourth).toBe(8);
    });

    test("nested function type inside a function type parameter and return type", () => {
      const fromParam = (): (h: (x = a > b, y = 1) => number) => number => 5;
      const fromReturn = (): (h: number) => ({ [a < b]: z }) => number => 6;

      expect(fromParam()).toBe(5);
      expect(fromReturn()).toBe(6);
    });

    test("conditional type branches holding computed keys and defaults", () => {
      let picked: number extends ({ [a < b]: z }) => number
        ? (x = a / b) => number
        : { [a << b]: number };

      expect(picked).toBeUndefined();
    });
  });

  describe("type parameters, interfaces, ambient classes, and type aliases", () => {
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

    test("division in computed key and default of type alias", () => {
      let ran = "before";
      type First = ({ [a / b]: z }) => number;
      type Second = (x = a / b) => number;
      ran = "after";

      expect(ran).toBe("after");
    });

    test("division in interface member computed key and method parameter default", () => {
      let ran = "before";
      interface Shape {
        [a / b]: number;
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

    test("as assertion with multi-argument generic type in default and computed key", () => {
      const fromDefault = (): (y = a as Record<string, number>) => void =>
        5 as any;
      const fromKey = (): ({ [a as Record<string, number>]: z }) => void =>
        6 as any;

      expect(fromDefault()).toBe(5);
      expect(fromKey()).toBe(6);
    });

    test("generic call inside computed key and default", () => {
      const fromKey = (): ({ [identity<number>(a)]: z }) => number => 5;
      const fromDefault = (): (y = identity<number>(a)) => number => 6;

      expect(fromKey()).toBe(5);
      expect(fromDefault()).toBe(6);
    });

    test("regular expression, template literal, and string holding angle brackets in key and default", () => {
      const f = (): (
        { [/</.source]: z },
        y = `a<b${a / b}`,
        w = "a>b"
      ) => number => 5;

      expect(f()).toBe(5);
    });
  });

  describe("guards for existing forms and neighbouring type syntax", () => {
    test("existing relational and arithmetic operators in computed key keep running", () => {
      const le = (): ({ [a <= b]: z }) => number => 1;
      const ge = (): ({ [a >= b]: z }) => number => 2;
      const divPair = (): ({ [a / b / c]: z }) => number => 3;
      const regexKey = (): ({ [/x/.source]: z }) => number => 4;

      expect(le() + ge() + divPair() + regexKey()).toBe(10);
    });

    test("existing type aliases, variable annotations, and real arrow default keep running", () => {
      type FromDefault = (x = a < b) => number;
      type FromKey = ({ [a < b]: z }) => number;
      const fromDefault: FromDefault = () => 5;
      const fromKey: FromKey = () => 6;
      let shifted: ({ [a >> b]: z }) => number;
      const realDefault = (x = a < b) => (x ? 1 : 5);

      expect(fromDefault()).toBe(5);
      expect(fromKey({} as any)).toBe(6);
      expect(shifted).toBeUndefined();
      expect(realDefault()).toBe(5);
    });

    test("existing interface method and generic type alias keep running", () => {
      let ran = "before";
      interface Service {
        m(x: ({ [a < b]: z }) => number): void;
      }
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

    test("parameter type annotation beside a default stays type syntax", () => {
      const f = (): (x: Array<number>, y = a < b) => void => 5 as any;

      expect(f()).toBe(5);
    });

    test("index signature, mapped type, tuple, indexed access, array suffix, and type parameter default stay type syntax", () => {
      type Indexed = { [k: string]: number };
      type Mapped<T> = { [K in Extract<keyof T, string>]: T[Extract<K, string>] };
      type Pair<T = Array<number>> = [T, string[]];
      let sample: Pair<Array<number>> = [[1, 2], ["ok"]];

      expect(sample[0][1]).toBe(2);
      expect(sample[1][0]).toBe("ok");
    });
  });

  describe("interactions with operator-named types, modifiers, non-null assertions, and template type parameters", () => {
    const is = 1;
    const holder: { n?: number } = { n: 4 };

    test("computed key with less-than on the line after a member typed as typeof is", () => {
      let value: {
        m: typeof is
        [a < b]: number
      } = { m: 1, false: 7 } as any;

      expect(value.m).toBe(1);
    });

    test("computed key with less-than on the line after an asserts predicate spanning lines", () => {
      let value: {
        m(v: unknown): asserts v
          is string
        [a < b]: number
      } = { m: () => {}, false: 7 } as any;

      expect(typeof value.m).toBe("function");
    });

    test("computed key with less-than in an interface type parameter after a member typed as typeof is", () => {
      let ran = "before";
      interface Box<T = {
        m: typeof is
        [a < b]: number
      }> {
        v: T;
      }
      ran = "after";

      expect(ran).toBe("after");
    });

    test("computed key with less-than on a method signature carrying an out type parameter modifier", () => {
      let value: { [a < b]<out T>(): T } = { false: () => 9 } as any;

      expect(value.false()).toBe(9);
    });

    test("non-null assertion before division inside a computed key in an arrow return type", () => {
      const f = (): ({ [holder.n! / 2]: z }) => number => (() => 5) as any;

      expect(f()({ 2: 0 })).toBe(5);
    });

    test("non-null assertion before division inside a parameter default in an arrow return type", () => {
      const f = (): (x = holder.n! / 2) => number => (() => 5) as any;

      expect(f()(0)).toBe(5);
    });

    test("non-null assertion before division inside an interface type parameter and body", () => {
      let ran = "before";
      interface Box<T = ({ [holder.n! / 2]: z }) => number> {
        m(x = holder.n! / 2): T;
      }
      ran = "after";

      expect(ran).toBe("after");
    });

    test("template literal type in a generic arrow type parameter constraint and default", () => {
      const tag = <T extends `id-${number}` = `id-${number}`>(v: T) => v;

      expect(tag("id-7")).toBe("id-7");
    });

    test("template literal type in a class type parameter constraint and default", () => {
      class Box<T extends `id-${number}` = `id-${number}`> {
        v: T;
        constructor(v: T) {
          this.v = v;
        }
      }

      expect(new Box("id-3").v).toBe("id-3");
    });
  });
});
