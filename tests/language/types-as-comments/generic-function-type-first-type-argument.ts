/*---
description: A generic function type as the first type argument of a type name, where '<<' opens the type argument list and the function type's type parameters
features: [types-as-comments]
---*/

// `declare` is only valid at module scope, so the declared classes stand here
// rather than inside their tests.
interface AmbientHolder<F> {
  fns?: F;
}

declare class AmbientBox<F extends Array<<T>(x: T) => T>> {}

declare class AmbientList implements AmbientHolder<Array<<T>(x: T) => T>> {}

describe("a generic function type as the first type argument of an annotation", () => {
  test("a let declaration", () => {
    let fns: Array<<T>(x: T) => T> = [(x) => x];

    expect(fns[0](3)).toBe(3);
  });

  test("a const declaration", () => {
    const fns: Array<<T>(x: T) => T> = [(x) => x];

    expect(fns[0]("a")).toBe("a");
  });

  test("a declaration without an initializer", () => {
    let fns: Array<<T>(x: T) => T>;
    fns = [(x) => x];

    expect(fns.length).toBe(1);
  });

  test("a definite assignment", () => {
    let fns!: Array<<T>(x: T) => T>;
    fns = [];

    expect(fns.length).toBe(0);
  });

  test("several declarators", () => {
    let a: Array<<T>(x: T) => T> = [], b: Array<<T>(x: T) => T> = [(x) => x];

    expect(a.length + b.length).toBe(1);
  });

  test("a destructured declaration", () => {
    const { a }: { a: Array<<T>(x: T) => T> } = { a: [(x) => x] };

    expect(a[0](4)).toBe(4);
  });

  test("the initializer on the next line", () => {
    let fns: Array<<T>(x: T) => T>
      = [(x) => x];

    expect(fns.length).toBe(1);
  });
});

describe("a generic function type as the first type argument of a parameter's type", () => {
  test("an arrow function's parameter", () => {
    const first = (fns: Array<<T>(x: T) => T>): number => fns.length;

    expect(first([])).toBe(0);
  });

  test("an optional parameter", () => {
    const given = (fns?: Array<<T>(x: T) => T>) => fns !== undefined;

    expect(given()).toBe(false);
  });

  test("a parameter with a default", () => {
    const count = (fns: Array<<T>(x: T) => T> = [(x) => x]) => fns.length;

    expect(count()).toBe(1);
  });

  test("a rest parameter", () => {
    const count = (...fns: Array<<T>(x: T) => T>) => fns.length;

    expect(count((x) => x, (x) => x)).toBe(2);
  });

  test("a parameter after another", () => {
    const count = (n: number, fns: Array<<T>(x: T) => T>) => n + fns.length;

    expect(count(2, [])).toBe(2);
  });

  test("two such parameters", () => {
    const count = (a: Array<<T>(x: T) => T>, b: Array<<T>(x: T) => T>) => a.length + b.length;

    expect(count([], [(x) => x])).toBe(1);
  });

  test("a destructured parameter", () => {
    const count = ({ fns }: { fns: Array<<T>(x: T) => T> }) => fns.length;

    expect(count({ fns: [] })).toBe(0);
  });

  test("an async arrow function's parameter", async () => {
    const count = async (fns: Array<<T>(x: T) => T>) => fns.length;

    expect(await count([])).toBe(0);
  });

  test("an arrow function whose body shifts", () => {
    const shifted = (fns: Array<<T>(x: T) => T>) => fns.length << 2;

    expect(shifted([(x) => x])).toBe(4);
  });

  test("an arrow function passed as an argument", () => {
    const apply = (f: (fns: unknown[]) => number) => f([1, 2]);

    expect(apply((fns: Array<<T>(x: T) => T>) => fns.length)).toBe(2);
  });

  test("a method's parameter", () => {
    class Holder {
      count(fns: Array<<T>(x: T) => T>) {
        return fns.length;
      }
    }

    expect(new Holder().count([])).toBe(0);
  });

  test("a constructor's parameter", () => {
    class Holder {
      size: number;
      constructor(fns: Array<<T>(x: T) => T>) {
        this.size = fns.length;
      }
    }

    expect(new Holder([(x) => x]).size).toBe(1);
  });

  test("a setter's parameter", () => {
    class Holder {
      size = 0;
      set fns(value: Array<<T>(x: T) => T>) {
        this.size = value.length + 1;
      }
    }
    const holder = new Holder();
    holder.fns = [];

    expect(holder.size).toBe(1);
  });

  test("an object literal method's parameter", () => {
    const holder = {
      count(fns: Array<<T>(x: T) => T>) {
        return fns.length;
      },
    };

    expect(holder.count([])).toBe(0);
  });
});

describe("a generic function type as the first type argument of a return type", () => {
  test("an arrow function's return type", () => {
    const make = (): Array<<T>(x: T) => T> => [(x) => x];

    expect(make()[0](5)).toBe(5);
  });

  test("a return type after parameters", () => {
    const make = (n: number): Array<<T>(x: T) => T> => [(x) => x].slice(0, n);

    expect(make(0).length).toBe(0);
  });

  test("a return type before a block body", () => {
    const make = (): Array<<T>(x: T) => T> => {
      return [];
    };

    expect(make().length).toBe(0);
  });

  test("a parameter and a return type", () => {
    const same = (fns: Array<<T>(x: T) => T>): Array<<T>(x: T) => T> => fns;

    expect(same([(x) => x]).length).toBe(1);
  });

  test("a generic arrow function's return type", () => {
    const make = <U>(seed: U): Array<<T>(x: T) => T> => [(x) => x];

    expect(make(1).length).toBe(1);
  });

  test("an async arrow function's return type", async () => {
    const make = async (): Promise<<T>(x: T) => T> => (x) => x;

    expect((await make())(6)).toBe(6);
  });

  test("a return type that goes on after the list", () => {
    const make = (): Promise<<T>(x: T) => T> | null => null;

    expect(make()).toBe(null);
  });

  test("a type predicate", () => {
    const isFns = (value: unknown): value is Array<<T>(x: T) => T> => Array.isArray(value);

    expect(isFns([])).toBe(true);
  });

  test("an arrow function in a conditional's consequent", () => {
    const pick = (flag: boolean) =>
      flag ? (fns: Array<<T>(x: T) => T>): number => fns.length : null;

    expect(pick(true)!([])).toBe(0);
  });

  test("a method's return type", () => {
    class Holder {
      make(): Array<<T>(x: T) => T> {
        return [];
      }
    }

    expect(new Holder().make().length).toBe(0);
  });

  test("a getter's return type", () => {
    class Holder {
      get fns(): Array<<T>(x: T) => T> {
        return [(x) => x];
      }
    }

    expect(new Holder().fns.length).toBe(1);
  });

  test("a static method's return type", () => {
    class Holder {
      static make(): Array<<T>(x: T) => T> {
        return [];
      }
    }

    expect(Holder.make().length).toBe(0);
  });

  test("an async method's return type", async () => {
    class Holder {
      async make(): Promise<<T>(x: T) => T> {
        return (x) => x;
      }
    }

    expect((await new Holder().make())(7)).toBe(7);
  });

  test("an object literal method's return type", () => {
    const holder = {
      make(): Array<<T>(x: T) => T> {
        return [];
      },
    };

    expect(holder.make().length).toBe(0);
  });
});

describe("a generic function type as the first type argument of a class member's type", () => {
  test("a class field", () => {
    class Box {
      fns: Array<<T>(x: T) => T> = [(x) => x];
    }

    expect(new Box().fns[0](8)).toBe(8);
  });

  test("a field without an initializer", () => {
    class Box {
      fns: Array<<T>(x: T) => T>;
      constructor() {
        this.fns = [];
      }
    }

    expect(new Box().fns.length).toBe(0);
  });

  test("a static field", () => {
    class Box {
      static fns: Array<<T>(x: T) => T> = [];
    }

    expect(Box.fns.length).toBe(0);
  });

  test("a readonly field", () => {
    class Box {
      readonly fns: Array<<T>(x: T) => T> = [];
    }

    expect(new Box().fns.length).toBe(0);
  });

  test("an optional field", () => {
    class Box {
      fns?: Array<<T>(x: T) => T>;
    }

    expect(new Box().fns).toBe(undefined);
  });

  test("a private field", () => {
    class Box {
      #fns: Array<<T>(x: T) => T> = [(x) => x];
      size() {
        return this.#fns.length;
      }
    }

    expect(new Box().size()).toBe(1);
  });

  test("a method overload", () => {
    class Box {
      size(fns: Array<<T>(x: T) => T>): number;
      size(fns: any): number {
        return fns.length;
      }
    }

    expect(new Box().size([])).toBe(0);
  });

  test("abstract members", () => {
    abstract class Base {
      abstract fns: Array<<T>(x: T) => T>;
      abstract same(fns: Array<<T>(x: T) => T>): Array<<T>(x: T) => T>;
    }
    class Box extends Base {
      fns = [];
      same(fns: any) {
        return fns;
      }
    }

    expect(new Box().same([1]).length).toBe(1);
  });
});

describe("a generic function type as the first type argument inside another type", () => {
  test("a property of an object type", () => {
    let holder: { fns: Array<<T>(x: T) => T> } = { fns: [(x) => x] };

    expect(holder.fns.length).toBe(1);
  });

  test("an optional property before another", () => {
    let holder: { fns?: Array<<T>(x: T) => T>; n: number } = { n: 1 };

    expect(holder.n).toBe(1);
  });

  test("properties on lines of their own", () => {
    let holder: {
      a: Array<<T>(x: T) => T>
      b: Array<<T>(x: T) => T>
    } = { a: [], b: [(x) => x] };

    expect(holder.a.length + holder.b.length).toBe(1);
  });

  test("an index signature", () => {
    let byName: { [name: string]: Array<<T>(x: T) => T> } = { id: [(x) => x] };

    expect(byName.id.length).toBe(1);
  });

  test("a method signature", () => {
    let holder: { same(fns: Array<<T>(x: T) => T>): Array<<T>(x: T) => T> } = { same: (fns) => fns };

    expect(holder.same([]).length).toBe(0);
  });

  test("a call signature", () => {
    let same: { (fns: Array<<T>(x: T) => T>): Array<<T>(x: T) => T> } = (fns) => fns;

    expect(same([]).length).toBe(0);
  });

  test("a construct signature", () => {
    let maker: { new (fns: Array<<T>(x: T) => T>): object } | null = null;

    expect(maker).toBe(null);
  });

  test("a getter signature", () => {
    let holder: { get fns(): Array<<T>(x: T) => T> } = { fns: [] };

    expect(holder.fns.length).toBe(0);
  });

  test("a mapped type's value", () => {
    let holder: { [K in "a"]: Array<<T>(x: T) => T> } = { a: [] };

    expect(holder.a.length).toBe(0);
  });

  test("a function type's parameter", () => {
    let count: (fns: Array<<T>(x: T) => T>) => number = (fns) => fns.length;

    expect(count([])).toBe(0);
  });

  test("a function type's second parameter", () => {
    let count: (n: number, fns: Array<<T>(x: T) => T>) => number = (n, fns) => n + fns.length;

    expect(count(1, [])).toBe(1);
  });

  test("a function type's return type", () => {
    let make: () => Array<<T>(x: T) => T> = () => [];

    expect(make().length).toBe(0);
  });

  test("a function type's parameter and return type", () => {
    let same: (fns: Array<<T>(x: T) => T>) => Array<<T>(x: T) => T> = (fns) => fns;

    expect(same([]).length).toBe(0);
  });

  test("a constructor type", () => {
    let maker: (new (fns: Array<<T>(x: T) => T>) => Array<<T>(x: T) => T>) | null = null;

    expect(maker).toBe(null);
  });

  test("the list of another generic function type", () => {
    let make: <U>(seed: U) => Array<<T>(x: T) => U> = () => [];

    expect(make(1).length).toBe(0);
  });

  test("a return type that is a function type taking one", () => {
    const make = (): (fns: Array<<T>(x: T) => T>) => number => (fns) => fns.length;

    expect(make()([])).toBe(0);
  });

  test("a union's first member", () => {
    let fns: Array<<T>(x: T) => T> | null = null;

    expect(fns).toBe(null);
  });

  test("a union's last member", () => {
    let fns: null | Array<<T>(x: T) => T> = [];

    expect(fns.length).toBe(0);
  });

  test("an array of them", () => {
    let lists: Array<<T>(x: T) => T>[] = [[]];

    expect(lists.length).toBe(1);
  });

  test("an indexed access", () => {
    let size: Array<<T>(x: T) => T>["length"] = 2;

    expect(size).toBe(2);
  });

  test("a parenthesized type", () => {
    let fns: (Array<<T>(x: T) => T>) = [];

    expect(fns.length).toBe(0);
  });

  test("a tuple element", () => {
    let pair: [Array<<T>(x: T) => T>, number] = [[], 1];

    expect(pair.length).toBe(2);
  });

  test("a named tuple element", () => {
    let single: [first: Array<<T>(x: T) => T>] = [[]];

    expect(single.length).toBe(1);
  });

  test("a conditional type", () => {
    let chosen: Array<<T>(x: T) => T> extends Array<<T>(x: T) => T> ? 1 : 2 = 1;

    expect(chosen).toBe(1);
  });
});

describe("type argument lists around a generic function type that comes first", () => {
  test("'>>' closes two lists", () => {
    let byName: Map<string, Array<<T>(x: T) => T>> = new Map();
    byName.set("id", [(x) => x]);

    expect(byName.get("id")!.length).toBe(1);
  });

  test("'>>>' closes three lists", () => {
    let deep: Array<Array<Array<<T>(x: T) => T>>> = [[[(x) => x]]];

    expect(deep[0][0][0](9)).toBe(9);
  });

  test("a second type argument follows", () => {
    let byFn: Map<<K>(key: K) => K, number> = new Map();

    expect(byFn.size).toBe(0);
  });

  test("a generic function type in each type argument", () => {
    let byFn: Map<<K>(key: K) => K, <V>(value: V) => V> = new Map();

    expect(byFn.size).toBe(0);
  });

  test("the first of a list and of a list nested in it", () => {
    let byFn: Map<<K>(key: K) => K, Array<<V>(value: V) => V>> = new Map();

    expect(byFn.size).toBe(0);
  });

  test("'=' directly after the list", () => {
    let fns: Array<<T>(x: T) => T>= [(x) => x];

    expect(fns.length).toBe(1);
  });

  test("'=' directly after two lists", () => {
    let lists: Array<Array<<T>(x: T) => T>>= [[]];

    expect(lists.length).toBe(1);
  });

  test("another type name", () => {
    let pending: Promise<<T>(x: T) => T> | null = null;

    expect(pending).toBe(null);
  });
});

describe("the head of a generic function type that comes first", () => {
  test("a constraint", () => {
    let fns: Array<<T extends string>(x: T) => T> = [(x) => x];

    expect(fns[0]("a")).toBe("a");
  });

  test("a default", () => {
    let fns: Array<<T = string>(x: T) => T> = [];

    expect(fns.length).toBe(0);
  });

  test("a constraint and a default", () => {
    let fns: Array<<T extends object = {}>(x: T) => T> = [];

    expect(fns.length).toBe(0);
  });

  test("several type parameters", () => {
    let fns: Array<<A, B>(a: A, b: B) => [A, B]> = [(a, b) => [a, b]];

    expect(fns[0](1, 2)).toEqual([1, 2]);
  });

  test("a trailing comma", () => {
    let fns: Array<<T,>(x: T) => T> = [];

    expect(fns.length).toBe(0);
  });

  test("a const modifier", () => {
    let fns: Array<<const T>(x: T) => T> = [];

    expect(fns.length).toBe(0);
  });

  test("a constraint that ends in '>>'", () => {
    let fns: Array<<T extends Set<string>>(x: T) => T> = [];

    expect(fns.length).toBe(0);
  });

  test("a constraint that ends in '>>>'", () => {
    let fns: Array<<T extends Set<Set<string>>>(x: T) => T> = [];

    expect(fns.length).toBe(0);
  });

  test("a default directly after its constraint's list", () => {
    let fns: Array<<T extends Set<string>=Set<string>>(x: T) => T> = [];

    expect(fns.length).toBe(0);
  });

  test("an object type as the constraint", () => {
    let fns: Array<<T extends { a: 1; b: 2 }>(x: T) => T> = [];

    expect(fns.length).toBe(0);
  });

  test("a conditional type as the constraint", () => {
    let fns: Array<<T extends (string extends object ? 1 : 2)>(x: T) => T> = [];

    expect(fns.length).toBe(0);
  });

  test("a template literal type as the constraint", () => {
    let fns: Array<<T extends `a${string}`>(x: T) => T> = [];

    expect(fns.length).toBe(0);
  });

  test("no parameters", () => {
    let fns: Array<<T>() => T> = [];

    expect(fns.length).toBe(0);
  });

  test("a this parameter", () => {
    let fns: Array<<T>(this: T) => T> = [];

    expect(fns.length).toBe(0);
  });

  test("a rest parameter", () => {
    let fns: Array<<T>(...xs: T[]) => T> = [(...xs) => xs[0]];

    expect(fns[0](1, 2)).toBe(1);
  });

  test("a destructured parameter", () => {
    let fns: Array<<T>({ a }: { a: T }) => T> = [({ a }) => a];

    expect(fns[0]({ a: 3 })).toBe(3);
  });

  test("an optional parameter", () => {
    let fns: Array<<T>(x?: T) => T> = [];

    expect(fns.length).toBe(0);
  });

  test("a parameter that is a function type", () => {
    let fns: Array<<T>(f: (y: T) => T) => T> = [];

    expect(fns.length).toBe(0);
  });

  test("line breaks inside the head", () => {
    let fns: Array<<T>
      (x: T)
      => T> = [];

    expect(fns.length).toBe(0);
  });

  test("a type predicate as the return type", () => {
    let fns: Array<<T>(x: unknown) => x is T> = [];

    expect(fns.length).toBe(0);
  });

  test("an asserts predicate as the return type", () => {
    let fns: Array<<T>(x: unknown) => asserts x is T> = [];

    expect(fns.length).toBe(0);
  });

  test("another one in a parameter's type", () => {
    let fns: Array<<T>(x: Array<<U>(y: U) => U>) => T> = [];

    expect(fns.length).toBe(0);
  });

  test("another one in a constraint", () => {
    let fns: Array<<T extends Array<<U>(y: U) => U>>(x: T) => T> = [];

    expect(fns.length).toBe(0);
  });

  test("another one in a default", () => {
    let fns: Array<<T = Array<<U>(y: U) => U>>(x: T) => T> = [];

    expect(fns.length).toBe(0);
  });

  test("another one in the return type", () => {
    let fns: Array<<T>(x: T) => Array<<U>(y: U) => U>> = [];

    expect(fns.length).toBe(0);
  });
});

describe("the type name before a generic function type that comes first", () => {
  test("a qualified name", () => {
    let fns: globalThis.Array<<T>(x: T) => T> = [(x) => x];

    expect(fns.length).toBe(1);
  });

  test("a qualified name that ends in a keyword", () => {
    let boxed: ns.default<<T>(x: T) => T> | null = null;

    expect(boxed).toBe(null);
  });

  test("a type named from", () => {
    let boxed: from<<T>(x: T) => T> | null = null;

    expect(boxed).toBe(null);
  });

  test("a type named as", () => {
    let boxed: as<<T>(x: T) => T> | null = null;

    expect(boxed).toBe(null);
  });

  test("an import type", () => {
    let boxed: import("./none")<<T>(x: T) => T> | null = null;

    expect(boxed).toBe(null);
  });

  test("a member of an import type", () => {
    let boxed: import("./none").Box<<T>(x: T) => T> | null = null;

    expect(boxed).toBe(null);
  });

  test("a type query of an import", () => {
    let boxed: typeof import("./none")<<T>(x: T) => T> | null = null;

    expect(boxed).toBe(null);
  });
});

describe("a generic function type as the first type argument in a declaration's head", () => {
  test("a generic arrow function's constraint", () => {
    const same = <F extends Array<<T>(x: T) => T>>(fns: F): F => fns;

    expect(same([]).length).toBe(0);
  });

  test("a generic arrow function's default", () => {
    const same = <F = Array<<T>(x: T) => T>>(value: F): F => value;

    expect(same(2)).toBe(2);
  });

  test("a class's type parameter", () => {
    class Box<F extends Array<<T>(x: T) => T>> {
      fns?: F;
    }

    expect(new Box().fns).toBe(undefined);
  });

  test("a class's type parameter default", () => {
    class Box<F = Array<<T>(x: T) => T>> {
      fns?: F;
    }

    expect(new Box().fns).toBe(undefined);
  });

  test("an abstract class's type parameter", () => {
    abstract class Base<F extends Array<<T>(x: T) => T>> {
      fns?: F;
    }
    class Box extends Base<[]> {}

    expect(new Box().fns).toBe(undefined);
  });

  test("a method's type parameter", () => {
    class Box {
      same<F extends Array<<T>(x: T) => T>>(fns: F): F {
        return fns;
      }
    }

    expect(new Box().same([]).length).toBe(0);
  });

  test("a type argument of an extended class", () => {
    class Base<F> {
      fns?: F;
    }
    class Box extends Base<Array<<T>(x: T) => T>> {}

    expect(new Box() instanceof Base).toBe(true);
  });

  test("a type argument of an implemented interface", () => {
    interface Holder<F> {
      fns?: F;
    }
    class Box implements Holder<Array<<T>(x: T) => T>> {
      fns = undefined;
    }

    expect(new Box().fns).toBe(undefined);
  });

  test("an interface's type parameter", () => {
    interface Holder<F extends Array<<T>(x: T) => T>> {
      fns?: F;
    }
    const holder: Holder<[]> = { fns: [] };

    expect(holder.fns!.length).toBe(0);
  });

  test("a type argument of an extended interface", () => {
    interface Base<F> {
      fns?: F;
    }
    interface Holder extends Base<Array<<T>(x: T) => T>> {}
    const holder: Holder = { fns: [] };

    expect(holder.fns!.length).toBe(0);
  });

  test("a declared class's type parameter", () => {
    expect(typeof AmbientBox).toBe("undefined");
  });

  test("a type argument of a declared class's interface", () => {
    expect(typeof AmbientList).toBe("undefined");
  });

  test("the type parameter of a type alias named by a contextual word", () => {
    type as<F extends Array<<T>(x: T) => T>> = F;
    const fns: as<[]> = [];

    expect(fns.length).toBe(0);
  });
});

describe("a generic function type as the first type argument in a template literal type", () => {
  test("an annotation", () => {
    let label: `${Array<<T>(x: T) => T>}` = "list";

    expect(label).toBe("list");
  });

  test("an arrow function's parameter", () => {
    const echo = (label: `${Array<<T>(x: T) => T>}`) => label;

    expect(echo("list")).toBe("list");
  });

  test("a type argument list nested in the substitution", () => {
    let label: `${Map<string, Array<<T>(x: T) => T>>}` = "map";

    expect(label).toBe("map");
  });

  test("text and a second substitution around it", () => {
    let label: `id-${Array<<T>(x: T) => T>}-${number}` = "id-a-1";

    expect(label).toBe("id-a-1");
  });

  test("a template literal type inside another", () => {
    let label: `${`${Array<<T>(x: T) => T>}`}` = "nested";

    expect(label).toBe("nested");
  });

  test("a '<<' that opens no head is still no type", () => {
    const shifted = 1 << 2;
    const text = `${shifted << 1}`;

    expect(text).toBe("8");
  });
});

describe("a generic function type as the first type argument of an asserted type", () => {
  test("a const modifier", () => {
    const fns = [(x) => x] as Array<<const T>(x: T) => T>;

    expect(fns[0](1)).toBe(1);
  });
});
