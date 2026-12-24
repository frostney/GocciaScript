/*---
description: Multi-argument type syntax and typed JSX elements inside arrow function parameter defaults in .tsx
features: [jsx, types-as-comments, arrow-function, default-parameters]
---*/

const createElement = (tag, props, ...children) => ({ tag, props, children });
const Box = (props) => props;

describe("multi-argument type syntax in arrow parameter defaults in .tsx", () => {
  const a = true;
  const b = 1;
  const c = 4;
  const d = 2;
  const e = 3;
  const f = (x: unknown) => x;

  test("issue #2833 primary forms in .tsx", async () => {
    expect(((q = new Map<string, number>()) => q)() instanceof Map).toBe(true);
    expect(((q = f<string, number>(1)) => q)()).toBe(1);
    expect(((q = b as Map<string, number>) => q)()).toBe(1);
    expect(((q = b satisfies Record<string, number>) => q)()).toBe(1);
    expect(((q = (b): Map<string, number> => d) => q)()(0)).toBe(2);
    expect(((q = a ? (b, c): Map<string, number> => d : e) => q)()(0, 1)).toBe(2);
    expect(((q = (b): Promise<Map<string, number>> => d) => q)()(0)).toBe(2);
    expect(((q = (b): Record<string, number> | null => d) => q)()(0)).toBe(2);
    expect(((q = (b): Map<string, number> => d, z = 1) => q)()(0)).toBe(2);
    expect(((p, q = a ? (b): Map<string, number> => d : e) => q)(0)(0)).toBe(2);
    expect((await (async (q = (b): Map<string, number> => d) => q)())(0)).toBe(2);
  });

  test("issue #2833 control forms in .tsx", async () => {
    expect(((q = a ? (b): Array<number> => d : e) => q)()(0)).toBe(2);
    expect(((q = a ? (b): [string, number] => d : e) => q)()(0)).toBe(2);
    expect(((q = a ? (b): { x: string, y: number } => d : e) => q)()(0)).toBe(2);
    expect(((q = a ? (b): (x: string, y: number) => void => d : e) => q)()(0)).toBe(2);
    expect(((q = a ? (b: Map<string, number>) => d : e) => q)()(0)).toBe(2);
    expect(((q: Map<string, number> = b) => q)()).toBe(1);
    expect(((q = ((b): Map<string, number> => d)) => q)()(0)).toBe(2);
    expect(((q = [(b): Map<string, number> => d]) => q)()[0](0)).toBe(2);
    expect((({ q = a ? (b): Map<string, number> => d : e }) => q)({})(0)).toBe(2);
    const [q = a ? (b): Map<string, number> => d : e] = [];
    expect(q(0)).toBe(2);
    const r = a ? (b): Map<string, number> => d : e;
    expect(r(0)).toBe(2);
    class C {
      m(q = (b): Map<string, number> => d) {
        return q;
      }
    }
    expect(new C().m()(0)).toBe(2);
    const o = {
      m(q = (b): Map<string, number> => d) {
        return q;
      },
    };
    expect(o.m()(0)).toBe(2);
    const fn = ((q = async (b): Promise<[string, number]> => d) => q)();
    expect(await fn(0)).toBe(2);
  });

  test("JSX element with two type arguments inside an arrow parameter default", () => {
    const fn = (el = <Box<string, number> v={1} />) => el;

    expect(fn().tag).toBe(Box);
    expect(fn().props).toEqual({ v: 1 });
  });

  test("generic arrow and comparisons in arrow defaults in .tsx", () => {
    const fn1 = ((q = <T, U>(x: T, y: U) => x) => q)();
    const fn2 = (q = a < b, z = c > d) => [q, z];
    const fn3 = (q = a < b, z = c > (d)) => [q, z];

    expect(fn1(7, 8)).toBe(7);
    expect(fn2()).toEqual([false, true]);
    expect(fn3()).toEqual([false, true]);
  });
});
