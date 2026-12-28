/*---
description: An optional call takes type arguments after its `?.`, anywhere in a chain, and they are erased
features: [types-as-comments]
---*/

const id = (v: any): any => v;
// An ambient class is erased whole; its head is read as TypeScript reads it.
declare class C extends id?.<<T>(x: T) => T>(1) {}
declare class D extends id?.<string>(1) {}
const o: any = { f: id, g: { h: id }, n: null };

describe("an optional call's type arguments", () => {
  test("after a name, a member and inside a longer chain", () => {
    expect(id?.<string>(1)).toBe(1);
    expect(o.f?.<string>(2)).toBe(2);
    expect(o.g?.h?.<string>(3)).toBe(3);
    expect(o.g.h?.<string>(4).toString().length).toBe(1);
    expect(o.f?.<string>(id)?.<number>(5)).toBe(5);
    expect(o["f"]?.<string, number>(6)).toBe(6);
    expect((o.f)?.<string>(7)).toBe(7);
  });

  test("a generic function type straight after the '<'", () => {
    expect(id?.<<T>(x: T) => T>(8)).toBe(8);
  });

  test("after a value's own type arguments", () => {
    expect(id<string>?.<number>(4)).toBe(4);
    expect(id<string>?.<<T>(x: T) => T>(5)).toBe(5);
  });

  test("across line breaks", () => {
    expect(id?.<string>
      (9)).toBe(9);
    expect(id?.
      <string>(10)).toBe(10);
  });

  test("a chain that short-circuits does not evaluate the arguments", () => {
    let calls = 0;
    const count = () => ++calls;
    expect(o.n?.<string>(count())).toBe(undefined);
    expect(o.n?.g.h?.<string>(count())).toBe(undefined);
    expect(calls).toBe(0);
  });

  test("on a private member and on super", () => {
    class K {
      #m = (v: any) => v;
      run() { return this.#m?.<string>(11); }
    }
    class A { m(v: any) { return v; } }
    class B extends A { run() { return super.m?.<string>(12); } }
    expect(new K().run()).toBe(11);
    expect(new B().run()).toBe(12);
  });

  test("where an expression ends early: an arrow body, a conditional, a default", () => {
    const q: any = 1;
    const body = (x: number) => o.f?.<number>(x);
    const typed = (x: number): number => o.f?.<number>(x);
    const consequent = q ? o.f?.<string>(15) : 0;
    const arrows = q ? (x: any): any => o.f?.<string>(x) : (y: any): any => o.f?.<number>(y);
    const fallback = (x = o.f?.<string>(17), y = id?.<number>(18)) => [x, y];
    const generic = <T,>(x: T = o.f?.<T>(19)) => x;
    expect(body(13)).toBe(13);
    expect(typed(14)).toBe(14);
    expect(consequent).toBe(15);
    expect(arrows(16)).toBe(16);
    expect(fallback()).toEqual([17, 18]);
    expect(generic()).toBe(19);
  });

  test("an ambient class's heritage takes the list, one that opens with << too", () => {
    expect(typeof C).toBe("undefined");
    expect(typeof D).toBe("undefined");
  });
});
