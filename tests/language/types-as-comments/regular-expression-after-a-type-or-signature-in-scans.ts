/*---
description: A / after a type's or a signature's last token, or inside a type's expression, starts a regular expression in a scan ahead where the parse reads one
features: [types-as-comments, arrow-function, default-parameters, async-functions, regexp, classes]
---*/

describe("regular expressions beside types, inside an arrow function's parameter default", () => {
  test("after a class whose type arguments hold a function type", async () => {
    const f = (a = async () => {
      class C {}
      class B extends C<() => void> {}
      return [(await /[)}]/).source, new B() instanceof C];
    }) => a;

    expect(await f()()).toEqual(["[)}]", true]);
  });

  test("in the extends clause of an ambient class", () => {
    const f = (a = () => {
      declare class A extends mixin(() => { if (1) /[)}]/.test(""); }) {}
      return 5;
    }) => a;

    expect(f()()).toBe(5);
  });

  test("in a computed name in an object type", () => {
    const f = (a = () => {
      let x: { [/[\]})]/.source]: number } | number = 5;
      return x;
    }) => a;

    expect(f()()).toBe(5);
  });

  test("after a method's overload signatures", () => {
    const f = (a = () => {
      class A {
        m(x: string): (string);
        m(x: number): { a: 1 };
        m(x: any) { if (x) /[)}]/.test(""); return x; }
      }
      return new A().m(3);
    }) => a;

    expect(f()()).toBe(3);
  });
});
