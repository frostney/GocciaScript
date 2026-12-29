/*---
description: The body of a class in another class's heritage ends no declaration, and the outer body does, in a scan ahead of the parse
features: [classes, arrow-function, default-parameters, regexp]
---*/

test("a class that extends a class expression", () => {
  const f = (a = () => {
    let n = 0;
    class A extends class B { m() { return 4; } } {}
    /[)}]/.test("}") && n++;
    class C extends (class {} / 2, class {}) {}
    /[)}]/.test("}") && n++;
    return [n, new A().m()];
  }) => a;

  expect(f()()).toEqual([2, 4]);
});
