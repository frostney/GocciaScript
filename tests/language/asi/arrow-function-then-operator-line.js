/*---
description: A line break ends an arrow function before a line that starts with an operator, a call, a member access or a template, since an arrow function is the operand of none of them (ES2026 §12.10.1, §15.3)
features: [arrow-function]
---*/

describe("a line after an arrow function's block body", () => {
  test("that starts with + or - is a statement of its own", () => {
    const seen = [];
    const f = () => {}
    +seen.push("plus")
    const g = async () => {}
    -seen.push("minus")
    expect([typeof f, typeof g, ...seen]).toEqual(["function", "function", "plus", "minus"]);
  });

  test("that starts with / starts with a regular expression", () => {
    const seen = [];
    const f = () => {}
    /[/)]/.test("/") && seen.push("matched")
    const g = () => {}
    /=x/.test("=x") && seen.push("matched =")
    expect([typeof f, typeof g, ...seen]).toEqual(["function", "function", "matched", "matched ="]);
  });

  test("that starts with / does so after a single parameter without parentheses too", () => {
    const seen = [];
    let f, g;
    f = x => {}
    /[/)]/.test("/") && seen.push("assigned")
    g = x => y => { return x + y; }
    /=x/.test("=x") && seen.push("nested")
    const h = () => {
      return x => {}
      /x/.test("x") && seen.push("not reached")
    };
    expect([typeof f, g(1)(2), typeof h(), ...seen]).toEqual(["function", 3, "function", "assigned", "nested"]);
  });

  test("is a statement of its own inside an arrow function's parameter default", () => {
    const f = (a = () => {
      const c = () => {}
      /[)}]/.test("x")
      const d = () => {}
      +1
      let e;
      e = x => {}
      /[)}]/.test("x")
      return 7
    }) => a;
    expect(f()()).toBe(7);
  });

  test("ends a conditional's or an assignment's arrow function too", () => {
    const seen = [];
    let f;
    f = () => {}
    +seen.push("assignment")
    const g = seen ? () => 1 : () => {}
    /x/.test("x") && seen.push("conditional")
    const h = (x) => (y) => { return x + y; }
    -seen.push("nested")
    expect([typeof f, g(), h(1)(2), ...seen]).toEqual(["function", 1, 3, "assignment", "conditional", "nested"]);
  });
});

describe("a class member after a field that is an arrow function with a block body", () => {
  test("is a generator method where the line starts with *", () => {
    class C {
      a = () => { return 1; }
      *m() { yield 2; }
      static b = async () => {}
      *n() { yield 3; }
      #c = () => {}
      *o() { yield typeof this.#c; }
    }
    const c = new C();
    expect([c.a(), ...c.m(), typeof C.b, ...c.n(), ...c.o()]).toEqual([1, 2, "function", 3, "function"]);
  });

  test("is a field or method named in or instanceof", () => {
    class C {
      a = () => {}
      in = 1
      b = () => {}
      instanceof = 2
      c = () => {}
      instanceof
    }
    class D {
      a = () => {}
      in() { return 3; }
    }
    const c = new C();
    expect([Object.keys(c).join(), c.in, c.instanceof, new D().in()]).toEqual(["a,in,b,instanceof,c", 1, undefined, 3]);
  });
});

describe("a line after a concise body that ends in ++ or --", () => {
  test("that starts with ( or [ does not call or index the arrow function", () => {
    let n = 1;
    const seen = [];
    const f = () => n++
    (seen.push("group"))
    const g = () => n--
    [1, 2].forEach((x) => seen.push(x))
    expect([typeof f, typeof g, n, ...seen]).toEqual(["function", "function", 1, "group", 1, 2]);
  });

  test("that starts with a template is a statement of its own", () => {
    let n = 1;
    const f = () => n++
    `${n = 5}`
    expect([typeof f, n]).toEqual(["function", 5]);
  });

  test("is a class member with a computed name where it starts with [", () => {
    let n = 1;
    class C {
      a = () => n++
      ["k"] = 2
    }
    const c = new C();
    expect([Object.keys(c).join(), c.a(), n]).toEqual(["a,k", 1, 2]);
  });

  test("that starts with a binary operator goes on with the body", () => {
    let n = 3;
    const f = () => n++
      * 2
    expect([f(), n]).toEqual([6, 4]);
  });
});

test("an arrow function in parentheses is an operand on the next line", () => {
  const f = (() => {})
    instanceof Function
  const g = (() => "called")
    ()
  expect([f, g]).toEqual([true, "called"]);
});
