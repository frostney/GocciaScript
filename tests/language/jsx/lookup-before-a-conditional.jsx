/*---
description: A lookup in a member's value, after an object literal, a name such as `set`, `get` or `readonly`, or a line break, is no member's name, so a `?` after it is a conditional's and the elements in its branches are elements
features: [jsx]
---*/

const createElement = (tag) => [tag];
const k = "k";
const set = { k: 1 };
const get = { k: 1 };
const readonly = [1];

// prettier-ignore
test("in an object literal's property value", () => {
  const o = {
    a: { k: 1 }[k] ? <a /> : <b />,
    b: set[k] ? <a /> : <b />,
    c: readonly[0] ? <a /> : <b />,
    d: set
      [k] ? <a /> : <b />,
  };
  expect([o.a, o.b, o.c, o.d]).toEqual([["a"], ["a"], ["a"], ["a"]]);
});

// prettier-ignore
test("in a class field's value, on its line and the next", () => {
  class C {
    x = get[k] ? <a /> : <b />;
    y = set
      [k] ? <a /> : <b />
  }
  const c = new C();
  expect([c.x, c.y]).toEqual([["a"], ["a"]]);
});

// prettier-ignore
test("in a class field's value that goes on with instanceof on the next line", () => {
  class C {
    x = set
      instanceof Object && set[k] ? <a /> : <b />;
  }
  expect(new C().x).toEqual(["a"]);
});

// prettier-ignore
test("in an attribute's object literal", () => {
  const e = <w style={{ icon: set[k] ? <a /> : <b /> }} />;
  expect(e).toEqual(["w"]);
});
