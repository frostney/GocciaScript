/*---
description: An element after a member or class named as or satisfies is an element, not part of a type
features: [jsx]
---*/

const createElement = (tag, props, ...children) => ({ tag, children });

describe("an element in", () => {
  test("a default parameter of a static method named as", () => {
    class A {
      static as(x = <p />) {
        return x.tag;
      }
    }
    expect(A.as()).toBe("p");
  });

  test("a default parameter of an async method named satisfies", async () => {
    const o = {
      async satisfies(x = <p>text</p>) {
        return x.tag;
      },
    };
    expect(await o.satisfies()).toBe("p");
  });

  test("a default parameter of a setter named as", () => {
    let seen;
    const o = {
      set as([x = <p />]) {
        seen = x.tag;
      },
    };
    o.as = [];
    expect(seen).toBe("p");
  });

  test("the body of a class named as", () => {
    class as {
      static el = <p />;
    }
    expect(as.el.tag).toBe("p");
  });

  test("the arguments of a superclass call to as", () => {
    const as = (el) => class { static tag = el.tag; };
    class A extends as(<p />) {}
    expect(A.tag).toBe("p");
  });
});
