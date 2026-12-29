/*---
description: >
  Reading a super property in an arrow function calls a getter with the this
  of the enclosing method, constructor, field initializer or static block.
features: [arrow-function, class-fields-public, class-static-block]
---*/

class Parent {
  get label() { return this === undefined ? "undefined" : this.id; }
  get method() { const id = this?.id; return { call(extra) { return [id, this?.id, extra]; } }.call; }
  static get label() { return this === undefined ? "undefined" : this.id; }
}

describe("a super property read in an arrow function", () => {
  test.each([
    ["super.x", class extends Parent { id = 7; read() { return (() => super.label)(); } }, 7],
    ["super[key]", class extends Parent { id = 7; read(key = "label") { return (() => super[key])(); } }, 7],
    ["a nested arrow", class extends Parent { id = 7; read() { return (() => () => super.label)()(); } }, 7],
    ["an arrow that reads this too", class extends Parent { id = 7; read() { return (() => [this.id, super.label])(); } }, [7, 7]],
    ["a parameter default", class extends Parent { id = 7; read(get = () => super.label) { return get(); } }, 7],
    ["super.x?.toFixed()", class extends Parent { id = 7; read() { return (() => super.label?.toFixed(1))(); } }, "7.0"],
    ["a template literal", class extends Parent { id = 7; read() { return (() => `${super.label}`)(); } }, "7"],
    ["a method that reads it outside the arrow too", class extends Parent {
      id = 7;
      read() { return [super.label, (() => super.label)(), super.label]; }
    }, [7, 7, 7]],
    ["a getter", class extends Parent { id = 7; get label2() { return (() => super.label)(); } read() { return this.label2; } }, 7],
    ["a setter", class extends Parent {
      id = 7;
      set target(object) { object.value = (() => super.label)(); }
      read() { const object = {}; this.target = object; return object.value; }
    }, 7],
  ])("%s in a method gets the method's this", (_, Child, expected) => {
    expect(new Child().read()).toEqual(expected);
  });

  test.each([
    ["super.x()", class extends Parent { id = 7; read() { return (() => super.method(1))(); } }, [7, 7, 1]],
    ["super[key]()", class extends Parent { id = 7; read(key = "method") { return (() => super[key](1))(); } }, [7, 7, 1]],
    ["super.x`text`", class extends Parent { id = 7; read() { return (() => super.method`t`)().slice(0, 2); } }, [7, 7]],
  ])("%s gives its getter and the function called the method's this", (_, Child, expected) => {
    expect(new Child().read()).toEqual(expected);
  });

  test("an async arrow keeps the method's this after an await", async () => {
    class Child extends Parent {
      id = 7;
      async read() { await null; return (async () => { await null; return super.label; })(); }
    }
    expect(await new Child().read()).toBe(7);
  });

  test("an async arrow keeps the method's this while its key is awaited", async () => {
    class Child extends Parent { id = 7; async read() { return (async () => super[await Promise.resolve("label")])(); } }
    expect(await new Child().read()).toBe(7);
  });

  test("in a constructor, after super() has run", () => {
    class Child extends Parent {
      constructor() {
        const read = () => super.label;
        expect(read).toThrow(ReferenceError);
        super();
        this.id = 7;
        this.seen = read();
      }
    }
    expect(new Child().seen).toBe(7);
  });

  test("in a field initializer", () => {
    class Child extends Parent {
      id = 7;
      read = () => super.label;
      now = (() => super["label"])();
    }
    const child = new Child();
    const { read } = child;
    expect(read()).toBe(7);
    expect(child.now).toBe(7);
  });

  test("in a static method", () => {
    class Child extends Parent { static id = 8; static read() { return (() => super.label)(); } }
    expect(Child.read()).toBe(8);
  });

  test("in a static field, whatever this the arrow is called with", () => {
    class Child extends Parent { static id = 8; static read = () => super.label; }
    expect(Child.read.call({ id: 1 })).toBe(8);
  });

  test("in a static block", () => {
    let read = null;
    class Child extends Parent { static id = 8; static { read = () => super.label; } }
    expect(read()).toBe(8);
  });

  test("in an object literal's method", () => {
    const base = { get label() { return this.id; } };
    const object = { __proto__: base, id: 9, read() { return (() => super.label)(); } };
    expect(object.read()).toBe(9);
    expect(object.read.call({ id: 10 })).toBe(10);
  });

  test("a primitive this stays a primitive", () => {
    const base = { get kind() { "use strict"; return typeof this; } };
    const object = { __proto__: base, read() { "use strict"; return (() => super.kind)(); } };
    expect(object.read.call(3)).toBe("number");
    expect(object.read.call(undefined)).toBe("undefined");
  });

  test("a computed key is converted once, after the prototype is read", () => {
    let conversions = 0;
    const first = { get p() { return this.id; } };
    const second = { p: "wrong" };
    const object = { __proto__: first, id: 9, read(key) { return (() => super[key])(); } };
    const key = { toString() { conversions++; Object.setPrototypeOf(object, second); return "p"; } };
    expect(object.read(key)).toBe(9);
    expect(conversions).toBe(1);
  });

  test("throws a TypeError when the home object has no prototype", () => {
    const object = { __proto__: null, read() { return (() => super.label)(); } };
    expect(() => object.read()).toThrow(TypeError);
  });

  test("keeps its receiver while the key's conversion allocates", () => {
    class Child extends Parent {
      constructor(id) { super(); this.id = id; }
      read() {
        const key = { toString() { return Array.from({ length: 2000 }, (_, i) => "part" + i).length && "label"; } };
        return [1].map(() => super[key])[0];
      }
    }
    expect(Array.from({ length: 50 }, (_, i) => new Child("id" + i).read())).toEqual(Array.from({ length: 50 }, (_, i) => "id" + i));
  });

  test("in a loop that runs often", () => {
    class Child extends Parent {
      constructor(id) { super(); this.id = id; }
      read() { return [1].map(() => super.label)[0]; }
    }
    let sum = 0;
    for (const id of Array.from({ length: 2000 }, (_, i) => i)) sum += new Child(id).read();
    expect(sum).toBe(1999000);
  });
});
