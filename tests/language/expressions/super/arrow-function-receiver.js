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
  test("in a method", () => {
    class Child extends Parent {
      id = 7;
      dot() { return (() => super.label)(); }
      computed(key) { return (() => super[key])(); }
      nested() { return (() => () => super.label)()(); }
      withThis() { return (() => [this.id, super.label])(); }
      parameter(read = () => super.label) { return read(); }
      optional() { return (() => super.label?.toFixed(1))(); }
      template() { return (() => `${super.label}`)(); }
      both() { return [super.label, (() => super.label)(), super.label]; }
    }
    const child = new Child();
    expect(child.dot()).toBe(7);
    expect(child.computed("label")).toBe(7);
    expect(child.nested()).toBe(7);
    expect(child.withThis()).toEqual([7, 7]);
    expect(child.parameter()).toBe(7);
    expect(child.optional()).toBe("7.0");
    expect(child.template()).toBe("7");
    expect(child.both()).toEqual([7, 7, 7]);
  });

  test("a getter that gives the function to call", () => {
    class Child extends Parent {
      id = 7;
      dot() { return (() => super.method(1))(); }
      computed(key) { return (() => super[key](2))(); }
      tag() { return (() => super.method`t`)().slice(0, 2); }
    }
    const child = new Child();
    expect(child.dot()).toEqual([7, 7, 1]);
    expect(child.computed("method")).toEqual([7, 7, 2]);
    expect(child.tag()).toEqual([7, 7]);
  });

  test("in a getter, a setter and an async method", async () => {
    class Child extends Parent {
      id = 7;
      get read() { return (() => super.label)(); }
      set write(target) { target.value = (() => super.label)(); }
      async later() { await null; return (async () => { await null; return super.label; })(); }
      async laterKey() { return (async () => super[await Promise.resolve("label")])(); }
    }
    const child = new Child();
    const target = {};
    child.write = target;
    expect(child.read).toBe(7);
    expect(target.value).toBe(7);
    expect(await child.later()).toBe(7);
    expect(await child.laterKey()).toBe(7);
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

  test("in a static method, a static field and a static block", () => {
    let fromBlock = null;
    class Child extends Parent {
      static id = 8;
      static method() { return (() => super.label)(); }
      static read = () => super.label;
      static { fromBlock = (() => super.label)(); }
    }
    expect(Child.method()).toBe(8);
    // an arrow ignores the this it is called with
    expect(Child.read.call({ id: 1 })).toBe(8);
    expect(fromBlock).toBe(8);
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
