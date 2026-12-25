/*---
description: A private name spelled get or set names a method or a field, and get or set before a private name makes an accessor
features: [class, class-methods-private, class-fields-private, class-static-methods-private]
---*/

// ES2026 §12.7.1 and §15.7: `#get` is one PrivateIdentifier token, the
// member's name, so no second name can follow it; `get #x() {}` is a getter.

describe("private names spelled get and set", () => {
  test("a private method named #get", () => {
    class C {
      #get() { return 1; }
      read() { return this.#get(); }
    }
    expect(new C().read()).toBe(1);
  });

  test("a private field named #get and one named #set", () => {
    class C {
      #get = 2;
      #set = 3;
      read() { return [this.#get, this.#set]; }
    }
    expect(new C().read()).toEqual([2, 3]);
  });

  test("a static private method named #set", () => {
    class C {
      static #set(v) { return v * 2; }
      static run(v) { return C.#set(v); }
    }
    expect(C.run(4)).toBe(8);
  });

  test("a getter and a setter of a private name", () => {
    class C {
      #value = 0;
      get #x() { return this.#value + 3; }
      set #x(v) { this.#value = v; }
      run() {
        this.#x = 4;
        return this.#x;
      }
    }
    expect(new C().run()).toBe(7);
  });

  test("a static getter of a private name", () => {
    class C {
      static get #x() { return 5; }
      static read() { return C.#x; }
    }
    expect(C.read()).toBe(5);
  });
});
