/*---
description: A line that starts with a private name starts a class member under ASI, whatever the line before it ends with
features: [automatic-semicolon-insertion, class, class-fields-public, class-fields-private, class-methods-private]
---*/

// ES2026 §13.3: a private name follows `.` or `?.` in a member expression, so
// it is an offending token after an initializer and §12.10 inserts a semicolon.

describe("private members after an initializer under ASI", () => {
  test("a private field after a private field", () => {
    class C {
      #a = 4
      #b = 5
      sum() {
        return this.#a + this.#b
      }
    }
    expect(new C().sum()).toBe(9);
  });

  test("a private method or field after each kind of initializer", () => {
    const outer = { value: 1, list: [2], call: () => 3 };
    class C {
      a = outer.value
      #one() { return 10 }
      b = outer.list[0]
      #two = 20
      c = outer.call()
      #three = 30
      d = () => 4
      #four() { return 40 }
      e = `${5}`
      #five = 50
      f = { g: 6 }
      #six = 60
      static h = [7]
      #seven = 70
      all() {
        return [this.a, this.b, this.c, this.d(), this.e, this.f.g, C.h[0],
          this.#one(), this.#two, this.#three, this.#four(), this.#five,
          this.#six, this.#seven]
      }
    }
    expect(new C().all()).toEqual([1, 2, 3, 4, "5", 6, 7, 10, 20, 30, 40, 50, 60, 70]);
  });

  test("a brand check on the line after a statement", () => {
    class C {
      #a = 1
      static has(value) {
        let seen = value
        #a in value ? seen = "branded" : seen = "plain"
        return seen
      }
    }
    expect(C.has(new C())).toBe("branded");
    expect(C.has({})).toBe("plain");
  });
});
