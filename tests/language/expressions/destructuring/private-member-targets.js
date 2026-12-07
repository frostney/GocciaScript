/*---
description: Destructuring assignment into private member targets, with and without default values
features: [destructuring, class-fields-private, class-methods-private, class-static-fields-private, for-of, async-await]
---*/

describe("private member destructuring targets with defaults", () => {
  test("uses default in array destructuring when source element is absent", () => {
    class Box {
      #x = 0;

      run() {
        [this.#x = 1] = [];
        return this.#x;
      }
    }

    expect(new Box().run()).toBe(1);
  });

  test("uses source value in array destructuring and skips default when present", () => {
    let defaultCalls = 0;
    const fallback = () => {
      defaultCalls++;
      return 1;
    };

    class Box {
      #x = 0;

      run() {
        [this.#x = fallback()] = [7];
        return this.#x;
      }
    }

    expect(new Box().run()).toBe(7);
    expect(defaultCalls).toBe(0);
  });

  test("uses default in array destructuring when source element is undefined", () => {
    class Box {
      #x = 0;

      run() {
        [this.#x = 1] = [undefined];
        return this.#x;
      }
    }

    expect(new Box().run()).toBe(1);
  });

  test("keeps null in array destructuring without evaluating default", () => {
    let defaultCalls = 0;
    const fallback = () => {
      defaultCalls++;
      return 1;
    };

    class Box {
      #x = 0;

      run() {
        [this.#x = fallback()] = [null];
        return this.#x;
      }
    }

    expect(new Box().run()).toBe(null);
    expect(defaultCalls).toBe(0);
  });

  test("uses default in object destructuring when property is absent", () => {
    class Box {
      #x = 0;

      run() {
        ({ a: this.#x = 2 } = {});
        return this.#x;
      }
    }

    expect(new Box().run()).toBe(2);
  });

  test("uses source value in object destructuring and skips default when present", () => {
    let defaultCalls = 0;
    const fallback = () => {
      defaultCalls++;
      return 2;
    };

    class Box {
      #x = 0;

      run() {
        ({ a: this.#x = fallback() } = { a: 8 });
        return this.#x;
      }
    }

    expect(new Box().run()).toBe(8);
    expect(defaultCalls).toBe(0);
  });

  test("uses default in object destructuring when property is undefined", () => {
    class Box {
      #x = 0;

      run() {
        ({ a: this.#x = 2 } = { a: undefined });
        return this.#x;
      }
    }

    expect(new Box().run()).toBe(2);
  });

  test("keeps null in object destructuring without evaluating default", () => {
    let defaultCalls = 0;
    const fallback = () => {
      defaultCalls++;
      return 2;
    };

    class Box {
      #x = 0;

      run() {
        ({ a: this.#x = fallback() } = { a: null });
        return this.#x;
      }
    }

    expect(new Box().run()).toBe(null);
    expect(defaultCalls).toBe(0);
  });

  test("assigns default to another instance as receiver", () => {
    class Box {
      #x = 0;

      run(other) {
        [other.#x = 6] = [];
        return [this.#x, other.#x];
      }
    }

    const first = new Box();
    const second = new Box();
    expect(first.run(second)).toEqual([0, 6]);
  });

  test("assigns default to a static private field when absent", () => {
    class Box {
      static #s = 0;

      static run() {
        [Box.#s = 4] = [];
        return Box.#s;
      }
    }

    expect(Box.run()).toBe(4);
  });

  test("assigns source value to a static private field when present", () => {
    class Box {
      static #s = 0;

      static run() {
        [Box.#s = 4] = [12];
        return Box.#s;
      }
    }

    expect(Box.run()).toBe(12);
  });

  test("invokes private setter with default value when absent", () => {
    const seen = [];

    class Box {
      set #x(value) {
        seen.push(value);
      }

      run() {
        [this.#x = 15] = [];
      }
    }

    new Box().run();
    expect(seen).toEqual([15]);
  });

  test("invokes private setter with source value when present", () => {
    const seen = [];
    let defaultCalls = 0;

    class Box {
      set #x(value) {
        seen.push(value);
      }

      run() {
        ({ a: this.#x = (++defaultCalls, 15) } = { a: 21 });
      }
    }

    new Box().run();
    expect(seen).toEqual([21]);
    expect(defaultCalls).toBe(0);
  });

  test("throws TypeError for a getter-only private accessor with default", () => {
    class Box {
      get #x() {
        return 1;
      }

      run() {
        [this.#x = 2] = [];
      }
    }

    expect(() => new Box().run()).toThrow(TypeError);
  });

  test("throws TypeError for a private method target with default", () => {
    class Box {
      #m() {
        return 1;
      }

      run() {
        [this.#m = 2] = [];
      }
    }

    expect(() => new Box().run()).toThrow(TypeError);
  });

  test("throws TypeError when receiver lacks the private field", () => {
    const order = [];

    class Box {
      #x = 0;

      run(other) {
        [(order.push("base"), other).#x = (order.push("default"), 2)] = [];
      }
    }

    expect(() => new Box().run({})).toThrow(TypeError);
    expect(order).toEqual(["base", "default"]);
  });

  test("assigns nested array pattern target with private member default", () => {
    class Box {
      #x = 0;

      run() {
        [[this.#x = 9]] = [[]];
        return this.#x;
      }
    }

    expect(new Box().run()).toBe(9);
  });

  test("assigns nested object pattern target inside array pattern with private member default", () => {
    class Box {
      #x = 0;

      run() {
        [{ a: this.#x = 5 } = {}] = [];
        return this.#x;
      }
    }

    expect(new Box().run()).toBe(5);
  });

  test("assigns private member default in a for-of loop head", () => {
    const history = [];

    class Box {
      #x = 0;

      run() {
        for ([this.#x = 3] of [[], [10], [undefined]]) {
          history.push(this.#x);
        }
      }
    }

    new Box().run();
    expect(history).toEqual([3, 10, 3]);
  });

  test("assigns private member default in a for-await-of loop head", async () => {
    const history = [];

    class Box {
      #x = 0;

      async run() {
        for await ([this.#x = 3] of [[], [10], [undefined]]) {
          history.push(this.#x);
        }
      }
    }

    await new Box().run();
    expect(history).toEqual([3, 10, 3]);
  });

  test("accepts parenthesized private member target with default in array pattern", () => {
    class Box {
      #x = 0;

      run() {
        [(this.#x) = 1] = [];
        return this.#x;
      }
    }

    expect(new Box().run()).toBe(1);
  });

  test("accepts parenthesized private member target with default in object pattern", () => {
    class Box {
      #x = 0;

      run() {
        ({ a: (this.#x) = 2 } = {});
        return this.#x;
      }
    }

    expect(new Box().run()).toBe(2);
  });

  test("accepts parenthesized optional chain receiver before private member default", () => {
    class Box {
      #x = 0;

      run(wrapper) {
        [(wrapper?.instance).#x = 5] = [];
        return this.#x;
      }
    }

    const box = new Box();
    expect(box.run({ instance: box })).toBe(5);
  });

  test("evaluates receiver before iterator next, default, and setter in array destructuring", () => {
    const order = [];

    class Box {
      set #x(value) {
        order.push(`set:${value}`);
      }

      run() {
        const iterable = {
          [Symbol.iterator]() {
            return {
              next() {
                order.push("next");
                return { value: undefined, done: false };
              },
              return() {
                order.push("return");
                return {};
              },
            };
          },
        };

        [(order.push("base"), this).#x = (order.push("default"), 42)] = iterable;
      }
    }

    new Box().run();
    expect(order).toEqual(["base", "next", "default", "set:42", "return"]);
  });

  test("evaluates receiver before iterator next and setter when array element is defined", () => {
    const order = [];

    class Box {
      set #x(value) {
        order.push(`set:${value}`);
      }

      run() {
        const iterable = {
          [Symbol.iterator]() {
            return {
              next() {
                order.push("next");
                return { value: 7, done: false };
              },
              return() {
                order.push("return");
                return {};
              },
            };
          },
        };

        [(order.push("base"), this).#x = (order.push("default"), 42)] = iterable;
      }
    }

    new Box().run();
    expect(order).toEqual(["base", "next", "set:7", "return"]);
  });

  test("evaluates key, receiver, source getter, default, and setter in object destructuring", () => {
    const order = [];

    class Box {
      set #x(value) {
        order.push(`set:${value}`);
      }

      run() {
        const source = {
          get a() {
            order.push("get");
            return undefined;
          },
        };

        ({ [(order.push("key"), "a")]: (order.push("base"), this).#x = (order.push("default"), 99) } = source);
      }
    }

    new Box().run();
    expect(order).toEqual(["key", "base", "get", "default", "set:99"]);
  });

  test("evaluates key, receiver, source getter, and setter when object property is defined", () => {
    const order = [];

    class Box {
      set #x(value) {
        order.push(`set:${value}`);
      }

      run() {
        const source = {
          get a() {
            order.push("get");
            return 7;
          },
        };

        ({ [(order.push("key"), "a")]: (order.push("base"), this).#x = (order.push("default"), 99) } = source);
      }
    }

    new Box().run();
    expect(order).toEqual(["key", "base", "get", "set:7"]);
  });

  test("assigns private member default from inside a nested arrow function", () => {
    class Box {
      #x = 0;

      run() {
        const apply = () => {
          [this.#x = 11] = [];
        };
        apply();
        return this.#x;
      }
    }

    expect(new Box().run()).toBe(11);
  });

  test("does not name an anonymous default function assigned to a private member in array destructuring", () => {
    class Box {
      #f = null;

      run() {
        [this.#f = () => {}] = [];
        return this.#f.name;
      }
    }

    expect(new Box().run()).toBe("");
  });

  test("does not name an anonymous default function assigned to a private member in object destructuring", () => {
    class Box {
      #f = null;

      run() {
        ({ a: this.#f = () => {} } = {});
        return this.#f.name;
      }
    }

    expect(new Box().run()).toBe("");
  });
});

describe("private member destructuring targets without defaults", () => {
  test("assigns array rest target to a private member", () => {
    class Box {
      #x = null;

      run() {
        [...this.#x] = [1, 2];
        return this.#x;
      }
    }

    expect(new Box().run()).toEqual([1, 2]);
  });

  test("assigns object rest target to a private member", () => {
    class Box {
      #x = null;

      run() {
        ({ ...this.#x } = { a: 1, b: 2 });
        return this.#x;
      }
    }

    expect(new Box().run()).toEqual({ a: 1, b: 2 });
  });

  test("assigns bare private member target in array destructuring", () => {
    class Box {
      #x = 0;

      run() {
        [this.#x] = [5];
        return this.#x;
      }
    }

    expect(new Box().run()).toBe(5);
  });

  test("assigns bare private member target in object destructuring", () => {
    class Box {
      #x = 0;

      run() {
        ({ a: this.#x } = { a: 8 });
        return this.#x;
      }
    }

    expect(new Box().run()).toBe(8);
  });
});
