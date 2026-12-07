/*---
description: TypeScript non-null, as and satisfies assertions on member destructuring targets with defaults are erased
features: [types-as-comments, destructuring, class-fields-private]
---*/

describe("type assertions on private member destructuring targets with defaults", () => {
  test("non-null assertion on private member target uses default when absent", () => {
    class Box {
      #x: number | undefined = 0;

      run() {
        [this.#x! = 1] = [];
        return this.#x;
      }
    }

    expect(new Box().run()).toBe(1);
  });

  test("non-null assertion on private member target uses source value when present", () => {
    class Box {
      #x: number | undefined = 0;

      run() {
        [this.#x! = 1] = [7];
        return this.#x;
      }
    }

    expect(new Box().run()).toBe(7);
  });

  test("parenthesized as assertion on private member target uses default when absent", () => {
    class Box {
      #x: number | undefined = 0;

      run() {
        [(this.#x as number) = 2] = [];
        return this.#x;
      }
    }

    expect(new Box().run()).toBe(2);
  });

  test("parenthesized as assertion on private member target uses source value when present", () => {
    class Box {
      #x: number | undefined = 0;

      run() {
        [(this.#x as number) = 2] = [9];
        return this.#x;
      }
    }

    expect(new Box().run()).toBe(9);
  });

  test("as assertion without parentheses on private member target uses default when absent", () => {
    class Box {
      #x: number | undefined = 0;

      run() {
        [this.#x as number = 2] = [];
        return this.#x;
      }
    }

    expect(new Box().run()).toBe(2);
  });

  test("satisfies assertion without parentheses on private member target uses default when absent", () => {
    class Box {
      #x: number | undefined = 0;

      run() {
        [this.#x satisfies number = 1] = [];
        return this.#x;
      }
    }

    expect(new Box().run()).toBe(1);
  });

  test("non-null assertion on private member target in object destructuring", () => {
    class Box {
      #x: number | undefined = 0;

      run() {
        ({ a: this.#x! = 3 } = {});
        return this.#x;
      }
    }

    expect(new Box().run()).toBe(3);
  });

  test("parenthesized as assertion on private member target in object destructuring", () => {
    class Box {
      #x: number | undefined = 0;

      run() {
        ({ a: (this.#x as number) = 4 } = {});
        return this.#x;
      }
    }

    expect(new Box().run()).toBe(4);
  });
});

describe("type assertions on public member destructuring targets with defaults", () => {
  test("public member target with a non-null assertion uses the default when the element is absent", () => {
    class Box {
      x: number | undefined = 0;

      run() {
        [this.x! = 5] = [];
        return this.x;
      }
    }

    expect(new Box().run()).toBe(5);
  });

  test("public member target with a parenthesized as assertion uses the default when the element is absent", () => {
    class Box {
      x: number | undefined = 0;

      run() {
        [(this.x as number) = 6] = [];
        return this.x;
      }
    }

    expect(new Box().run()).toBe(6);
  });
});
