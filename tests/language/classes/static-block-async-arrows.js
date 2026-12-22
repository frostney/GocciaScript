/*---
description: An async arrow function in a class static block has an await of its own
features: [class-static-block, async-await]
---*/

describe("await in an async arrow function in a class static block", () => {
  test("awaits in a block body", async () => {
    class Box {
      static read;
      static {
        Box.read = async () => {
          await 1;
          return "ok";
        };
      }
    }

    expect(await Box.read()).toBe("ok");
  });

  test("awaits in an expression body", async () => {
    class Box {
      static read;
      static {
        Box.read = async (value) => (await value) + 1;
      }
    }

    expect(await Box.read(Promise.resolve(2))).toBe(3);
  });

  test("awaits when nested in a plain arrow", async () => {
    class Box {
      static make;
      static {
        Box.make = (value) => async () => await value;
      }
    }

    expect(await Box.make(Promise.resolve("inner"))()).toBe("inner");
  });

  test("awaits when nested in another async arrow", async () => {
    class Box {
      static read;
      static {
        Box.read = async () => {
          const inner = async () => await Promise.resolve(4);
          return (await inner()) * 2;
        };
      }
    }

    expect(await Box.read()).toBe(8);
  });

  test("awaits in an async arrow that is a parameter's default value", async () => {
    class Box {
      static read;
      static {
        Box.read = (load = async () => await Promise.resolve("default")) => load();
      }
    }

    expect(await Box.read()).toBe("default");
  });

  test("hands out an async reader of a private field", async () => {
    let readSecret;

    class Vault {
      #secret;
      constructor(secret) {
        this.#secret = secret;
      }
      static {
        readSecret = async (vault) => (await vault).#secret;
      }
    }

    expect(await readSecret(Promise.resolve(new Vault("key")))).toBe("key");
  });

  test("binds this to the class across the await", async () => {
    class Box {
      static label = "box";
      static read;
      static {
        this.read = async () => {
          await null;
          return this.label;
        };
      }
    }

    expect(await Box.read()).toBe("box");
  });

  test("iterates with for await", async () => {
    class Box {
      static sum;
      static {
        Box.sum = async (values) => {
          let total = 0;
          for await (const value of values) total = total + (await value);
          return total;
        };
      }
    }

    expect(await Box.sum([Promise.resolve(1), 2, Promise.resolve(3)])).toBe(6);
  });

  test("awaits in the heritage and a computed key of a class inside it", async () => {
    class Outer {
      static make;
      static {
        Outer.make = async (base, key) => {
          class Inner extends (await base) {
            [await key]() {
              return "named";
            }
          }
          return new Inner();
        };
      }
    }
    class Base {}

    const made = await Outer.make(Promise.resolve(Base), Promise.resolve("run"));

    expect(made instanceof Base).toBe(true);
    expect(made.run()).toBe("named");
  });

  test("awaits when the class is itself inside an async arrow", async () => {
    const build = async () => {
      class Box {
        static read;
        static {
          Box.read = async () => await Promise.resolve("deep");
        }
      }
      return Box.read();
    };

    expect(await build()).toBe("deep");
  });

  test("accepts await in the methods and fields of a class in the arrow's parameters", async () => {
    class Box {
      static read;
      static {
        Box.read = async (
          Inner = class {
            later = async () => await Promise.resolve("field");
            async read() {
              return await Promise.resolve("method");
            }
          },
        ) => {
          const inner = new Inner();
          return [await inner.read(), await inner.later()];
        };
      }
    }

    expect(await Box.read()).toEqual(["method", "field"]);
  });

  test("rejects the arrow's promise when the awaited promise rejects", async () => {
    class Box {
      static read;
      static {
        Box.read = async () => await Promise.reject(new TypeError("refused"));
      }
    }

    await expect(Box.read()).rejects.toThrow(TypeError);
  });
});
