/*---
description: Statement-leading yield followed by a regular expression literal in generators
features: [generators, async-generators, regexp]
---*/

describe("statement-leading yield with regular expression literals", () => {
  test("yields a regular expression literal in an object generator method", () => {
    const obj = {
      *gen() {
        yield /x/;
      },
    };
    const { value, done } = obj.gen().next();
    expect(done).toBe(false);
    expect(value instanceof RegExp).toBe(true);
    expect(value.source).toBe("x");
    expect(value.flags).toBe("");
  });

  test("yields a regular expression literal with flags", () => {
    const obj = {
      *gen() {
        yield /abc/gi;
      },
    };
    const { value } = obj.gen().next();
    expect(value instanceof RegExp).toBe(true);
    expect(value.source).toBe("abc");
    expect(value.flags).toBe("gi");
  });

  test("yields a regular expression literal starting with equals", () => {
    const obj = {
      *gen() {
        yield /=a/;
      },
    };
    const { value } = obj.gen().next();
    expect(value instanceof RegExp).toBe(true);
    expect(value.source).toBe("=a");
  });

  test("yields member access on a regular expression literal", () => {
    const obj = {
      *gen() {
        yield /x/.source;
      },
    };
    expect(obj.gen().next().value).toBe("x");
  });

  test("yields a method call on a flagged regular expression literal", () => {
    const obj = {
      *gen() {
        yield /hello/i.test("HELLO");
      },
    };
    expect(obj.gen().next().value).toBe(true);
  });

  test("yields a regular expression literal in a class generator method", () => {
    class PatternSource {
      *gen() {
        yield /class-method/m;
      }
    }
    const { value } = new PatternSource().gen().next();
    expect(value instanceof RegExp).toBe(true);
    expect(value.source).toBe("class-method");
    expect(value.flags).toBe("m");
  });

  test("yields a regular expression literal in a static class generator method", () => {
    class PatternSource {
      static *gen() {
        yield /static-method/g;
      }
    }
    const { value } = PatternSource.gen().next();
    expect(value instanceof RegExp).toBe(true);
    expect(value.source).toBe("static-method");
    expect(value.flags).toBe("g");
  });

  test("yields a regular expression literal in a private class generator method", () => {
    class PatternSource {
      *#gen() {
        yield /private-method/i;
      }
      read() {
        return this.#gen().next().value;
      }
    }
    const value = new PatternSource().read();
    expect(value instanceof RegExp).toBe(true);
    expect(value.source).toBe("private-method");
    expect(value.flags).toBe("i");
  });

  test("yields a regular expression literal in an object async generator method", async () => {
    const obj = {
      async *gen() {
        yield /async-obj/i;
      },
    };
    const { value, done } = await obj.gen().next();
    expect(done).toBe(false);
    expect(value instanceof RegExp).toBe(true);
    expect(value.source).toBe("async-obj");
    expect(value.flags).toBe("i");
  });

  test("yields a regular expression literal in a class async generator method", async () => {
    class AsyncPatternSource {
      async *gen() {
        yield /async-class/.source;
      }
    }
    const { value } = await new AsyncPatternSource().gen().next();
    expect(value).toBe("async-class");
  });

  test("yields a regular expression literal inside a block statement", () => {
    const obj = {
      *gen() {
        {
          yield /in-block/;
        }
      },
    };
    expect(obj.gen().next().value.source).toBe("in-block");
  });

  test("yields a regular expression literal in an if substatement", () => {
    const obj = {
      *gen() {
        if (true) yield /then-branch/;
      },
    };
    expect(obj.gen().next().value.source).toBe("then-branch");
  });

  test("yields a regular expression literal in an else substatement", () => {
    const obj = {
      *gen() {
        if (false) {}
        else yield /else-branch/;
      },
    };
    expect(obj.gen().next().value.source).toBe("else-branch");
  });

  test("yields a regular expression literal in a for...of loop body", () => {
    const obj = {
      *gen() {
        for (const _ of [1, 2]) yield /loop-item/;
      },
    };
    const sources = [...obj.gen()].map((re) => re.source);
    expect(sources).toEqual(["loop-item", "loop-item"]);
  });

  test("yields a regular expression literal in a switch case", () => {
    const obj = {
      *gen() {
        switch (1) {
          case 1:
            yield /in-switch/;
            break;
        }
      },
    };
    expect(obj.gen().next().value.source).toBe("in-switch");
  });

  test("yields a regular expression literal in a finally block", () => {
    const obj = {
      *gen() {
        try {
          // empty
        } finally {
          yield /in-finally/;
        }
      },
    };
    expect(obj.gen().next().value.source).toBe("in-finally");
  });

  test("bare yield before semicolon yields undefined", () => {
    const obj = {
      *gen() {
        yield;
      },
    };
    expect([...obj.gen()]).toEqual([undefined]);
  });

  test("bare yield before closing parenthesis yields undefined", () => {
    const obj = {
      *gen() {
        return (yield);
      },
    };
    const iter = obj.gen();
    expect(iter.next()).toEqual({ value: undefined, done: false });
    expect(iter.next(7)).toEqual({ value: 7, done: true });
  });

  test("bare yield before closing bracket yields undefined", () => {
    const obj = {
      *gen() {
        return [yield];
      },
    };
    const iter = obj.gen();
    expect(iter.next()).toEqual({ value: undefined, done: false });
    expect(iter.next(9)).toEqual({ value: [9], done: true });
  });

  test("bare yield before closing brace yields undefined", () => {
    const obj = {
      *gen() {
        yield
      },
    };
    expect([...obj.gen()]).toEqual([undefined]);
  });

  test("bare yield before comma yields undefined", () => {
    const obj = {
      *gen() {
        return [yield, 2];
      },
    };
    const iter = obj.gen();
    expect(iter.next()).toEqual({ value: undefined, done: false });
    expect(iter.next(1)).toEqual({ value: [1, 2], done: true });
  });
});
