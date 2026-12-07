/*---
description: ASI for yield expressions including the restricted production
features: [automatic-semicolon-insertion, generators]
---*/

describe("ASI yield expression", () => {
  test("yield value without semicolon", () => {
    const obj = {
      *gen() {
        yield 1
        yield 2
      }
    }
    expect([...obj.gen()]).toEqual([1, 2]);
  });

  test("restricted production: newline after yield yields undefined", () => {
    // ES2026 §15.5: yield [no LineTerminator here] AssignmentExpression
    const obj = {
      *gen() {
        yield
        2
      }
    }
    expect([...obj.gen()]).toEqual([undefined]);
  });

  test("restricted production: newline after yield before a regular expression yields undefined", () => {
    // ES2026 §15.5: after a line break `yield` ends and `/x/` starts the next statement
    const obj = {
      *gen() {
        yield
        /x/
      }
    }
    expect([...obj.gen()]).toEqual([undefined]);
  });

  // A line break inside a template literal or a string's LineContinuation is
  // part of that token, not a LineTerminator after `yield`.
  test("multi-line template on the yield line is yielded", () => {
    const obj = {
      *gen() {
        yield `a
b`
      }
    }
    expect([...obj.gen()]).toEqual(["a\nb"]);
  });

  test("string with a line continuation is yielded", () => {
    const obj = {
      *gen() {
        yield "a\
b"
      }
    }
    expect([...obj.gen()]).toEqual(["ab"]);
  });

  // ES2026 §15.5 and §12.10.1: a bare yield with nothing after it on its line
  // ends at the line break; a YieldExpression cannot be the left operand of a
  // binary operator, so a following line starting with + or - starts a new
  // statement.
  test("newline after bare yield before unary plus starts a new statement", () => {
    let executed = 0
    const obj = {
      *gen() {
        yield
        +(executed = 5)
        yield 9
      }
    }
    expect([...obj.gen()]).toEqual([undefined, 9]);
    expect(executed).toBe(5);
  });

  test("newline after bare yield before unary minus starts a new statement", () => {
    let executed = 0
    const obj = {
      *gen() {
        yield
        -(executed = 5)
        yield 9
      }
    }
    expect([...obj.gen()]).toEqual([undefined, 9]);
    expect(executed).toBe(5);
  });

  test("const initializer ending in bare yield before unary plus keeps resumed value", () => {
    let executed = 0
    const obj = {
      *gen() {
        const received = yield
        +(executed = 5)
        return received
      }
    }
    const iter = obj.gen()
    expect(iter.next()).toEqual({ value: undefined, done: false });
    expect(iter.next(7)).toEqual({ value: 7, done: true });
    expect(executed).toBe(5);
  });

  test("const initializer ending in bare yield before unary minus keeps resumed value", () => {
    let executed = 0
    const obj = {
      *gen() {
        const received = yield
        -(executed = 5)
        return received
      }
    }
    const iter = obj.gen()
    expect(iter.next()).toEqual({ value: undefined, done: false });
    expect(iter.next(7)).toEqual({ value: 7, done: true });
    expect(executed).toBe(5);
  });

  test("assignment ending in bare yield before unary plus keeps resumed value", () => {
    let executed = 0
    const obj = {
      *gen() {
        let value = 0
        value = yield
        +(executed = 5)
        return value
      }
    }
    const iter = obj.gen()
    expect(iter.next()).toEqual({ value: undefined, done: false });
    expect(iter.next(10)).toEqual({ value: 10, done: true });
    expect(executed).toBe(5);
  });

  test("return of bare yield before unary plus returns resumed value", () => {
    const obj = {
      *gen() {
        return yield
        +1
      }
    }
    const iter = obj.gen()
    expect(iter.next()).toEqual({ value: undefined, done: false });
    expect(iter.next(7)).toEqual({ value: 7, done: true });
  });

  test("throw of bare yield before unary plus throws resumed value", () => {
    const obj = {
      *gen() {
        try {
          throw yield
          +1
        } catch (err) {
          return err
        }
      }
    }
    const iter = obj.gen()
    expect(iter.next()).toEqual({ value: undefined, done: false });
    expect(iter.next(7)).toEqual({ value: 7, done: true });
  });

  test("async generator bare yield before unary minus resolves to undefined", async () => {
    let executed = 0
    const obj = {
      async *gen() {
        yield
        -(executed = 5)
      }
    }
    const iter = obj.gen()
    expect(await iter.next()).toEqual({ value: undefined, done: false });
    expect(await iter.next()).toEqual({ value: undefined, done: true });
    expect(executed).toBe(5);
  });

  test("class generator method bare yield before unary plus starts a new statement", () => {
    class Counter {
      *gen() {
        yield
        +1
        yield 9
      }
    }
    expect([...new Counter().gen()]).toEqual([undefined, 9]);
  });

  // Guards for neighboring valid syntax that must keep working.
  test("yield with operand continues across a line break with binary plus", () => {
    const obj = {
      *gen() {
        yield 1
        +1
        yield 9
      }
    }
    expect([...obj.gen()]).toEqual([2, 9]);
  });

  test("yield with operand continues across a line break with binary minus", () => {
    const obj = {
      *gen() {
        yield 1
        -1
        yield 9
      }
    }
    expect([...obj.gen()]).toEqual([0, 9]);
  });

  test("delegated yield* continues across a line break with binary plus", () => {
    const obj = {
      *gen() {
        yield* ["a"]
        +"b"
        yield 9
      }
    }
    expect([...obj.gen()]).toEqual(["a", "b", 9]);
  });

  test("parenthesized bare yield continues across a line break with binary plus", () => {
    const obj = {
      *gen() {
        const total = (yield)
        +1
        return total
      }
    }
    const iter = obj.gen()
    expect(iter.next()).toEqual({ value: undefined, done: false });
    expect(iter.next(10)).toEqual({ value: 11, done: true });
  });

  test("array literal with bare yield continues across a line break with binary plus", () => {
    const obj = {
      *gen() {
        const result = [yield]
        +1
        return result
      }
    }
    const iter = obj.gen()
    expect(iter.next()).toEqual({ value: undefined, done: false });
    expect(iter.next(10)).toEqual({ value: "101", done: true });
  });

  test("call argument bare yield continues across a line break with binary plus", () => {
    const double = (value) => value * 2
    const obj = {
      *gen() {
        const result = double(yield)
        +1
        return result
      }
    }
    const iter = obj.gen()
    expect(iter.next()).toEqual({ value: undefined, done: false });
    expect(iter.next(10)).toEqual({ value: 21, done: true });
  });

  test("bare yield inside a template interpolation resumes with sent value", () => {
    const obj = {
      *gen() {
        return `v=${yield}`
      }
    }
    const iter = obj.gen()
    expect(iter.next()).toEqual({ value: undefined, done: false });
    expect(iter.next(10)).toEqual({ value: "v=10", done: true });
  });

  test("bare yield followed by a comma on the next line continues the sequence expression", () => {
    let executed = 0
    const obj = {
      *gen() {
        yield
        , executed = 5
        yield executed
      }
    }
    expect([...obj.gen()]).toEqual([undefined, 5]);
  });

  test("same-line unary plus after yield is yielded", () => {
    const obj = {
      *gen() {
        yield +1
      }
    }
    expect([...obj.gen()]).toEqual([1]);
  });

  test("same-line unary minus after yield is yielded", () => {
    const obj = {
      *gen() {
        yield -1
      }
    }
    expect([...obj.gen()]).toEqual([-1]);
  });

  test("newline after bare yield before parenthesized expression starts a new statement", () => {
    let executed = 0
    const obj = {
      *gen() {
        yield
        (executed = 5)
        yield executed
      }
    }
    expect([...obj.gen()]).toEqual([undefined, 5]);
  });

  test("newline after bare yield before prefix increment starts a new statement", () => {
    const obj = {
      *gen() {
        let count = 1
        yield
        ++count
        yield count
      }
    }
    expect([...obj.gen()]).toEqual([undefined, 2]);
  });
});
