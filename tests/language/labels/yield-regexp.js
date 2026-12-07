/*---
description: A statement that starts with yield after a label reads a regular expression in a generator, and yield stays a label where it is an identifier
features: [generators, compat-label, compat-function, compat-non-strict-mode]
---*/

describe("statement-leading yield and labels", () => {
  test("yields a regular expression literal after a statement label", () => {
    const obj = {
      *gen() {
        lbl: yield /labeled/i;
      },
    };
    const { value } = obj.gen().next();
    expect(value).toBeInstanceOf(RegExp);
    expect(value.source).toBe("labeled");
    expect(value.flags).toBe("i");
  });

  test("yields member access on a regular expression literal after a label", () => {
    const obj = {
      *gen() {
        lbl: yield /labeled-member/g.source;
      },
    };
    expect(obj.gen().next().value).toBe("labeled-member");
  });

  test("yield remains a valid label in a plain function nested inside a generator", () => {
    function* gen() {
      function inner() {
        let reached = false;
        yield: {
          reached = true;
          break yield;
          reached = false;
        }
        return reached;
      }
      return inner();
    }
    expect(gen().next()).toEqual({ value: true, done: true });
  });

  test("yield remains a valid label in an arrow function nested inside a generator", () => {
    function* gen() {
      const inner = () => {
        let reached = false;
        yield: {
          reached = true;
          break yield;
          reached = false;
        }
        return reached;
      };
      return inner();
    }
    expect(gen().next()).toEqual({ value: true, done: true });
  });

  test("yield remains a valid label outside a generator in non-strict code", () => {
    let reached = false;
    yield: {
      reached = true;
      break yield;
      reached = false;
    }
    expect(reached).toBe(true);
  });
});
