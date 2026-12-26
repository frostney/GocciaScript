/*---
description: In a TypeScript file a decorator's call may take type arguments, which are erased
features: [decorators, types-as-comments]
---*/

describe("type arguments on a decorator's call", () => {
  test("on a class", () => {
    const seen: unknown[] = [];
    const tagged = <T,>(label: string) => (value: unknown, context: { kind: string }) => {
      seen.push([label, context.kind]);
    };

    @tagged<string>("class")
    class C {}

    expect(seen).toEqual([["class", "class"]]);
    expect(typeof C).toBe("function");
  });

  test("on a method, a field and an accessor", () => {
    const seen: string[] = [];
    const tagged = <T, U = T>(label: string) => (value: unknown, context: { kind: string }) => {
      seen.push(`${label}:${context.kind}`);
    };

    class C {
      @tagged<string, number>("m")
      m() {}

      @tagged<Map<string, Array<number>>>("f")
      f = 1;

      @tagged<{ a: string }>("g")
      get g() {
        return 1;
      }
    }

    expect(seen).toEqual(["m:method", "f:field", "g:getter"]);
    expect(new C().f).toBe(1);
  });

  test("after a member", () => {
    const seen: string[] = [];
    const decorators = {
      log: <T,>(label: string) => (value: unknown, context: { kind: string }) => {
        seen.push(label);
      },
    };

    @decorators.log<string>("member")
    class C {}

    expect(seen).toEqual(["member"]);
  });

  test("on a class expression", () => {
    const seen: string[] = [];
    const tagged = <T,>(label: string) => (value: unknown, context: { kind: string }) => {
      seen.push(label);
    };

    const C = @tagged<string>("expression") class {};

    expect(seen).toEqual(["expression"]);
    expect(typeof C).toBe("function");
  });

  test("the call gets the arguments and not the types", () => {
    let received: unknown[] = [];
    const factory = <T,>(...args: unknown[]) => {
      received = args;
      return (value: unknown) => value;
    };

    @factory<[number, string]>(1, "two")
    class C {}

    expect(received).toEqual([1, "two"]);
  });
});
