/*---
description: In a .tsx file a decorator's call may take type arguments, which are erased, and a JSX element still opens where an operand starts
features: [decorators, types-as-comments, jsx]
---*/

const createElement = (tag, props, ...children) => ({ tag, props, children });

describe("type arguments on a decorator's call in .tsx", () => {
  test("on a class and its members", () => {
    const seen: string[] = [];
    const tagged = (label: string) => (value: unknown, context: { kind: string }) => {
      seen.push(`${label}:${context.kind}`);
    };
    const decorators = { tagged };

    @tagged<string>("c")
    class C {
      @decorators.tagged<Map<string, number>>("m")
      m() {
        return <b>{1}</b>;
      }
    }

    expect(seen).toEqual(["m:method", "c:class"]);
    expect(new C().m().tag).toBe("b");
  });
});
