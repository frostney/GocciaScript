/*---
description: A '>' closes a type argument list directly before the '=' of a var declaration
features: [types-as-comments, compat-var]
---*/

describe("a type argument list directly before the '=' of a var", () => {
  test("var declarations", () => {
    var xs:Array<number>=[1];
    var byName:Map<string,Array<number>>=new Map();
    byName.set("a", xs);

    expect(xs).toEqual([1]);
    expect(byName.get("a")).toEqual([1]);
  });
});
