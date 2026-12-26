/*---
description: Constructing a function runs none of its text, also when the text ends the function early and construction throws
features: [Function, unsafe-function-constructor]
---*/

// ES2026 20.2.1.1.1 CreateDynamicFunction parses the parameters as
// FormalParameters and the body as a FunctionBody, each on its own, and
// throws its SyntaxError before anything is evaluated. The first texts below
// close the function early in the body or the parameters, so the source is
// more than the one function expression the constructor wraps them in: the
// assignment after the early close must not run, and a throw there must not
// replace the SyntaxError. The comment, template and function texts after
// them make a source that is one function, but with parameters that are not
// the parameter text: only the parse of the parameters on their own refuses
// them. The last closes the parameter list and writes a return type, which
// the parser erases: a function with a return type is refused.
const constructors = [
  ["Function", Function],
  ["GeneratorFunction", Object.getPrototypeOf({ *g() {} }.g).constructor],
  ["AsyncFunction", Object.getPrototypeOf(async () => {}).constructor],
  ["AsyncGeneratorFunction", Object.getPrototypeOf({ async *g() {} }.g).constructor],
];

const texts = [
  ["a body that closes the function", ["}); globalThis.hit = 1; (function(){"]],
  ["parameters that close the function", ["){}); globalThis.hit = 1; (function(", ""]],
  ["a body that closes the function and throws", ["}); throw new RangeError('from the body'); (function(){"]],
  ["a body that closes the function into a sequence", ["}, globalThis.hit = 1, function(){"]],
  ["a body that closes the function into a call", ["}).call(globalThis.hit = 1, function(){"]],
  ["a body that closes the function into a binary expression", ["} + (globalThis.hit = 1) + function(){"]],
  ["parameters that open a comment the body closes", ["/*", "*/){"]],
  ["parameters that open a template the body closes", ["a = `", "`) {"]],
  ["parameters that open a function the body closes", ["a) { (function(b", "})"]],
  ["parameters that close the list and write a return type", ["a): (x", "return a"]],
];

for (const [name, make] of constructors) {
  describe(`${name} with a text that ends the function early`, () => {
    for (const [label, args] of texts) {
      test(`${label}: new throws SyntaxError and runs nothing`, () => {
        globalThis.hit = 0;
        expect(() => new make(...args)).toThrow(SyntaxError);
        expect(globalThis.hit).toBe(0);
      });

      test(`${label}: a call throws SyntaxError and runs nothing`, () => {
        globalThis.hit = 0;
        expect(() => make(...args)).toThrow(SyntaxError);
        expect(globalThis.hit).toBe(0);
      });
    }
  });
}

describe("text that stays inside the function", () => {
  test("a default value and a body that set a global run only when the function is called", () => {
    globalThis.hit = 0;
    const f = new Function("a = (globalThis.hit = 1)", "globalThis.hit = globalThis.hit + 1; return a;");
    expect(globalThis.hit).toBe(0);
    expect(f()).toBe(1);
    expect(globalThis.hit).toBe(2);
  });

  test("a body with a brace in a string and a comment keeps its toString text", () => {
    const f = new Function("a", "b", "return '})' + a /* }) */ + b;");
    expect(f.toString()).toBe("function anonymous(a,b\n) {\nreturn '})' + a /* }) */ + b;\n}");
    expect(f("x", "y")).toBe("})xy");
  });

  test("a generator function's body keeps its toString text", () => {
    const GeneratorFunction = Object.getPrototypeOf({ *g() {} }.g).constructor;
    const g = GeneratorFunction("a", "yield a;");
    expect(g.toString()).toBe("function* anonymous(a\n) {\nyield a;\n}");
    expect(g(5).next().value).toBe(5);
  });
});
