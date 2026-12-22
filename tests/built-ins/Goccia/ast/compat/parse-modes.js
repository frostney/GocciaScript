/*---
description: goccia:ast parse() accepts per-call compat language modes without altering the host profile
features: [Goccia, experimental-ast]
---*/

import { parse } from "goccia:ast";

const kinds = (node) => node.children.map((child) => child.kind);

describe("ast.parse compat modes in the recommended profile", () => {
  test("every parser-affecting compat mode fails by default and succeeds when enabled", () => {
    const cases = [
      {
        mode: "asi",
        source: "const a = 1\nconst b = 2\n",
        options: {},
        expectedKinds: ["VariableDeclaration", "VariableDeclaration"],
      },
      {
        mode: "var",
        source: "var count = 1;\n",
        options: {},
        expectedKinds: ["VariableDeclaration"],
      },
      {
        mode: "function",
        source: "function add(a, b) { return a + b; }\nconst mul = function (a, b) { return a * b; };\n",
        options: {},
        expectedKinds: ["FunctionDeclaration", "VariableDeclaration"],
      },
      {
        mode: "traditional-for-loop",
        source: "for (let i = 0; i < 3; i++) { total += i; }\n",
        options: {},
        expectedKinds: ["ForStatement"],
      },
      {
        mode: "while-loops",
        source: "while (ready) { step(); }\ndo { step(); } while (ready);\n",
        options: {},
        expectedKinds: ["WhileStatement", "DoWhileStatement"],
      },
      {
        mode: "loose-equality",
        source: "a == b;\na != b;\n",
        options: {},
        expectedKinds: ["ExpressionStatement", "ExpressionStatement"],
      },
      {
        mode: "non-strict-mode",
        source: 'with (scope) { value = "\\1"; }\n',
        options: { module: false },
        expectedKinds: ["WithStatement"],
      },
      {
        mode: "label",
        source: "outer: for (const x of xs) { break outer; }\n",
        options: {},
        expectedKinds: ["ForOfStatement"],
      },
      {
        mode: "for-in-loop",
        source: "for (const key in record) { use(key); }\n",
        options: {},
        expectedKinds: ["ForInStatement"],
      },
      {
        mode: "annex-b",
        source: "<!-- html open comment\nconst a = 1;\n--> html close comment\n",
        options: { module: false },
        expectedKinds: ["VariableDeclaration"],
      },
    ];

    for (const entry of cases) {
      expect(() => parse(entry.source, entry.options)).toThrow(SyntaxError);

      const result = parse(entry.source, { ...entry.options, compat: [entry.mode] });
      expect(kinds(result.root)).toEqual(entry.expectedKinds);
    }
  });

  test("arguments-object is accepted as a compat mode name without enabling other modes", () => {
    const result = parse("const f = () => arguments;\n", { compat: ["arguments-object"] });
    expect(kinds(result.root)).toEqual(["VariableDeclaration"]);
    expect(() => parse("function f() { return arguments; }\n", { compat: ["arguments-object"] })).toThrow(SyntaxError);
  });

  test("non-strict-mode and annex-b apply only to script source (module: false)", () => {
    expect(() => parse("with (scope) { x = 1; }\n", { module: true, compat: ["non-strict-mode"] })).toThrow(SyntaxError);
    expect(() => parse("<!-- comment\nconst a = 1;\n", { module: true, compat: ["annex-b"] })).toThrow(SyntaxError);

    expect(kinds(parse("with (scope) { x = 1; }\n", { module: false, compat: ["non-strict-mode"] }).root)).toEqual([
      "WithStatement",
    ]);
    expect(kinds(parse("<!-- comment\nconst a = 1;\n", { module: false, compat: ["annex-b"] }).root)).toEqual([
      "VariableDeclaration",
    ]);
  });

  test("ordinary TypeScript with legacy forms parses with compat in the recommended profile and fails without it", () => {
    const tsSource = [
      "interface Entry { id: number; name: string }",
      "export function collect<T extends Entry>(items: T[]): string[] {",
      "  var result: string[] = []",
      "  outer: for (var i = 0; i < items.length; i++) {",
      "    const item = items[i]",
      "    if (item.id == 0) continue outer",
      "    for (const key in item) {",
      "      if (key != 'name') continue",
      "      let n = 1",
      "      while (n > 0) {",
      "        result.push(item.name)",
      "        n--",
      "      }",
      "    }",
      "  }",
      "  return result",
      "}",
      "",
    ].join("\n");

    const allNine = [
      "function",
      "while-loops",
      "traditional-for-loop",
      "var",
      "for-in-loop",
      "asi",
      "arguments-object",
      "label",
      "loose-equality",
    ];

    expect(() => parse(tsSource, { fileName: "collect.ts" })).toThrow(SyntaxError);

    const result = parse(tsSource, { fileName: "collect.ts", compat: allNine });
    expect(kinds(result.root)).toEqual(["InterfaceDeclaration", "ExportFunctionDeclaration"]);
  });

  test("compat affects only that parse and never loosens later parse calls", () => {
    const fnSource = "function f() { return 1; }\n";

    expect(kinds(parse(fnSource, { compat: ["function"] }).root)).toEqual(["FunctionDeclaration"]);

    // Subsequent parse without compat still uses the host's recommended profile.
    expect(() => parse(fnSource)).toThrow(SyntaxError);
    expect(() => parse(fnSource, { compat: undefined })).toThrow(SyntaxError);
    expect(() => parse("var x = 1;\n")).toThrow(SyntaxError);
    expect(() => parse("while (false) {}\n")).toThrow(SyntaxError);
  });

  test("interplay with expressions, tokens, jsx, fileName and module options", () => {
    const exprResult = parse("function eq(a, b) { return a == b; }\n", {
      compat: ["function", "loose-equality"],
      expressions: true,
    });
    const fnNode = exprResult.root.children[0];
    expect(fnNode.kind).toBe("FunctionDeclaration");
    const retStmt = fnNode.children[2].children[0];
    expect(retStmt.kind).toBe("ReturnStatement");
    expect(retStmt.children[0].kind).toBe("BinaryExpression");
    expect(retStmt.children[0].operator).toBe("==");

    const tokenSource = "function f() {\n  var x = 1\n  return x\n}\n";
    const tokenResult = parse(tokenSource, {
      compat: ["function", "var", "asi"],
      tokens: true,
    });
    expect(tokenResult.tokens[0].type).toBe("Keyword");
    expect(tokenResult.source.slice(tokenResult.tokens[0].start, tokenResult.tokens[0].end)).toBe("function");

    const tsxSource = "export function Badge(props: { label: string }) {\n  return <span>{props.label}</span>;\n}\n";
    const tsxResult = parse(tsxSource, {
      jsx: true,
      fileName: "Badge.tsx",
      compat: ["function"],
      expressions: true,
    });
    expect(tsxResult.root.children[0].kind).toBe("ExportFunctionDeclaration");

    const tsGenericSource = "function id<T>(x: T): T { return x; }\n";
    const tsResult = parse(tsGenericSource, {
      jsx: true,
      fileName: "id.ts",
      compat: ["function"],
    });
    expect(kinds(tsResult.root)).toEqual(["FunctionDeclaration"]);
  });

  test("duplicate mode names are idempotent and empty compat uses the recommended profile", () => {
    const result = parse("function f() {}\n", { compat: ["function", "function"] });
    expect(kinds(result.root)).toEqual(["FunctionDeclaration"]);

    expect(kinds(parse("const a = 1;\n", { compat: [] }).root)).toEqual(["VariableDeclaration"]);
    expect(() => parse("function f() {}\n", { compat: [] })).toThrow(SyntaxError);
  });

  test("unknown mode names throw RangeError", () => {
    const invalidNames = [
      "",
      "unknown",
      "all",
      "compat-function",
      "compat-asi",
      "Function",
      "ASI",
      "__proto__",
      "toString",
      "constructor",
      "experimental-js-module-source",
      "warning-unsupported-features",
      "strict-types",
    ];

    for (const name of invalidNames) {
      expect(() => parse("const a = 1;\n", { compat: [name] })).toThrow(RangeError);
    }

    // Valid parse still works after rejected mode names.
    expect(kinds(parse("const a = 1;\n").root)).toEqual(["VariableDeclaration"]);
  });

  test("non-array compat values and non-string entries throw TypeError", () => {
    for (const bad of [null, "function", 42, true, { function: true }]) {
      expect(() => parse("const a = 1;\n", { compat: bad })).toThrow(TypeError);
    }

    const sparse = ["function"];
    sparse.length = 2;
    for (const badList of [[123], [null], [undefined], [true], [{}], ["function", 42], sparse]) {
      expect(() => parse("const a = 1;\n", { compat: badList })).toThrow(TypeError);
    }
  });

  test("reads options.compat once when defined as a getter", () => {
    let reads = 0;
    const options = {
      get compat() {
        reads += 1;
        return ["function"];
      },
    };
    expect(kinds(parse("function f() {}\n", options).root)).toEqual(["FunctionDeclaration"]);
    expect(reads).toBe(1);
  });
});
