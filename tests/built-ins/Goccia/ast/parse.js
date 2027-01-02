/*---
description: goccia:ast exposes statement structure, positions, and comment trivia
features: [Goccia, experimental-ast]
---*/

import { parse } from "goccia:ast";

const kinds = (node) => node.children.map((child) => child.kind);

describe("ast.parse", () => {
  test("returns the source it parsed alongside the tree", () => {
    const source = "const a = 1;\n";
    const result = parse(source);

    expect(result.source).toBe(source);
    expect(result.root.kind).toBe("Program");
  });

  test("a source with no trailing newline is returned unchanged", () => {
    expect(parse("const a = 1;").source).toBe("const a = 1;");
  });

  test("line terminators are normalized, so offsets index what is returned", () => {
    const result = parse("const a = 1;\r\nconst bb = 2;\r\n");
    const second = result.root.children[1];

    expect(result.source).toBe("const a = 1;\nconst bb = 2;\n");
    expect(result.source.slice(second.start, second.end)).toBe("const bb = 2;");
    expect(second.loc.start.line).toBe(2);
  });

  test("an empty source is an empty program", () => {
    const result = parse("");

    expect(result.root.kind).toBe("Program");
    expect(result.root.children).toEqual([]);
    expect(result.comments).toEqual([]);
  });

  test("top-level statements are the program's children, in source order", () => {
    const result = parse("const a = 1;\na;\nconst b = 2;\n");

    expect(kinds(result.root)).toEqual([
      "VariableDeclaration",
      "ExpressionStatement",
      "VariableDeclaration",
    ]);
  });

  test("a statement's offsets slice its own source text", () => {
    const source = "const a = 1;\nconst bb = 2;\n";
    const result = parse(source);
    const second = result.root.children[1];

    expect(source.slice(second.start, second.end)).toBe("const bb = 2;");
  });

  test("positions are one-based lines and columns", () => {
    const result = parse("const a = 1;\nconst b = 2;\n");
    const second = result.root.children[1];

    expect(second.loc.start.line).toBe(2);
    expect(second.loc.start.column).toBe(1);
    expect(second.loc.end.line).toBe(2);
  });

  test("a block is a node whose children are its statement list", () => {
    const result = parse("{\n  const a = 1;\n  a;\n}\n");
    const block = result.root.children[0];

    expect(block.kind).toBe("BlockStatement");
    expect(kinds(block)).toEqual(["VariableDeclaration", "ExpressionStatement"]);
  });

  test("an arrow function's block is reached through the declaration", () => {
    const result = parse("const f = () => {\n  const a = 1;\n  return a;\n};\n");
    const declaration = result.root.children[0];

    expect(declaration.kind).toBe("VariableDeclaration");
    expect(kinds(declaration)).toEqual(["BlockStatement"]);
    expect(kinds(declaration.children[0])).toEqual([
      "VariableDeclaration",
      "ReturnStatement",
    ]);
  });

  test("a concise arrow body owns no statement list", () => {
    const result = parse("const f = () => 1;\n");

    expect(kinds(result.root.children[0])).toEqual([]);
  });

  test("each switch case is its own statement list", () => {
    const result = parse("switch (a) {\n  case 1:\n    b;\n    c;\n  default:\n    d;\n}\n");
    const statement = result.root.children[0];

    expect(statement.kind).toBe("SwitchStatement");
    expect(kinds(statement)).toEqual(["SwitchCase", "SwitchCase"]);
    expect(kinds(statement.children[0])).toEqual([
      "ExpressionStatement",
      "ExpressionStatement",
    ]);
    expect(kinds(statement.children[1])).toEqual(["ExpressionStatement"]);
  });

  test("try, catch, and finally are three separate lists", () => {
    const result = parse("try {\n  a;\n} catch (e) {\n  b;\n} finally {\n  c;\n}\n");

    expect(kinds(result.root.children[0])).toEqual([
      "BlockStatement",
      "BlockStatement",
      "BlockStatement",
    ]);
  });

  test("a class method body is reached through the declaration", () => {
    const result = parse("class A {\n  m() {\n    const a = 1;\n  }\n}\n");
    const declaration = result.root.children[0];

    expect(declaration.kind).toBe("ClassDeclaration");
    expect(kinds(declaration)).toEqual(["BlockStatement"]);
    expect(kinds(declaration.children[0])).toEqual(["VariableDeclaration"]);
  });

  test("an object method body is reached through the declaration", () => {
    const result = parse("const o = {\n  m() {\n    const a = 1;\n  },\n};\n");

    expect(kinds(result.root.children[0])).toEqual(["BlockStatement"]);
  });

  test("an export keeps its own kind and its nested list", () => {
    const result = parse("export const f = () => {\n  return 1;\n};\n");
    const declaration = result.root.children[0];

    expect(declaration.kind).toBe("ExportVariableDeclaration");
    expect(kinds(declaration.children[0])).toEqual(["ReturnStatement"]);
  });

  test("comments are reported in source order with kind and position", () => {
    const source = "// first\nconst a = 1;\n/* second */\n";
    const result = parse(source);

    expect(result.comments.length).toBe(2);
    expect(result.comments[0].kind).toBe("Line");
    expect(result.comments[0].loc.start.line).toBe(1);
    expect(source.slice(result.comments[0].start, result.comments[0].end)).toBe(
      "// first",
    );
    expect(result.comments[1].kind).toBe("Block");
    expect(result.comments[1].loc.start.line).toBe(3);
  });

  test("a comment between two statements sits between their offsets", () => {
    const source = "const a = 1;\n// why\nconst b = 2;\n";
    const result = parse(source);
    const [first, second] = result.root.children;
    const comment = result.comments[0];

    expect(comment.start >= first.end).toBe(true);
    expect(comment.end <= second.start).toBe(true);
  });

  test("no comments means an empty array, not a missing one", () => {
    expect(parse("const a = 1;\n").comments).toEqual([]);
  });

  test("a comment's text in a regular expression is no comment", () => {
    const source = [
      "const match = (value) => value;",
      "match(1 / /[/* class */]/.source.length);",
      "match(1 / /[// class]/.source.length); /* after */",
      "match(`${1 / /[/* class */]/.source.length}`);",
      "",
    ].join("\n");

    expect(
      parse(source).comments.map((comment) =>
        source.slice(comment.start, comment.end),
      ),
    ).toEqual(["/* after */"]);
  });

  test("jsx is off unless asked for", () => {
    expect(() => parse("const a = <div />;\n")).toThrow();
  });

  test("with jsx on, a jsx source parses and keeps its line numbers", () => {
    const source = [
      "const f = () => (",
      "  <button",
      '    type="button"',
      "    onClick={() => {",
      "      const next = 1;",
      "      use(next);",
      "    }}",
      "  />",
      ");",
      "",
    ].join("\n");
    const result = parse(source, { jsx: true });
    const handler = result.root.children[0].children[0];

    expect(handler.kind).toBe("BlockStatement");
    expect(kinds(handler)).toEqual([
      "VariableDeclaration",
      "ExpressionStatement",
    ]);
    expect(handler.children[0].loc.start.line).toBe(5);
    expect(handler.children[1].loc.start.line).toBe(6);
  });

  test("with jsx on, the source is still the text that was passed", () => {
    const source = "const a = <div>hi</div>;\n";

    expect(parse(source, { jsx: true }).source).toBe(source);
  });

  test("with jsx on, offsets index the file and not the transform", () => {
    const source = [
      "const f = () => (",
      "  <button",
      "    onClick={() => {",
      "      const next = 1;",
      "      use(next);",
      "    }}",
      "  />",
      ");",
      "",
    ].join("\n");
    const result = parse(source, { jsx: true });
    const handler = result.root.children[0].children[0];

    expect(source.slice(handler.children[0].start, handler.children[0].end)).toBe(
      "const next = 1;",
    );
    expect(source.slice(handler.children[1].start, handler.children[1].end)).toBe(
      "use(next);",
    );
  });

  test("a statement whose text ends at jsx ends where the element does", () => {
    const source = "const a = <div>hi</div>;\nconst b = 2;\n";
    const result = parse(source, { jsx: true });

    expect(source.slice(result.root.children[0].start, result.root.children[0].end)).toBe(
      "const a = <div>hi</div>;",
    );
    expect(source.slice(result.root.children[1].start, result.root.children[1].end)).toBe(
      "const b = 2;",
    );
  });

  test("with jsx on, a comment inside a copied expression keeps its offsets", () => {
    const source = "const a = <div>{/* lead */ value /* kept */}</div>;\n";
    const result = parse(source, { jsx: true });

    expect(result.comments.map((comment) => source.slice(comment.start, comment.end))).toEqual([
      "/* lead */",
      "/* kept */",
    ]);
  });

  test("with jsx on, comments holds a comment between attributes and one in a container of its own", () => {
    const source =
      'export const Box = () => <div /* why */ id="b" />;\nexport const L = () => <p>{/* inside braces */}x</p>;\n';
    const result = parse(source, { fileName: "Box.tsx", jsx: true });

    expect(result.comments.map((comment) => source.slice(comment.start, comment.end))).toEqual([
      "/* why */",
      "/* inside braces */",
    ]);
    expect(result.comments.map((comment) => comment.kind)).toEqual(["Block", "Block"]);
  });

  test("with jsx on, comments the transformer removes are in source order among the lexed ones", () => {
    const source = [
      "// before",
      "const el = (",
      "  <div",
      "    // biome-ignore lint: reason",
      "    id={/* lexed */ a}",
      "    child={<b /* nested */ />}",
      "    other={<i>{/* nested container */}</i>}",
      "  >",
      "    {/* only a comment */}",
      "    {value /* kept */}",
      "  </div>",
      "); // after",
      "",
    ].join("\n");
    const result = parse(source, { jsx: true, fileName: "a.tsx" });

    expect(result.comments.map((comment) => [comment.kind, source.slice(comment.start, comment.end)])).toEqual([
      ["Line", "// before"],
      ["Line", "// biome-ignore lint: reason"],
      ["Block", "/* lexed */"],
      ["Block", "/* nested */"],
      ["Block", "/* nested container */"],
      ["Block", "/* only a comment */"],
      ["Block", "/* kept */"],
      ["Line", "// after"],
    ]);
    const comment = result.comments[1];
    expect(comment.loc.start).toEqual({ line: 4, column: 5 });
  });

  test("with jsx on, a removed comment in a CRLF file is measured in the normalized source", () => {
    const source = "const el = <div\r\n  /* why */ id=\"b\"\r\n/>;\r\n";
    const result = parse(source, { jsx: true, fileName: "a.tsx" });
    const [comment] = result.comments;

    expect(result.source.slice(comment.start, comment.end)).toBe("/* why */");
    expect(comment.loc.start).toEqual({ line: 2, column: 3 });
  });

  /** The message of the SyntaxError parsing `source` with jsx on throws. */
  const jsxSyntaxError = (source, fileName = "view.jsx") => {
    try {
      parse(source, { jsx: true, fileName });
    } catch (error) {
      expect(error instanceof SyntaxError).toBe(true);
      return error.message;
    }
    return `${fileName} parsed: ${JSON.stringify(source)}`;
  };

  test("with jsx on, an element whose text reaches the end of the input is a SyntaxError at its <", () => {
    expect(jsxSyntaxError("const a = <div>hello;\nuse(a);\n")).toBe(
      "JSX: Element <div> has no closing tag </div> (1:11)",
    );
  });

  test("with jsx on, an element whose text after a child container reaches the end of the input is a SyntaxError at its <", () => {
    expect(jsxSyntaxError("const a = <div>{1}\nuse(a);\n")).toBe(
      "JSX: Element <div> has no closing tag </div> (1:11)",
    );
  });

  test("with jsx on, an element whose child container does not close is a SyntaxError at its <", () => {
    expect(jsxSyntaxError("const a = <div>{use(\n")).toBe(
      "JSX: Element <div> has no closing tag </div> (1:11)",
    );
  });

  test("with jsx on, an element whose closed children reach the end of the input is a SyntaxError at its <", () => {
    expect(jsxSyntaxError("const a = <ul>\n  <li>one</li>\n")).toBe(
      "JSX: Element <ul> has no closing tag </ul> (1:11)",
    );
  });

  test("with jsx on, the innermost open element is the one reported", () => {
    expect(jsxSyntaxError("const a = <a><b>x\n")).toBe("JSX: Element <b> has no closing tag </b> (1:14)");
  });

  test("with jsx on, an open element in an attribute's expression is reported where it is in the file", () => {
    expect(jsxSyntaxError("const a = (\n  <div a={<b>x} />\n);\n")).toBe(
      "JSX: Element <b> has no closing tag </b> (2:11)",
    );
  });

  test("with jsx on, a fragment whose children reach the end of the input is a SyntaxError at its <", () => {
    expect(jsxSyntaxError("const a = <>text\nuse(a);\n")).toBe("JSX: Fragment <> has no closing tag </> (1:11)");
  });

  test("with jsx on, a bare <T> in .tsx is an element, and one with no closing tag is a SyntaxError", () => {
    expect(jsxSyntaxError("const f = <T>(x: T) => x;\n", "view.tsx")).toBe(
      "JSX: Element <T> has no closing tag </T> (1:11)",
    );
  });

  test("with jsx on, an element's closing tag the input ends inside is a SyntaxError", () => {
    expect(jsxSyntaxError("const a = <div>hi</div")).toBe('JSX: Expected ">" to end the closing tag </div> (1:23)');
  });

  test("with jsx on, a fragment's closing tag the input ends inside is a SyntaxError", () => {
    expect(jsxSyntaxError("const a = <>hi</")).toBe('JSX: Expected ">" to end the closing tag </> (1:17)');
  });

  test("with jsx on, a fragment closed by a named tag is a SyntaxError", () => {
    expect(jsxSyntaxError("const a = <>hi</div>;\n")).toBe("JSX: Expected closing tag </> but found </div> (1:21)");
  });

  test("with jsx on, the open element is reported in every JSX extension", () => {
    for (const fileName of ["view.tsx", "view.jsx", "view.js", "view.mjs"]) {
      expect(jsxSyntaxError("const a = <div>hello;\n", fileName)).toBe(
        "JSX: Element <div> has no closing tag </div> (1:11)",
      );
    }
  });

  test("with jsx on, a comment removed inside an element in a spread attribute is in comments", () => {
    const source = "const el = <div {...{ child: <b /* in spread */ /> }} />;\n";
    const result = parse(source, { jsx: true, fileName: "a.tsx" });

    expect(result.comments.map((comment) => source.slice(comment.start, comment.end))).toEqual(["/* in spread */"]);
  });

  test("with jsx on, comments around =, after a spread's {, after < and in a closing tag are in comments", () => {
    const source = "const el = </* a */div id=/* b */\"x\" {/* c */...p}>t</div /* d */>;\n";
    const result = parse(source, { jsx: true, fileName: "a.tsx" });

    expect(result.comments.map((comment) => source.slice(comment.start, comment.end))).toEqual([
      "/* a */",
      "/* b */",
      "/* c */",
      "/* d */",
    ]);
  });

  test("an expression statement starts at its first token", () => {
    const source = "use(next);\nx = 1;\n";
    const result = parse(source);

    expect(result.root.children.map((node) => source.slice(node.start, node.end))).toEqual([
      "use(next);",
      "x = 1;",
    ]);
  });

  test("a case clause covers itself, not the switch it is in", () => {
    const source = "switch (x) {\n  case 1:\n    a();\n    break;\n  default:\n    b();\n}\n";
    const result = parse(source);
    const cases = result.root.children[0].children;

    expect(cases.map((node) => node.kind)).toEqual(["SwitchCase", "SwitchCase"]);
    expect(source.slice(cases[0].start, cases[0].end)).toBe("case 1:\n    a();\n    break;");
    expect(source.slice(cases[1].start, cases[1].end)).toBe("default:\n    b();");
  });

  test("a body block covers its braces and nothing else", () => {
    const source = "class C {\n  m() {\n    return 1;\n  }\n}\n";
    const result = parse(source);
    const body = result.root.children[0].children[0];

    expect(body.kind).toBe("BlockStatement");
    expect(source.slice(body.start, body.end)).toBe("{\n    return 1;\n  }");
  });

  test("a syntax error is a SyntaxError naming its position", () => {
    expect(() => parse("const a = ;\n")).toThrow(SyntaxError);
  });

  test("the source argument must be a string", () => {
    expect(() => parse(42)).toThrow(TypeError);
  });

  test("nodes, locations, positions and comments hold plain data properties, in the report's order", () => {
    const result = parse("// c\nconst a = 1;\n");
    const node = result.root.children[0];
    const comment = result.comments[0];
    const isPlainData = (object) => Object.keys(object).every((key) => {
      const descriptor = Object.getOwnPropertyDescriptor(object, key);
      return descriptor.writable && descriptor.enumerable && descriptor.configurable;
    });

    expect(Object.keys(node)).toEqual(["children", "kind", "start", "end", "loc"]);
    expect(Object.keys(node.loc)).toEqual(["start", "end"]);
    expect(Object.keys(node.loc.start)).toEqual(["line", "column"]);
    expect(Object.keys(comment)).toEqual(["kind", "start", "end", "loc"]);
    expect([node, node.loc, node.loc.start, node.loc.end, comment, comment.loc].every(isPlainData)).toBe(true);
  });

  test("nodes, locations, positions and comments have null prototypes", () => {
    const result = parse("// c\nconst a = 1;\n");
    const node = result.root.children[0];
    const comment = result.comments[0];

    expect([result.root, node, node.loc, node.loc.start, comment, comment.loc].map(Object.getPrototypeOf))
      .toEqual([null, null, null, null, null, null]);
    expect(Object.getPrototypeOf(result.root.children)).toBe(Array.prototype);
  });

  test("changing one parse's tree leaves the next parse's alone", () => {
    const first = parse("const a = 1;\n");
    first.root.kind = "x";
    first.root.children.length = 0;
    const second = parse("const a = 1;\n");

    expect(second.root.kind).toBe("Program");
    expect(second.root.children.length).toBe(1);
  });

  test("positions at the same line and column are still independent objects", () => {
    const result = parse("a;\nb;\n");
    const rootStart = result.root.loc.start;
    const childStart = result.root.children[0].loc.start;

    expect([rootStart.line, rootStart.column]).toEqual([childStart.line, childStart.column]);
    expect(rootStart).not.toBe(childStart);
    rootStart.column = 99;
    expect(childStart.column).toBe(1);
  });

  // The result arrays are new, so their elements are created with
  // CreateDataPropertyOrThrow (ES2026 §7.3.6), which never consults the
  // prototype chain: an index setter or a read-only index on Array.prototype
  // does not intercept them.
  test("children and comments ignore an index setter or a read-only index on Array.prototype", () => {
    let calls = 0;
    Object.defineProperty(Array.prototype, "0", {
      set() { calls += 1; },
      configurable: true,
    });
    Object.defineProperty(Array.prototype, "1", {
      value: "inherited",
      writable: false,
      configurable: true,
    });
    let result;
    try {
      result = parse("a;\nb;\n// c\n");
    } finally {
      delete Array.prototype[0];
      delete Array.prototype[1];
    }
    expect(calls).toBe(0);
    expect(kinds(result.root)).toEqual(["ExpressionStatement", "ExpressionStatement"]);
    expect(Object.hasOwn(result.root.children, 0)).toBe(true);
    expect(Object.hasOwn(result.root.children, 1)).toBe(true);
    expect(result.comments.length).toBe(1);
    expect(Object.hasOwn(result.comments, 0)).toBe(true);
  });

  test("a statement that starts with a template spanning lines starts at its backtick", () => {
    const result = parse("let y = 0;\n`A\nB`;\n");
    const statement = result.root.children[1];

    expect(statement.kind).toBe("ExpressionStatement");
    expect(result.source.slice(statement.start, statement.end)).toBe("`A\nB`;");
    expect(statement.loc.start).toEqual({ line: 2, column: 1 });
  });

  test("a statement that starts with a string with a line continuation starts at its quote", () => {
    const result = parse("let y = 0;\n\"A\\\nB\";\n");
    const statement = result.root.children[1];

    expect(statement.kind).toBe("ExpressionStatement");
    expect(result.source.slice(statement.start, statement.end)).toBe("\"A\\\nB\";");
    expect(statement.loc.start).toEqual({ line: 2, column: 1 });
  });

  test("preserves U+FFFE and U+FFFF in the parsed source", () => {
    const src = 'const x = "\uFFFF\uFFFE";';
    expect(parse(src).source).toBe(src);
  });

  // Every kind of character at the start, the middle and the end of a string
  // literal, a template, a line and a block comment: the text handed back is
  // the text given, code unit for code unit, and each statement, comment and
  // token covers the text written out for it.
  test("returns every code unit it was given, astral characters and lone surrogates included", () => {
    const characters = ["\u00E9", "\u4E2D", "\u{1F600}", "\uD800", "\uDBFF", "\uDC00", "\uDFFF", "\uFFFD", "\uFFFE", "\uFFFF", "\uFDD0", "\u0000"];
    for (const c of characters) {
      for (const text of [c + "ab", "a" + c + "b", "ab" + c]) {
        const src = `const s = "${text}";\nconst t = \`${text}\`;\n// ${text}\n/* ${text} */\n`;
        const result = parse(src, { tokens: true });
        const label = JSON.stringify(src);
        expect(`${label}: ${result.source === src}`).toBe(`${label}: true`);
        // each range against the text it should cover, written out: the
        // ranges after the character count it as the code units it takes
        const statements = result.root.children.map((node) => src.slice(node.start, node.end));
        expect(statements).toEqual([`const s = "${text}";`, `const t = \`${text}\`;`]);
        const comments = result.comments.map((comment) => src.slice(comment.start, comment.end));
        expect(comments).toEqual([`// ${text}`, `/* ${text} */`]);
        const literal = result.tokens.find((token) => token.type === "StringLiteral");
        expect(src.slice(literal.start, literal.end)).toBe(`"${text}"`);
        const template = result.tokens.find((token) => token.type === "NoSubstitutionTemplate");
        expect(src.slice(template.start, template.end)).toBe(`\`${text}\``);
        const names = result.tokens
          .filter((token) => token.type === "Identifier")
          .map((token) => src.slice(token.start, token.end));
        expect(names).toEqual(["s", "t"]);
      }
    }
  });
});

// ES2027 §16.1.1 ScriptBody and §8.6.6 ContainsUsing.
describe("ast.parse using declaration source goals", () => {
  test("rejects using declarations at a script's top level", () => {
    expect(() => parse("using r = null;", { module: false })).toThrow(SyntaxError);
    expect(() => parse("await using r = null;", { module: false })).toThrow(SyntaxError);
  });

  test("accepts module top-level and script block declarations", () => {
    expect(parse("using r = null;", { module: true }).root.children.length).toBe(1);
    expect(parse("await using r = null;", { module: true }).root.children.length).toBe(1);
    expect(parse("{ using r = null; }", { module: false }).root.children.length).toBe(1);
  });

  test("preserves U+FFFF and U+FFFE in syntax error messages", () => {
    let caught = null;
    try {
      parse("const \uFFFF\uFFFE = 1; const \uFFFF\uFFFE = 2;");
    } catch (error) {
      caught = error;
    }
    expect(caught instanceof SyntaxError).toBe(true);
    expect(caught.message).toContain("\uFFFF\uFFFE");
  });

  test("rejects lone surrogates in source text with a SyntaxError", () => {
    expect(() => parse("1 + \uD800 2")).toThrow(SyntaxError);
  });

  test("a string that names a property, a member or a module holds no \\1 or \\8, as a string expression does not", () => {
    const messageOf = (source) => {
      try {
        parse(source);
      } catch (error) {
        expect(error instanceof SyntaxError).toBe(true);
        return error.message;
      }
      return "parsed";
    };
    const decimal = "Strict mode string literals must not contain decimal escapes";

    expect(messageOf('const s = "a\\1";')).toBe(`${decimal} (1:11)`);
    expect(messageOf('const o = { "a\\1": 1 };')).toBe(`${decimal} (1:13)`);
    expect(messageOf('class C { "\\8"() {} }')).toBe(`${decimal} (1:11)`);
    expect(messageOf('import x from "./m\\1.js";')).toBe(`${decimal} (1:15)`);
  });
});
