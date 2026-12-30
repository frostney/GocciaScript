/*---
description: goccia:ast with expressions on reports erased type syntax as nodes with ranges, children of what they annotate
features: [Goccia, experimental-ast]
---*/

import { parse } from "goccia:ast";

const parseTypes = (source, options = {}) =>
  parse(source, { fileName: "types.ts", ...options, expressions: true });

const find = (node, kind) => {
  if (node.kind === kind) {
    return node;
  }

  return node.children.reduce(
    (found, child) => found ?? find(child, kind),
    undefined,
  );
};

const findAll = (node, kind) => [
  ...(node.kind === kind ? [node] : []),
  ...node.children.flatMap((child) => findAll(child, kind)),
];

const all = (node) => [node, ...node.children.flatMap(all)];

const text = (result, node) => result.source.slice(node.start, node.end);

/** `kind(text)` of every child, in order. */
const shapeOf = (result, node) =>
  node.children.map((child) => `${child.kind}(${text(result, child)})`);

/** `kind(text)` of a node and everything beneath it, depth first. */
const treeOf = (result, node) =>
  all(node).map((each) => `${each.kind}(${text(result, each)})`);

describe("ast.parse with expressions: type syntax", () => {
  test("a union of string literal types reports each literal with its quotes", () => {
    const result = parseTypes("type Shade = 'light' | \"dark\";\n");
    const alias = result.root.children[0];

    expect(alias.kind).toBe("TypeAliasDeclaration");
    expect(treeOf(result, alias.children[0])).toEqual([
      "TSUnionType('light' | \"dark\")",
      "TSLiteralType('light')",
      "StringLiteral('light')",
      "TSLiteralType(\"dark\")",
      "StringLiteral(\"dark\")",
    ]);
  });

  test("a leading `|` belongs to the union", () => {
    const result = parseTypes("type Mode =\n  | 'read'\n  | 'write';\n");
    const union = find(result.root, "TSUnionType");

    expect(text(result, union)).toBe("| 'read'\n  | 'write'");
    expect(union.children.map((child) => child.kind)).toEqual([
      "TSLiteralType",
      "TSLiteralType",
    ]);
  });

  test("an object type reports its members, each ending before its separator", () => {
    const source =
      "type Crate = {\n  readonly id: string;\n  'shelf-label'?: number,\n  2: boolean;\n  [slot]: Item;\n  open(lid: Lid): void;\n  (count: number): Crate;\n  new (size: number): Crate;\n  [key: string]: unknown,\n};\n";
    const result = parseTypes(source);
    const literal = find(result.root, "TSTypeLiteral");

    expect(shapeOf(result, literal)).toEqual([
      "TSPropertySignature(readonly id: string)",
      "TSPropertySignature('shelf-label'?: number)",
      "TSPropertySignature(2: boolean)",
      "TSPropertySignature([slot]: Item)",
      "TSMethodSignature(open(lid: Lid): void)",
      "TSCallSignatureDeclaration((count: number): Crate)",
      "TSConstructSignatureDeclaration(new (size: number): Crate)",
      "TSIndexSignature([key: string]: unknown)",
    ]);
    expect(
      result.source.slice(literal.children.at(-1).end, literal.end),
    ).toBe(",\n}");
  });

  test("a member's static key is a node, and a computed member is flagged", () => {
    const result = parseTypes(
      "type Crate = { id: 1; 'shelf-label': 2; 3: 3; [slot]: 4; get size(): number };\n",
    );
    const members = findAll(result.root, "TSPropertySignature").concat(
      findAll(result.root, "TSMethodSignature"),
    );

    expect(members.map((member) => member.computed)).toEqual([
      false,
      false,
      false,
      true,
      false,
    ]);
    expect(members.map((member) => member.children[0].kind)).toEqual([
      "Identifier",
      "StringLiteral",
      "NumericLiteral",
      "TSTypeAnnotation",
      "Identifier",
    ]);
    expect(text(result, members[1].children[0])).toBe("'shelf-label'");
  });

  test("a tuple reports its elements: named, optional and rest", () => {
    const result = parseTypes(
      "type Row = [first: string, second?: number, Flag?, ...rest: boolean[]];\n",
    );
    const tuple = find(result.root, "TSTupleType");

    expect(shapeOf(result, tuple)).toEqual([
      "TSNamedTupleMember(first: string)",
      "TSNamedTupleMember(second?: number)",
      "TSOptionalType(Flag?)",
      "TSRestType(...rest: boolean[])",
    ]);
    expect(treeOf(result, tuple.children[3]).slice(1)).toEqual([
      "TSNamedTupleMember(rest: boolean[])",
      "TSArrayType(boolean[])",
      "TSBooleanKeyword(boolean)",
    ]);
  });

  test("type arguments are a list of types, and `>>` closes two of them", () => {
    const result = parseTypes("let shelves: Map<string, Array<Crate>>;\n");
    const lists = findAll(result.root, "TSTypeParameterInstantiation");

    expect(lists.map((list) => text(result, list))).toEqual([
      "<string, Array<Crate>>",
      "<Crate>",
    ]);
    expect(shapeOf(result, lists[0])).toEqual([
      "TSStringKeyword(string)",
      "TSTypeReference(Array<Crate>)",
    ]);
  });

  test("a call's and a constructor's type arguments are their children, between callee and arguments", () => {
    const result = parseTypes(
      "const crates = load<Crate, 'fresh'>(shelf);\nconst index = new Map<string, Crate>();\n",
    );
    const call = find(result.root, "CallExpression");
    const construct = find(result.root, "NewExpression");

    expect(shapeOf(result, call)).toEqual([
      "Identifier(load)",
      "TSTypeParameterInstantiation(<Crate, 'fresh'>)",
      "Identifier(shelf)",
    ]);
    expect(shapeOf(result, construct)).toEqual([
      "Identifier(Map)",
      "TSTypeParameterInstantiation(<string, Crate>)",
    ]);
    expect(find(call, "StringLiteral")).toBeDefined();
  });

  test("a template literal type in call and constructor type arguments is a type, and an expression template is not", () => {
    const result = parseTypes(
      "const id = load<`crate-${number}`>(shelf);\nconst box = new Box<`t${Kind}`, Crate>();\nconst cmp = a < `x${1 + 2}` > (c);\n",
    );
    const call = find(result.root, "CallExpression");
    const construct = find(result.root, "NewExpression");

    expect(shapeOf(result, call)).toEqual([
      "Identifier(load)",
      "TSTypeParameterInstantiation(<`crate-${number}`>)",
      "Identifier(shelf)",
    ]);
    expect(treeOf(result, find(call, "TSTemplateLiteralType"))).toEqual([
      "TSTemplateLiteralType(`crate-${number}`)",
      "TSNumberKeyword(number)",
    ]);
    expect(shapeOf(result, find(construct, "TSTypeParameterInstantiation"))).toEqual([
      "TSTemplateLiteralType(`t${Kind}`)",
      "TSTypeReference(Crate)",
    ]);
    expect(findAll(result.root, "TemplateLiteral").map((node) => text(result, node))).toEqual([
      "`x${1 + 2}`",
    ]);
  });

  test("type arguments before a template inside new attach to the tagged template, and trailing ones to new", () => {
    const result = parseTypes(
      "const instance = new A<number>`t`<string>(1);\n",
    );
    const construct = find(result.root, "NewExpression");
    const tagged = find(construct, "TaggedTemplateExpression");

    expect(shapeOf(result, construct)).toEqual([
      "TaggedTemplateExpression(A<number>`t`)",
      "TSTypeParameterInstantiation(<string>)",
      "NumericLiteral(1)",
    ]);
    expect(shapeOf(result, tagged)).toEqual([
      "Identifier(A)",
      "TSTypeParameterInstantiation(<number>)",
    ]);
  });

  test("a mapped type with a template literal type in a call's type arguments is a type", () => {
    const result = parseTypes("const labels = load<{ [K in Kind as `crate-${K}`]-?: Crate }>(shelf);\n");
    const call = find(result.root, "CallExpression");

    expect(shapeOf(result, call)).toEqual([
      "Identifier(load)",
      "TSTypeParameterInstantiation(<{ [K in Kind as `crate-${K}`]-?: Crate }>)",
      "Identifier(shelf)",
    ]);
    expect(treeOf(result, find(call, "TSMappedType"))).toEqual([
      "TSMappedType({ [K in Kind as `crate-${K}`]-?: Crate })",
      "TSTypeReference(Kind)",
      "TSTemplateLiteralType(`crate-${K}`)",
      "TSTypeReference(K)",
      "TSTypeReference(Crate)",
    ]);
  });

  test("the type arguments of a call inside another call's arguments stay with their own call", () => {
    const result = parseTypes("pack<Box>(wrap<Paper>(item));\n");
    const calls = findAll(result.root, "CallExpression");

    expect(calls.map((call) => shapeOf(result, call)[1])).toEqual([
      "TSTypeParameterInstantiation(<Box>)",
      "TSTypeParameterInstantiation(<Paper>)",
    ]);
  });

  test("type parameters report their constraint and default", () => {
    const result = parseTypes(
      "function stack<const T extends Crate = Crate, U>(top: T): U { return top as U; }\n",
    );
    const declaration = find(result.root, "TSTypeParameterDeclaration");

    expect(treeOf(result, declaration)).toEqual([
      "TSTypeParameterDeclaration(<const T extends Crate = Crate, U>)",
      "TSTypeParameter(const T extends Crate = Crate)",
      "TSTypeReference(Crate)",
      "TSTypeReference(Crate)",
      "TSTypeParameter(U)",
    ]);
  });

  test("functions, arrows, methods and classes hold their type parameters and return type", () => {
    const source = [
      "function first<T>(items: T[]): T { return items[0]; }",
      "const last = <T,>(items: T[]): T => items[items.length - 1];",
      "class Shelf<T> extends Rack<T> implements Store<T>, Labelled {",
      "  label: string = '';",
      "  get size(): number { return 0; }",
      "  take<K extends keyof T>(key: K): T[K] { return this.items[key]; }",
      "}",
    ].join("\n");
    const result = parseTypes(`${source}\n`);
    const [declaration, variable, shelf] = result.root.children;
    const arrow = find(variable, "ArrowFunctionExpression");
    const members = shelf.children.filter((child) =>
      ["PropertyDefinition", "MethodDefinition"].includes(child.kind),
    );

    expect(shapeOf(result, declaration)).toEqual([
      "TSTypeParameterDeclaration(<T>)",
      "Parameter(items: T[])",
      "TSTypeAnnotation(: T)",
      "BlockStatement({ return items[0]; })",
    ]);
    expect(shapeOf(result, arrow).slice(0, 3)).toEqual([
      "TSTypeParameterDeclaration(<T,>)",
      "Parameter(items: T[])",
      "TSTypeAnnotation(: T)",
    ]);
    expect(shapeOf(result, shelf).slice(0, 5)).toEqual([
      "TSTypeParameterDeclaration(<T>)",
      "Identifier(Rack)",
      "TSTypeParameterInstantiation(<T>)",
      "TSClassImplements(Store<T>)",
      "TSClassImplements(Labelled)",
    ]);
    expect(members.map((member) => shapeOf(result, member))).toEqual([
      ["Identifier(label)", "TSTypeAnnotation(: string)", "StringLiteral('')"],
      ["Identifier(size)", "TSTypeAnnotation(: number)", "BlockStatement({ return 0; })"],
      [
        "Identifier(take)",
        "TSTypeParameterDeclaration(<K extends keyof T>)",
        "Parameter(key: K)",
        "TSTypeAnnotation(: T[K])",
        "BlockStatement({ return this.items[key]; })",
      ],
    ]);
  });

  test("a parameter's annotation is its child, after its pattern and before its default", () => {
    const result = parseTypes(
      "const open = ({ lid }: Crate, depth: number = 1, ...rest: Item[]) => lid;\n",
    );
    const parameters = findAll(result.root, "Parameter");

    expect(parameters.map((parameter) => shapeOf(result, parameter))).toEqual([
      ["ObjectPattern({ lid })", "TSTypeAnnotation(: Crate)"],
      ["TSTypeAnnotation(: number)", "NumericLiteral(1)"],
      ["TSTypeAnnotation(: Item[])"],
    ]);
  });

  test("a variable's annotation is a child of its declaration, between its name and initializer", () => {
    const result = parseTypes("let count: number = 1, label: string;\n");

    expect(shapeOf(result, result.root.children[0])).toEqual([
      "TSTypeAnnotation(: number)",
      "NumericLiteral(1)",
      "TSTypeAnnotation(: string)",
    ]);
  });

  test("an assertion's type follows the expression it asserts", () => {
    const result = parseTypes(
      "use(crate as Crate<'fresh'>, list satisfies Item[], 'k' as const);\n",
    );
    const args = find(result.root, "CallExpression").children.slice(1);

    expect(args.map((arg) => shapeOf(result, arg))).toEqual([
      ["Identifier(crate)", "TSTypeReference(Crate<'fresh'>)"],
      ["Identifier(list)", "TSArrayType(Item[])"],
      ["StringLiteral('k')", "TSTypeReference(const)"],
    ]);
  });

  test("function and constructor types report their parameters and the type after `=>`", () => {
    const result = parseTypes(
      "type Handler = (this: Window, event: Event, ...extra: unknown[]) => void;\ntype Maker = abstract new <T>(size: T) => Crate;\n",
    );
    const [handler, maker] = result.root.children.map((alias) => alias.children[0]);

    expect(shapeOf(result, handler)).toEqual([
      "Parameter(this: Window)",
      "Parameter(event: Event)",
      "Parameter(...extra: unknown[])",
      "TSTypeAnnotation(=> void)",
    ]);
    expect(findAll(handler, "Parameter").map((parameter) => parameter.rest)).toEqual([
      false,
      false,
      true,
    ]);
    expect(maker.kind).toBe("TSConstructorType");
    expect(shapeOf(result, maker)).toEqual([
      "TSTypeParameterDeclaration(<T>)",
      "Parameter(size: T)",
      "TSTypeAnnotation(=> Crate)",
    ]);
  });

  test("an indexed access reports its object type and its key", () => {
    const result = parseTypes("type Label = Crate[\"label\"][number];\n");
    const outer = find(result.root, "TSIndexedAccessType");

    expect(treeOf(result, outer)).toEqual([
      "TSIndexedAccessType(Crate[\"label\"][number])",
      "TSIndexedAccessType(Crate[\"label\"])",
      "TSTypeReference(Crate)",
      "TSLiteralType(\"label\")",
      "StringLiteral(\"label\")",
      "TSNumberKeyword(number)",
    ]);
  });

  test("an interface reports its type parameters, heritage and body", () => {
    const result = parseTypes(
      "export interface Crate<T> extends Box<T>, Labelled {\n  contents: T;\n}\n",
    );
    const crate = result.root.children[0];

    expect(crate.kind).toBe("ExportInterfaceDeclaration");
    expect(shapeOf(result, crate)).toEqual([
      "TSTypeParameterDeclaration(<T>)",
      "TSInterfaceHeritage(Box<T>)",
      "TSInterfaceHeritage(Labelled)",
      "TSInterfaceBody({\n  contents: T;\n})",
    ]);
  });

  test("a default-exported interface reports its type parameters, heritage and body", () => {
    const result = parseTypes(
      "export default interface Crate<T> extends Box<T>, Labelled {\n  contents: T;\n}\nconst after = 1;\n",
    );
    const [crate, after] = result.root.children;

    expect(crate.kind).toBe("ExportInterfaceDeclaration");
    expect(shapeOf(result, crate)).toEqual([
      "TSTypeParameterDeclaration(<T>)",
      "TSInterfaceHeritage(Box<T>)",
      "TSInterfaceHeritage(Labelled)",
      "TSInterfaceBody({\n  contents: T;\n})",
    ]);
    expect(after.kind).toBe("VariableDeclaration");
  });

  test("an interface whose type parameter defaults to an object type ends at its own body", () => {
    const result = parseTypes(
      "interface Box<T = {}> extends Base<{ id: string }> {\n  contents: T;\n}\nconst after = 1;\n",
    );
    const [box, after] = result.root.children;

    expect(box.kind).toBe("InterfaceDeclaration");
    expect(shapeOf(result, box)).toEqual([
      "TSTypeParameterDeclaration(<T = {}>)",
      "TSInterfaceHeritage(Base<{ id: string }>)",
      "TSInterfaceBody({\n  contents: T;\n})",
    ]);
    expect(after.kind).toBe("VariableDeclaration");
  });

  test("a mapped type reports its constraint, name type and value type", () => {
    const result = parseTypes(
      "type Getters = { readonly [K in keyof Crate as `get${K}`]?: Crate[K] };\n",
    );

    expect(treeOf(result, result.root.children[0].children[0])).toEqual([
      "TSMappedType({ readonly [K in keyof Crate as `get${K}`]?: Crate[K] })",
      "TSTypeOperator(keyof Crate)",
      "TSTypeReference(Crate)",
      "TSTemplateLiteralType(`get${K}`)",
      "TSTypeReference(K)",
      "TSIndexedAccessType(Crate[K])",
      "TSTypeReference(Crate)",
      "TSTypeReference(K)",
    ]);
  });

  test("a conditional type reports its four types, and infer its parameter", () => {
    const result = parseTypes("type Item<T> = T extends Array<infer U> ? U : never;\n");

    expect(treeOf(result, find(result.root, "TSConditionalType"))).toEqual([
      "TSConditionalType(T extends Array<infer U> ? U : never)",
      "TSTypeReference(T)",
      "TSTypeReference(Array<infer U>)",
      "TSTypeParameterInstantiation(<infer U>)",
      "TSInferType(infer U)",
      "TSTypeParameter(U)",
      "TSTypeReference(U)",
      "TSNeverKeyword(never)",
    ]);
  });

  test("type queries, import types and type operators", () => {
    const result = parseTypes(
      "type A = typeof shelf.crate;\ntype B = import(\"./crate\").Crate<string>;\ntype C = unique symbol;\ntype D = readonly (string | number)[];\n",
    );
    const types = result.root.children.map((alias) => treeOf(result, alias.children[0]));

    expect(types).toEqual([
      ["TSTypeQuery(typeof shelf.crate)"],
      [
        "TSImportType(import(\"./crate\").Crate<string>)",
        "TSLiteralType(\"./crate\")",
        "StringLiteral(\"./crate\")",
        "TSTypeParameterInstantiation(<string>)",
        "TSStringKeyword(string)",
      ],
      ["TSTypeOperator(unique symbol)", "TSSymbolKeyword(symbol)"],
      [
        "TSTypeOperator(readonly (string | number)[])",
        "TSArrayType((string | number)[])",
        "TSParenthesizedType((string | number))",
        "TSUnionType(string | number)",
        "TSStringKeyword(string)",
        "TSNumberKeyword(number)",
      ],
    ]);
  });

  test("literal types hold their literal; a negative number's literal is the number", () => {
    const result = parseTypes("type Flag = -1 | 2n | true | `plain` | null;\n");
    const union = find(result.root, "TSUnionType");

    expect(union.children.map((member) => treeOf(result, member))).toEqual([
      ["TSLiteralType(-1)", "NumericLiteral(1)"],
      ["TSLiteralType(2n)", "BigIntLiteral(2n)"],
      ["TSLiteralType(true)", "BooleanLiteral(true)"],
      ["TSLiteralType(`plain`)", "TemplateLiteral(`plain`)"],
      ["TSNullKeyword(null)"],
    ]);
  });

  test("a type predicate is the return type's type", () => {
    const result = parseTypes(
      "function isCrate(value: unknown): value is Crate { return true; }\nfunction check(value: unknown): asserts value is string {}\n",
    );

    expect(
      findAll(result.root, "TSTypePredicate").map((node) => treeOf(result, node)),
    ).toEqual([
      ["TSTypePredicate(value is Crate)", "TSTypeReference(Crate)"],
      ["TSTypePredicate(asserts value is string)", "TSStringKeyword(string)"],
    ]);
  });

  test("a tagged template's and a bare `new`'s type arguments are their children", () => {
    const result = parseTypes("const query = sql<Row>`select 1`;\nconst box = new Box<Crate>;\n");

    expect(shapeOf(result, find(result.root, "TaggedTemplateExpression"))).toEqual([
      "Identifier(sql)",
      "TSTypeParameterInstantiation(<Row>)",
    ]);
    expect(shapeOf(result, find(result.root, "NewExpression"))).toEqual([
      "Identifier(Box)",
      "TSTypeParameterInstantiation(<Crate>)",
    ]);
  });

  test("`>>>` closes three type argument lists, each ending at its own `>`", () => {
    const result = parseTypes("let deep: A<B<C<D>>>;\n");

    expect(
      findAll(result.root, "TSTypeParameterInstantiation").map((list) => text(result, list)),
    ).toEqual(["<B<C<D>>>", "<C<D>>", "<D>"]);
  });

  test("`<<` opens a type argument list and the type parameters of the generic function type that comes first in it", () => {
    const result = parseTypes("let fns: Array<<T>(x: T) => T> = [];\n");

    expect(treeOf(result, find(result.root, "TSTypeReference"))).toEqual([
      "TSTypeReference(Array<<T>(x: T) => T>)",
      "TSTypeParameterInstantiation(<<T>(x: T) => T>)",
      "TSFunctionType(<T>(x: T) => T)",
      "TSTypeParameterDeclaration(<T>)",
      "TSTypeParameter(T)",
      "Parameter(x: T)",
      "TSTypeAnnotation(: T)",
      "TSTypeReference(T)",
      "TSTypeAnnotation(=> T)",
      "TSTypeReference(T)",
    ]);
  });

  test("`<<` in an asserted type opens the same two lists", () => {
    const result = parseTypes("const fns = [] as Array<<T>(x: T) => T>;\n");
    const assertion = find(result.root, "TSAsExpression");

    expect(shapeOf(result, assertion)).toEqual([
      "ArrayExpression([])",
      "TSTypeReference(Array<<T>(x: T) => T>)",
    ]);
    expect(shapeOf(result, find(assertion, "TSTypeParameterInstantiation"))).toEqual([
      "TSFunctionType(<T>(x: T) => T)",
    ]);
  });

  test("lists opened by `<<` and closed by `>>` each end at their own `>`", () => {
    const result = parseTypes(
      "let byName: Map<string, Array<<T extends Set<string>>(x: T) => T>> = new Map();\n",
    );

    expect(
      findAll(result.root, "TSTypeParameterInstantiation").map((list) => text(result, list)),
    ).toEqual([
      "<string, Array<<T extends Set<string>>(x: T) => T>>",
      "<<T extends Set<string>>(x: T) => T>",
      "<string>",
    ]);
    expect(text(result, find(result.root, "TSTypeParameterDeclaration"))).toBe(
      "<T extends Set<string>>",
    );
  });

  test("`<<` opens the two lists in a type alias and in an interface member", () => {
    const result = parseTypes(
      "type Fns = Array<<T>(x: T) => T>;\ninterface Holder { fns: Array<<T>(x: T) => T>; size: number }\n",
    );
    const [alias, holder] = result.root.children;

    expect(treeOf(result, alias.children[0]).slice(0, 4)).toEqual([
      "TSTypeReference(Array<<T>(x: T) => T>)",
      "TSTypeParameterInstantiation(<<T>(x: T) => T>)",
      "TSFunctionType(<T>(x: T) => T)",
      "TSTypeParameterDeclaration(<T>)",
    ]);
    expect(shapeOf(result, find(holder, "TSInterfaceBody"))).toEqual([
      "TSPropertySignature(fns: Array<<T>(x: T) => T>)",
      "TSPropertySignature(size: number)",
    ]);
  });

  test("a `<<` with no generic function type's head after it is a SyntaxError in a type alias", () => {
    // A type alias's type is read by the type grammar (ADR 0356), and
    // TypeScript refuses both aliases.
    const errorOf = (source) => {
      try {
        parseTypes(source);
      } catch (error) {
        return error;
      }
      return null;
    };
    const opened = errorOf("type Opened = Array<<T>>;\n");
    const shifted = errorOf("type Shifted = A << B;\n");

    expect(opened instanceof SyntaxError).toBe(true);
    expect(opened.message).toContain('Unexpected ">>" after the type "T"');
    expect(shifted instanceof SyntaxError).toBe(true);
    expect(shifted.message).toContain('Unexpected ";" after the type "B"');
  });

  test("array and indexed access chains apply left to right", () => {
    const result = parseTypes("let grid: Cell[][];\nlet pick: Crate['a'][0];\n");

    expect(findAll(result.root, "TSArrayType").map((node) => text(result, node))).toEqual([
      "Cell[][]",
      "Cell[]",
    ]);
    expect(
      findAll(result.root, "TSIndexedAccessType").map((node) => text(result, node)),
    ).toEqual(["Crate['a'][0]", "Crate['a']"]);
  });

  test("a computed key reports its literal, and only a literal", () => {
    const result = parseTypes("type Crate = { ['lid-color']: string; [Symbol.iterator](): void };\n");
    const literal = find(result.root, "TSTypeLiteral");

    expect(literal.children.map((member) => shapeOf(result, member))).toEqual([
      ["StringLiteral('lid-color')", "TSTypeAnnotation(: string)"],
      ["TSTypeAnnotation(: void)"],
    ]);
    expect(literal.children.map((member) => member.computed)).toEqual([true, true]);
  });

  test("an infer constraint in a conditional's extends clause keeps the branches", () => {
    const result = parseTypes("type Pick<T> = T extends infer U extends string ? 'a' : 'b';\n");

    expect(shapeOf(result, find(result.root, "TSConditionalType"))).toEqual([
      "TSTypeReference(T)",
      "TSInferType(infer U extends string)",
      "TSLiteralType('a')",
      "TSLiteralType('b')",
    ]);
  });

  test("intersections, function types, this and the predefined types", () => {
    const result = parseTypes(
      "type A = Crate & { lid: this } & ((size: bigint) => void);\ntype B = [any, unknown, object, undefined, never, null, intrinsic];\n",
    );
    const [intersection, tuple] = result.root.children.map((alias) => alias.children[0]);

    expect(shapeOf(result, intersection)).toEqual([
      "TSTypeReference(Crate)",
      "TSTypeLiteral({ lid: this })",
      "TSParenthesizedType(((size: bigint) => void))",
    ]);
    expect(find(intersection, "TSThisType")).toBeDefined();
    expect(treeOf(result, find(intersection, "TSFunctionType")).slice(1)).toEqual([
      "Parameter(size: bigint)",
      "TSTypeAnnotation(: bigint)",
      "TSBigIntKeyword(bigint)",
      "TSTypeAnnotation(=> void)",
      "TSVoidKeyword(void)",
    ]);
    expect(tuple.children.map((element) => element.kind)).toEqual([
      "TSAnyKeyword",
      "TSUnknownKeyword",
      "TSObjectKeyword",
      "TSUndefinedKeyword",
      "TSNeverKeyword",
      "TSNullKeyword",
      "TSIntrinsicKeyword",
    ]);
  });

  test("annotations sit under what they annotate, wherever the parser accepts them", () => {
    const cases = [
      ["const f = function (a: A): R { return a; };", "FunctionExpression", ["Parameter", "TSTypeAnnotation", "BlockStatement"]],
      ["const f = async function* (a: A): R {};", "FunctionExpression", ["Parameter", "TSTypeAnnotation", "BlockStatement"]],
      ["const o = { get size(): number { return 1; }, set size(v: number) {} };", "ObjectExpression", null],
      ["class K { static #count: number = 0; accessor label: string = ''; }", "ClassDeclaration", null],
      ["const f = (r: Res) => { using handle: Handle = open(r); };", "UsingDeclaration", ["TSTypeAnnotation", "CallExpression"]],
      ["let pending!: number;", "VariableDeclaration", ["TSTypeAnnotation"]],
      ["const v = shelf?.pick<Crate>(1);", "CallExpression", ["MemberExpression", "TSTypeParameterInstantiation", "NumericLiteral"]],
    ];

    cases.forEach(([source, kind, shape]) => {
      const result = parseTypes(`${source}\n`);
      const node = find(result.root, kind);

      if (shape) {
        expect(node.children.map((child) => child.kind)).toEqual(shape);
      }
    });

    const object = find(parseTypes(`${cases[2][0]}\n`).root, "ObjectExpression");
    expect(findAll(object, "TSTypeAnnotation").length).toBe(2);
    const members = find(parseTypes(`${cases[3][0]}\n`).root, "ClassDeclaration").children;
    expect(members.map((member) => member.children.map((child) => child.kind))).toEqual([
      ["Identifier", "TSTypeAnnotation", "NumericLiteral"],
      ["Identifier", "TSTypeAnnotation", "StringLiteral"],
    ]);
  });

  test("shapes the parser reads speculatively still parse with types recorded", () => {
    [
      "x = c ? (a, b) : d << 2;",
      "x = a < b > c;",
      "x = c ? (y) : z;",
      "x = a < b && c > (d);",
      "x = c ? (l) => ({ k: 1 }) : (l) => 2;",
    ].forEach((source) => {
      const result = parseTypes(`${source}\n`);

      expect(result.root.children[0].kind).toBe("ExpressionStatement");
      expect(all(result.root).filter((node) => node.kind.startsWith("TS"))).toEqual([]);
    });
  });

  test("a template literal type inside brackets does not end them early", () => {
    const result = parseTypes(
      "type Handler = (id: `user-${string}`, [key]: [`k-${number}`]) => void;\ntype Keyed = { [`k-${1}`]: string };\n",
    );
    const handler = result.root.children[0].children[0];

    expect(handler.kind).toBe("TSFunctionType");
    expect(shapeOf(result, handler)).toEqual([
      "Parameter(id: `user-${string}`)",
      "Parameter([key]: [`k-${number}`])",
      "TSTypeAnnotation(=> void)",
    ]);
    expect(text(result, find(result.root.children[1], "TSPropertySignature"))).toBe(
      "[`k-${1}`]: string",
    );
  });

  test("a catch parameter's annotation is a child of the try statement", () => {
    const result = parseTypes("try { open(); } catch (error: unknown) { log(error); }\n");

    expect(shapeOf(result, result.root.children[0]).map((shape) => shape.split("(")[0])).toEqual([
      "BlockStatement",
      "TSTypeAnnotation",
      "BlockStatement",
    ]);
  });

  test("with jsx on, types are measured in the file", () => {
    const source =
      "const Row = ({ label }: { label: string }): Element => <span title={label}>{label}</span>;\n";
    const result = parseTypes(source, { jsx: true, fileName: "row.tsx" });

    expect(findAll(result.root, "TSTypeAnnotation").map((node) => text(result, node))).toEqual([
      ": { label: string }",
      ": string",
      ": Element",
    ]);
  });

  test("with jsx on, an element's type arguments are its first child", () => {
    const source =
      "const view = <Select<Map<string, () => void>, 'a' | \"b\"> value={v}><Item<-1> /></Select>;\n";
    for (const fileName of ["view.tsx", "view.jsx", "view.js", "view.mjs"]) {
      const result = parseTypes(source, { jsx: true, fileName });
      const [outer, inner] = findAll(result.root, "JSXElement");

      expect(text(result, outer)).toBe(source.slice(source.indexOf("<Select"), source.lastIndexOf(";")));
      expect(shapeOf(result, outer)).toEqual([
        "TSTypeParameterInstantiation(<Map<string, () => void>, 'a' | \"b\">)",
        "Identifier(v)",
        "JSXElement(<Item<-1> />)",
      ]);
      expect(treeOf(result, outer.children[0])).toEqual([
        "TSTypeParameterInstantiation(<Map<string, () => void>, 'a' | \"b\">)",
        "TSTypeReference(Map<string, () => void>)",
        "TSTypeParameterInstantiation(<string, () => void>)",
        "TSStringKeyword(string)",
        "TSFunctionType(() => void)",
        "TSTypeAnnotation(=> void)",
        "TSVoidKeyword(void)",
        "TSUnionType('a' | \"b\")",
        "TSLiteralType('a')",
        "StringLiteral('a')",
        "TSLiteralType(\"b\")",
        "StringLiteral(\"b\")",
      ]);
      expect(treeOf(result, inner)).toEqual([
        "JSXElement(<Item<-1> />)",
        "TSTypeParameterInstantiation(<-1>)",
        "TSLiteralType(-1)",
        "NumericLiteral(1)",
      ]);
      expect(all(result.root).filter((node) => node.kind === "Identifier").map((node) => text(result, node)))
        .toEqual(["v"]);
    }
  });

  test("with jsx on, a list that opens with a generic function type is measured in the file", () => {
    const source = "const view = <Select<<T>(x: T) => T, '<<'> v={1} />;\n";
    const result = parseTypes(source, { jsx: true, fileName: "view.tsx" });

    expect(treeOf(result, find(result.root, "TSTypeParameterInstantiation"))).toEqual([
      "TSTypeParameterInstantiation(<<T>(x: T) => T, '<<'>)",
      "TSFunctionType(<T>(x: T) => T)",
      "TSTypeParameterDeclaration(<T>)",
      "TSTypeParameter(T)",
      "Parameter(x: T)",
      "TSTypeAnnotation(: T)",
      "TSTypeReference(T)",
      "TSTypeAnnotation(=> T)",
      "TSTypeReference(T)",
      "TSLiteralType('<<')",
      "StringLiteral('<<')",
    ]);
  });

  test("with jsx on, an empty, unclosed or closing-tag type argument list is a SyntaxError", () => {
    for (const source of [
      "const e = <F<> />;\n",
      "const e = <F<string\n",
      "const e = (<F<string a={1} />);\n",
      "const e = <F<string>></F<string>>;\n",
    ]) {
      expect(() => parseTypes(source, { jsx: true, fileName: "view.tsx" })).toThrow(SyntaxError);
    }
  });

  const opensArrow = (source) => {
    const result = parseTypes(source, { jsx: true, fileName: "C.tsx" });

    expect(find(result.root, "JSXElement")).toBe(undefined);
    expect(find(result.root, "ArrowFunctionExpression")).not.toBe(undefined);
    return text(result, find(result.root, "TSTypeParameterDeclaration"));
  };

  const keepsElement = (source) => {
    const result = parseTypes(source, { jsx: true, fileName: "C.tsx" });

    expect(find(result.root, "JSXElement")).not.toBe(undefined);
    expect(find(result.root, "TSTypeParameterDeclaration")).toBe(undefined);
  };

  test("with jsx on, a constrained type parameter list opens a generic arrow, as in TypeScript", () => {
    const head = "type P = { a: number };\n";
    for (const source of [
      `${head}export const f = <K extends keyof P>(field: K) => field;\nexport const o = { ["x"]: 1 };\n`,
      `${head}export const f = <K extends keyof P>(field: K) => { const o = { [field]: 1 }; return o; };\n`,
      `${head}export const f = <K extends keyof P>(\n  field: K,\n  value: NonNullable<P[K]>,\n) => { return { [field]: value }; };\n`,
    ]) {
      expect(opensArrow(source)).toBe("<K extends keyof P>");
    }
  });

  /** Whether parsing `source` as .tsx reads an element: a JSX node in the tree, or a JSX scan error. */
  const readsElement = (source) => {
    try {
      const result = parseTypes(source, { jsx: true, fileName: "C.tsx" });
      return find(result.root, "JSXElement") !== undefined;
    } catch (error) {
      expect(error instanceof SyntaxError).toBe(true);
      return error.message.startsWith("JSX:");
    }
  };

  test("with jsx on, extends before == or => is not an attribute, as in TypeScript", () => {
    expect(readsElement("const f = <T extends == 1>(x: T) => x;\n")).toBe(false);
    expect(readsElement("const f = <T extends => 1>(x: T) => x;\n")).toBe(false);
  });

  test("with jsx on, extends before /= is not an attribute, as in TypeScript", () => {
    expect(readsElement("const f = <T extends /= 1>(x: T) => x;\n")).toBe(false);
  });

  test("with jsx on, a line break between extends and its constraint is skipped", () => {
    expect(opensArrow("const f = <T extends\n  object>(x: T) => x;\n")).toBe("<T extends\n  object>");
  });

  test("with jsx on, a constrained const type parameter opens a generic arrow", () => {
    expect(opensArrow("const f = <const K extends keyof P>(field: K) => field;\n")).toBe(
      "<const K extends keyof P>",
    );
  });

  test("with jsx on, a const type parameter with a trailing comma opens a generic arrow", () => {
    expect(opensArrow("const f = <const T,>(x: T) => x;\n")).toBe("<const T,>");
  });

  test("with jsx on, a comment before a trailing comma is skipped", () => {
    expect(opensArrow("const f = <T /* c */ ,>(x: T) => x;\n")).toBe("<T /* c */ ,>");
  });

  test("with jsx on, a comment before a default is skipped", () => {
    expect(opensArrow("const f = <T /* c */ = string,>(x: T) => x;\n")).toBe("<T /* c */ = string,>");
  });

  test("with jsx on, a comment before extends is skipped", () => {
    expect(opensArrow("const f = <T // c\n  extends object>(x: T) => x;\n")).toBe("<T // c\n  extends object>");
  });

  test("with jsx on, extends before /> is an attribute", () => {
    keepsElement("const e = <T extends />;\n");
    keepsElement("const e = <T extends // c\n/>;\n");
  });

  test("with jsx on, extends before = is an attribute", () => {
    keepsElement("const e = <T extends=\"a\" />;\n");
  });

  test("with jsx on, extends before > is an attribute", () => {
    keepsElement("const e = <T extends>x</T>;\n");
    keepsElement("const e = <T /* c */ extends>x</T>;\n");
  });

  test("with jsx on, a tag that is a reserved word keeps the element", () => {
    keepsElement("const e = <var extends x />;\n");
    keepsElement("const e = <switch extends a b />;\n");
    keepsElement("const e = <debugger extends x />;\n");
  });

  test("with jsx on, let is a name, as in TypeScript", () => {
    expect(readsElement("const e = <let extends x />;\n")).toBe(false);
  });

  test("with jsx on, const before anything but a name keeps the element", () => {
    keepsElement("const e = <const />;\n");
  });

  test("with jsx on, extends with another attribute after it opens a type parameter list, as in TypeScript", () => {
    for (const fileName of ["C.tsx", "C.jsx", "C.js", "C.mjs"]) {
      const result = (() => {
        try {
          return find(parseTypes("const e = <Foo extends bar />;\n", { jsx: true, fileName }).root, "JSXElement");
        } catch (error) {
          return error.message.startsWith("JSX:") ? "JSX scan" : undefined;
        }
      })();

      expect(result).toBe(undefined);
    }
  });

  test("with jsx on, extends after a binary operator is an attribute, as in TypeScript", () => {
    keepsElement("const e = ok && <Foo extends bar />;\n");
    keepsElement("const e = a + <Foo extends bar />;\n");
    keepsElement("const e = a ?? <Foo extends bar />;\n");
    keepsElement("const e = ok &&\n  <Foo extends bar />;\n");
  });

  test("with jsx on, extends after a unary operator or keyword is an attribute, as in TypeScript", () => {
    keepsElement("const e = !<Foo extends bar />;\n");
    keepsElement("const e = typeof <Foo extends bar />;\n");
  });

  test("with jsx on, a constrained generic arrow opens after an assignment operator", () => {
    expect(opensArrow("let f;\nf ??= <T extends object>(x: T) => x;\n")).toBe("<T extends object>");
    expect(opensArrow("let f;\nf >>>= <T extends object>(x: T) => x;\n")).toBe("<T extends object>");
  });

  test("with jsx on, a constrained generic arrow opens after return", () => {
    expect(opensArrow("function g() { return <T extends object>(x: T) => x; }\n")).toBe("<T extends object>");
  });

  test("with jsx on, a constrained generic arrow opens as an argument, an element or a spread", () => {
    expect(opensArrow("use(<T extends object>(x: T) => x);\n")).toBe("<T extends object>");
    expect(opensArrow("const a = [<T extends object>(x: T) => x];\n")).toBe("<T extends object>");
    expect(opensArrow("use(a, /* c */ <T extends object>(x: T) => x);\n")).toBe("<T extends object>");
    expect(opensArrow("use(...<T extends object>(x: T) => [x]);\n")).toBe("<T extends object>");
  });

  test("with jsx on, a constrained generic arrow opens in a conditional's branches", () => {
    expect(opensArrow("const f = ok ? <T extends object>(x: T) => x : null;\n")).toBe("<T extends object>");
  });

  test("with jsx on, a constrained generic arrow opens after an arrow", () => {
    expect(opensArrow("const f = () => <T extends object>(x: T) => x;\n")).toBe("<T extends object>");
  });

  test("with jsx on, a constrained generic arrow opens in a child expression container", () => {
    const source = "const e = ok && <div>{<T extends object>(x: T) => x}</div>;\n";
    const result = parseTypes(source, { jsx: true, fileName: "C.tsx" });

    expect(text(result, find(result.root, "TSTypeParameterDeclaration"))).toBe("<T extends object>");
  });

  test("children nest inside their parent and siblings do not overlap", () => {
    const source = [
      "type Deep = { a: Map<string, [x: number, y?: Array<{ z: 'q' }>]>; b(c: () => void): Promise<void> };",
      "const f = <T extends object>(x: T, y: Partial<T> = {}): Readonly<T> => ({ ...x, ...y });",
    ].join("\n");
    const result = parseTypes(`${source}\n`);
    const check = (node) => {
      node.children.forEach((child, index) => {
        expect(child.start >= node.start && child.end <= node.end).toBe(true);
        if (index > 0) {
          expect(child.start >= node.children[index - 1].end).toBe(true);
        }
        check(child);
      });
    };

    check(result.root);
  });

  test("a deeply nested type does not exhaust the stack", () => {
    const depth = 20000;
    [
      `${"Array<".repeat(depth)}number${">".repeat(depth)}`,
      `${"keyof ".repeat(depth)}Crate`,
      `Cell${"[]".repeat(depth)}`,
      `${"(".repeat(depth)}Cell${")".repeat(depth)}`,
    ].forEach((type) => {
      const result = parseTypes(`let deep: ${type};\n`);

      expect(text(result, find(result.root, "TSTypeAnnotation"))).toBe(`: ${type}`);
    });
  });

  test("an overload signature reports its type parameters, parameters and return type", () => {
    const result = parseTypes(
      [
        'function pick<T>(this: Window, text: "a", ...rest: T[]): string;',
        'export function pick(count: { n: "b" }): "c";',
        "function pick(value: unknown) { return value; }",
        "",
      ].join("\n"),
    );
    const [overload, exported] = result.root.children;

    expect(overload.kind).toBe("OverloadDeclaration");
    expect(shapeOf(result, overload)).toEqual([
      "TSTypeParameterDeclaration(<T>)",
      "Parameter(this: Window)",
      'Parameter(text: "a")',
      "Parameter(...rest: T[])",
      "TSTypeAnnotation(: string)",
    ]);
    expect(exported.kind).toBe("ExportOverloadDeclaration");
    expect(shapeOf(result, exported)).toEqual([
      'Parameter(count: { n: "b" })',
      'TSTypeAnnotation(: "c")',
    ]);
    expect(findAll(exported, "StringLiteral").map((node) => text(result, node))).toEqual(['"b"', '"c"']);
  });

  test("a this parameter is a Parameter holding its annotation, after the type parameters", () => {
    const result = parseTypes(
      [
        "function total<T>(this: Window, extra: T) {}",
        "class Tally { add(this: Tally, step: number) {} }",
        "const counter = { bump(this: Window) {} };",
        "",
      ].join("\n"),
    );
    const [declaration, klass, variable] = result.root.children;
    const shapes = [declaration, find(klass, "MethodDefinition"), find(variable, "Property")]
      .map((node) => shapeOf(result, node).filter((shape) => !shape.startsWith("BlockStatement")));

    expect(shapes).toEqual([
      [
        "TSTypeParameterDeclaration(<T>)",
        "Parameter(this: Window)",
        "Parameter(extra: T)",
      ],
      ["Identifier(add)", "Parameter(this: Tally)", "Parameter(step: number)"],
      ["Identifier(bump)", "Parameter(this: Window)"],
    ]);
    expect(treeOf(result, find(declaration, "Parameter"))).toEqual([
      "Parameter(this: Window)",
      "TSTypeAnnotation(: Window)",
      "TSTypeReference(Window)",
    ]);
  });

  test("declare module reports its name, and other ambient declarations nothing", () => {
    const result = parseTypes(
      [
        'declare module "*.svg" {',
        "  const url: string;",
        "}",
        'declare module "*.css";',
        'export declare module "virtual:a" {}',
        "declare global { interface Window { app: unknown } }",
        'declare const mode: "light";',
        "",
      ].join("\n"),
    );

    expect(result.root.children.map((node) => shapeOf(result, node))).toEqual([
      ['StringLiteral("*.svg")'],
      ['StringLiteral("*.css")'],
      ['StringLiteral("virtual:a")'],
      [],
      [],
    ]);
  });

  test("a string literal type with a line continuation, then [] on its last line, is an array type", () => {
    const result = parseTypes("type Pair = \"a\\\nb\"[];\n");

    expect(findAll(result.root, "TSArrayType").map((node) => text(result, node))).toEqual([
      "\"a\\\nb\"[]",
    ]);
  });

  test("without the option an overload signature and an ambient declaration have no children", () => {
    const source = 'function pick(text: "a"): string;\ndeclare module "*.css";\n';

    expect(parse(source, { fileName: "types.ts" }).root.children.map((node) => node.children.length)).toEqual([0, 0]);
  });

  test("without the option no type syntax is reported and the statements are unchanged", () => {
    const source = "type Shade = 'light' | 'dark';\nconst pick = (s: Shade): Shade => s;\n";
    const plain = parse(source, { fileName: "types.ts" });

    expect(all(plain.root).filter((node) => node.kind.startsWith("TS"))).toEqual([]);
    expect(plain.root.children.map((node) => node.children.length)).toEqual([0, 0]);
  });

  test("type arguments, assertions, and nested arrow return types in an arrow parameter default match a method default and a call argument", () => {
    const forms = [
      "new Map<string, number>()",
      "f<string, number>(1)",
      "b as Map<string, number>",
      "b satisfies Record<string, number>",
      "(b): Map<string, number> => d",
      "a ? (b, c): Map<string, number> => d : e",
      "new Map<string, Set<Array<number>>>()",
    ];

    for (const form of forms) {
      const arrow = parseTypes(`const r = (q = ${form}) => q;\n`);
      const method = parseTypes(`class C { m(q = ${form}) { return q; } }\n`);
      const call = parseTypes(`call(${form});\n`);

      const arrowParam = find(arrow.root, "Parameter");
      const methodParam = find(method.root, "Parameter");
      const callExpr = find(call.root, "CallExpression");

      const arrowDefault = treeOf(arrow, arrowParam.children[arrowParam.children.length - 1]);
      const methodDefault = treeOf(method, methodParam.children[methodParam.children.length - 1]);
      const callArg = treeOf(call, callExpr.children[callExpr.children.length - 1]);

      expect(arrowDefault).toEqual(methodDefault);
      expect(arrowDefault).toEqual(callArg);
    }
  });
});
