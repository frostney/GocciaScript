// One file: what it imports and exports, its statements, and every place where one of its names stands.
import { npm } from "./esm-sh.ts";

const { transform } = await npm("sucrase@3?bundle"); // TypeScript and JSX to JavaScript.
const { parse } = await npm("acorn@8"); // JavaScript to a syntax tree.
const { analyze } = await npm("eslint-scope@8?bundle"); // Which name means what in that tree.

const nameOf = (node) => node.name ?? node.value; // The value is for `export { a as "any text" }`.
const childrenOf = (node) =>
  Object.entries(node).flatMap(([key, value]) => (key === "parent" ? [] : value)).filter((value) => value?.type);

const setParents = (node) => {
  for (const child of childrenOf(node)) {
    child.parent = node;
    setParents(child);
  }
};

// Whether making a value does nothing else, so that it can go when nothing uses it.
const PURE = ["Literal", "Identifier", "FunctionDeclaration", "FunctionExpression", "ArrowFunctionExpression"];
const PURE_WITH_PURE_PARTS = ["ArrayExpression", "ObjectExpression", "Property", "LogicalExpression", "ConditionalExpression"];
const isPure = (node) => {
  if (!node || PURE.includes(node.type)) return true;
  if (PURE_WITH_PURE_PARTS.includes(node.type)) return childrenOf(node).every(isPure);
  if (!node.type.startsWith("Class")) return false;
  return isPure(node.superClass) && node.body.body.every(
    ({ type, computed, static: isStatic, value }) => type !== "StaticBlock" && !computed && (!isStatic || isPure(value)),
  );
};

const toJavaScript = (file: string, text: string) => {
  if (file.endsWith(".json")) return `export default ${text.trim()};`; // Its values have no exports of their own.
  const transforms = [/\.tsx?$/.test(file) && "typescript", file.endsWith("x") && "jsx"].filter(Boolean);
  return transform(text, { filePath: file, transforms, jsxRuntime: "automatic", production: true, disableESTransforms: true }).code;
};

export const readModule = (file: string, text: string) => {
  const source = toJavaScript(file, text);
  const tree = parse(source, { ecmaVersion: "latest", sourceType: "module", ranges: true, sourceFile: file });
  const [globalScope, scope] = analyze(tree, { ecmaVersion: 2022, sourceType: "module" }).scopes;
  setParents(tree);

  const namesIn = ({ variables, childScopes }) => [...variables.map(({ name }) => name), ...childScopes.flatMap(namesIn)];
  const places = scope.variables.flatMap(({ name, identifiers, references, defs }) => {
    // Inside a class, its name is another variable, which has uses of its own.
    const inClass = scope.childScopes.find(({ type, block }) => type === "class" && block === defs[0].node);
    const uses = [...references, ...(inClass?.set.get(name).references ?? [])];
    const nodes = new Set([...identifiers, ...uses.map(({ identifier }) => identifier)]);
    return [...nodes].map((node) => ({ name, node }));
  });

  const module = {
    file,
    source,
    places,
    inside: new Set(scope.childScopes.flatMap(namesIn)), // Names that only a part of the file knows.
    globals: new Set(globalScope.through.map(({ identifier }) => identifier.name)), // Names from outside, such as `Math`.
    from: [], // Every path that the file imports.
    imports: new Map(), // local name -> { from, name }
    exports: new Map(), // public name -> { local } or { from, name }
    everythingOf: [], // export * from "path"
    statements: [],
  };

  const add = (node, pure: boolean, before = "", after = "") => {
    const isIn = ({ name: { start, end } }) => start >= node.start && end <= node.end;
    const declared = scope.variables.filter(({ defs }) => defs.some(isIn)).map(({ name }) => name);
    module.statements.push({ start: node.start, end: node.end, declared, isPure: pure, before, after });
    return declared;
  };
  const addDeclaration = (node) =>
    node.type === "VariableDeclaration"
      ? node.declarations.flatMap((one) => add(one, one.id.type === "Identifier" && isPure(one.init), `${node.kind} `, ";"))
      : add(node, isPure(node));

  for (const node of tree.body) {
    const { type, specifiers, declaration } = node;
    const path = node.source?.value;
    if (path) module.from.push(path);

    if (type === "ImportDeclaration") {
      for (const { type: kind, local, imported } of specifiers) {
        const name = { ImportDefaultSpecifier: "default", ImportNamespaceSpecifier: "*" }[kind] ?? nameOf(imported);
        module.imports.set(local.name, { from: path, name });
      }
    } else if (type === "ExportAllDeclaration") {
      if (node.exported) module.exports.set(nameOf(node.exported), { from: path, name: "*" });
      else module.everythingOf.push(path);
    } else if (type === "ExportNamedDeclaration") {
      for (const { local, exported } of specifiers) {
        module.exports.set(nameOf(exported), path ? { from: path, name: nameOf(local) } : { local: nameOf(local) });
      }
      if (declaration) addDeclaration(declaration).forEach((name) => module.exports.set(name, { local: name }));
    } else if (type === "ExportDefaultDeclaration") {
      const isNamed = declaration.id && declaration.type.endsWith("Declaration");
      module.exports.set("default", { local: isNamed ? declaration.id.name : "default" });
      if (isNamed) addDeclaration(declaration);
      else {
        const value = { start: node.start + source.slice(node.start).match(/^export\s+default/)[0].length, end: node.end };
        add(value, isPure(declaration), null, source[node.end - 1] === ";" ? "" : ";").push("default");
      }
    } else if (type.endsWith("Declaration")) {
      addDeclaration(node);
    } else if (type !== "EmptyStatement") {
      // Without its own semicolon, the line before would go on here.
      add(node, false, /[[(`/+-]/.test(source[node.start]) ? ";" : "");
    }
  }
  return module;
};
