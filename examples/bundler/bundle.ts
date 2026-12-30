// A bundler: src/app.ts and everything it imports become one file, without what is certainly not used.
// Not here: `import()` of your own files, `export *` from a package, CommonJS, CSS, and TypeScript's `namespace` and
// decorators.
import fs from "fs";
import { readModule } from "./module.ts";

const [ENTRY] = fs.globSync("/src/app.{ts,tsx,js,jsx}");
if (!ENTRY) throw new Error("There is no src/app.ts, .tsx, .js or .jsx");
const ENDINGS = ["", ".ts", ".tsx", ".js", ".jsx", ".json", "/index.ts", "/index.tsx", "/index.js", "/index.jsx"];

// 1. Read the files. Each one comes after what it imports, which is the order they would run in.
const modules = new Map();
const inOrder = [];
const packages = new Map(); // The names that are used from each package, which stay imports.

const resolve = (path: string, from: string) => {
  if (!/^(\.\.?)?(\/|$)/.test(path)) return null; // A package.
  const pathname = decodeURI(new URL(path, `file://${from}`).pathname).replace(/\/$/, "");
  const inTypeScript = [".ts", ".tsx"].map((ending) => pathname.replace(/\.jsx?$/, ending)); // "./a.js" for a.ts
  const file = [...ENDINGS.map((ending) => `${pathname}${ending}`), ...inTypeScript]
    .find((one) => fs.existsSync(one) && fs.statSync(one).isFile());
  if (!file) throw new Error(`${from} imports ${path}, and there is no such file`);
  return file;
};

const load = (file: string) => {
  if (modules.has(file)) return;
  const module = { ...readModule(file, fs.readFileSync(file, "utf8")), finalNames: new Map() };
  modules.set(file, module);
  for (const path of module.from) {
    const next = resolve(path, file);
    if (next) load(next);
    else if (module.everythingOf.includes(path)) throw new Error(`${file} has export * from "${path}", which is a package`);
    else if (!packages.has(path)) packages.set(path, new Map());
  }
  inOrder.push(module);
};
load(ENTRY);
const entry = modules.get(ENTRY);

// 2. Follow a name to where it is declared: { module, name }, or { path, name } in a package.
const findImported = (module, path: string, name: string) => {
  const file = resolve(path, module.file);
  if (!file) return { path, name };
  return name === "*" ? { module: modules.get(file), name } : findExported(modules.get(file), name);
};
const inheritedFrom = (module) => module.everythingOf.map((path) => modules.get(resolve(path, module.file)));
const findExported = (module, name: string, seen = new Set()) => {
  const own = module.exports.get(name);
  if (own) return own.from ? findImported(module, own.from, own.name) : findLocal(module, own.local);
  if (seen.has(module) || name === "default") return undefined;
  seen.add(module);
  return inheritedFrom(module).values().map((other) => findExported(other, name, seen)).find(Boolean);
};
const findLocal = (module, name: string) => {
  const imported = module.imports.get(name);
  return imported ? findImported(module, imported.from, imported.name) : { module, name };
};
const publicNames = (module, seen = new Set()) => {
  if (seen.has(module)) return [];
  seen.add(module);
  const inherited = inheritedFrom(module).flatMap((other) => publicNames(other, seen));
  const names = new Set([...module.exports.keys(), ...inherited.filter((name) => name !== "default")]);
  return [...names].filter((name) => findExported(module, name)).sort(); // A name that nothing declares was a type.
};

// What a name in the text stands for. In `all.sum`, with `import * as all`, that is `sum` itself.
const meaningOf = (module, { name, node }) => {
  const found = findLocal(module, name);
  if (!found) {
    const imported = module.imports.get(name);
    throw new Error(`${module.file} imports ${imported.name} from "${imported.from}", which does not export it`);
  }
  const { parent } = node;
  const isMember = found.module && found.name === "*" && parent.type === "MemberExpression" && !parent.computed;
  const member = isMember && findExported(found.module, parent.property.name);
  if (isMember && !member) {
    throw new Error(`${module.file} uses ${name}.${parent.property.name}, which ${found.module.file} does not export`);
  }
  return member ? { ...member, node: parent } : { ...found, node };
};

// 3. Keep what the entry exports, what does something when it runs, and what those use.
const kept = new Set();
const namespaces = new Set();

const keep = ({ module, path, name }) => {
  if (path) return packages.get(path).set(name, "");
  if (name !== "*") {
    return module.statements.filter(({ declared }) => declared.includes(name)).forEach((one) => keepStatement(module, one));
  }
  if (namespaces.has(module)) return;
  namespaces.add(module);
  publicNames(module).forEach((one) => keep(findExported(module, one)));
};
const usesOf = (module, { start, end }) =>
  module.places.filter(({ node }) => node.start >= start && node.end <= end).map((place) => meaningOf(module, place));
const keepStatement = (module, statement) => {
  if (kept.has(statement)) return;
  kept.add(statement);
  usesOf(module, statement).forEach(keep);
};
for (const module of inOrder) {
  module.statements.filter(({ isPure }) => !isPure).forEach((statement) => keepStatement(module, statement));
}
publicNames(entry).forEach((name) => keep(findExported(entry, name)));
const keptOf = (module) => module.statements.filter((statement) => kept.has(statement));

// 4. Name everything. A name stays as it is, unless it means something else in another file.
const taken = new Set(
  `await break case catch class const continue debugger default delete do else enum export extends false finally for
  function if implements import in instanceof interface let new null package private protected public return static
  super switch this throw true try typeof var void while with yield`.split(/\s+/),
);
// In its own file, a parameter may have the same name, unless the file also gets to the name in another way.
const canStay = (module, name: string) => !keptOf(module)
  .flatMap((statement) => usesOf(module, statement))
  .some((use) => use.module === module && use.name === name && use.node.name !== name);
const nameFor = (wanted: string, module = null) => {
  const isFree = (name: string) => !taken.has(name) && inOrder.every((other) =>
    !other.globals.has(name) && (!other.inside.has(name) || (other === module && name === wanted && canStay(module, name))));
  let name = wanted;
  let number = 1;
  while (!isFree(name)) name = `${wanted}$${number++}`;
  taken.add(name);
  return name;
};
// For a file or a package as a whole: `settingsDefault` for what settings.json gives.
const wordFor = (path: string, name: string) =>
  `${path.split("/").pop().replace(/\..*/, "").replace(/^\d|\W/g, "_")}${name === "*" ? "Exports" : "Default"}`;

for (const module of inOrder) {
  for (const name of keptOf(module).flatMap(({ declared }) => declared)) {
    module.finalNames.set(name, nameFor(name === "default" ? wordFor(module.file, name) : name, module));
  }
}
for (const module of namespaces) module.finalNames.set("*", nameFor(wordFor(module.file, "*")));
for (const [path, names] of packages) {
  for (const name of names.keys()) names.set(name, nameFor(["default", "*"].includes(name) ? wordFor(path, name) : name));
}
const finalNameOf = ({ module, path, name }) =>
  path ? packages.get(path).get(name) : module.finalNames.get(name);

// 5. Write it.
const isShorthand = (node) => (node.parent.left === node ? node.parent.parent : node.parent).shorthand; // { a } or { a = 1 }
const write = (module, statement) => {
  let text = statement.before ?? `const ${module.finalNames.get("default")} =`;
  let at = statement.start;
  for (const use of usesOf(module, statement).sort((one, other) => one.node.start - other.node.start)) {
    const { node } = use;
    const name = finalNameOf(use);
    text += module.source.slice(at, node.start);
    text += isShorthand(node) && name !== node.name ? `${node.name}: ${name}` : name;
    at = node.end;
  }
  return `${text}${module.source.slice(at, statement.end)}${statement.after}`;
};
const quoted = (name: string) => (/^[\w$]+$/.test(name) ? name : JSON.stringify(name));
const pair = (name: string, other: string) => (name === other ? name : `${quoted(name)} as ${quoted(other)}`);

const output = [];
for (const [path, names] of packages) {
  if (names.size === 0) output.push(`import "${path}";`); // What it does when it runs may matter.
  for (const [name, finalName] of names) {
    output.push(`import ${name === "*" ? `* as ${finalName}` : `{ ${pair(name, finalName)} }`} from "${path}";`);
  }
}
for (const module of inOrder) {
  output.push(...keptOf(module).map((statement) => write(module, statement)));
  if (!namespaces.has(module)) continue;
  const members = publicNames(module).map((name) =>
    `  get ${quoted(name)}() { return ${finalNameOf(findExported(module, name))}; },\n`);
  output.push(`const ${module.finalNames.get("*")} = {\n${members.join("")}};`);
}
const exported = publicNames(entry).map((name) => pair(finalNameOf(findExported(entry, name)), name));
if (exported.length > 0) output.push(`export { ${exported.join(", ")} };`);

fs.mkdirSync("/out", { recursive: true });
fs.writeFileSync("/out/app.js", `${output.join("\n")}\n`);
const before = inOrder.reduce((size, { file }) => size + fs.statSync(file).size, 0);
console.log(`${inOrder.length} files, ${before} bytes -> out/app.js, ${fs.statSync("/out/app.js").size} bytes`);
