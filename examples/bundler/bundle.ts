// A bundler: src/app.ts and everything it imports become one file, without the parts that nothing uses.
import fs from "fs";
import { readModule } from "./module.ts";

const [ENTRY] = fs.globSync("/src/app.{ts,tsx,js,jsx}");
const ENDINGS = ["", ".ts", ".tsx", ".js", ".jsx", ".json", "/index.ts", "/index.tsx", "/index.js"];

// 1. Read the files. Each one comes after what it imports, which is the order they would run in.
const modules = new Map();
const inOrder = [];

const resolve = (path: string, from: string) => {
  if (!/^\.{0,2}\//.test(path)) return null; // The import of a package stays an import.
  const { pathname } = new URL(path, `file://${from}`);
  const file = [...ENDINGS.map((ending) => `${pathname}${ending}`), pathname.replace(/\.js$/, ".ts")]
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
  return [...new Set([...module.exports.keys(), ...inherited.filter((name) => name !== "default")])].sort();
};

// What a name in the text stands for. In `all.sum`, with `import * as all`, that is `sum` itself.
const meaningOf = (module, { name, node }) => {
  const found = findLocal(module, name);
  if (!found) throw new Error(`${module.file} imports ${name}, and nothing exports it`);
  const { parent } = node;
  const isMember = found.module && found.name === "*" && parent.type === "MemberExpression" && !parent.computed;
  const member = isMember && findExported(found.module, parent.property.name);
  return member ? { ...member, node: parent } : { ...found, node };
};

// 3. Keep what the entry exports, what does something when it runs, and what those use.
const kept = new Set();
const namespaces = new Set();
const packages = new Map();

const keep = ({ module, path, name }) => {
  if (path) return packages.set(`${path} ${name}`, { path, name });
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
const taken = new Set();
const nameFor = (wanted: string, module = null) => {
  const isFree = (name: string) => !taken.has(name) && inOrder.every(({ globals, inside, ...other }) =>
    !globals.has(name) && (!inside.has(name) || (other.file === module?.file && name === wanted)));
  let name = wanted;
  let number = 1;
  while (!isFree(name)) name = `${wanted}$${number++}`;
  taken.add(name);
  return name;
};
const wordOf = (path: string) => path.split("/").pop().replace(/\..*/, "").replace(/^\d|\W/g, "_");

for (const module of inOrder) {
  for (const name of keptOf(module).flatMap(({ declared }) => declared)) {
    module.finalNames.set(name, nameFor(name === "default" ? wordOf(module.file) : name, module));
  }
}
for (const module of namespaces) module.finalNames.set("*", nameFor(`${wordOf(module.file)}Exports`));
for (const found of packages.values()) {
  found.finalName = nameFor(["default", "*"].includes(found.name) ? wordOf(found.path) : found.name);
}
const finalNameOf = ({ module, path, name }) =>
  path ? packages.get(`${path} ${name}`).finalName : module.finalNames.get(name);

// 5. Write it.
const isShorthand = (node) => (node.parent.left === node ? node.parent.parent : node.parent).shorthand; // { a } or { a = 1 }
const write = (module, statement) => {
  let text = statement.before ?? `const ${module.finalNames.get("default")} = `;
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
for (const { path, name, finalName } of packages.values()) {
  output.push(`import ${name === "*" ? `* as ${finalName}` : `{ ${pair(name, finalName)} }`} from "${path}";`);
}
for (const module of inOrder) {
  output.push(...module.effects.filter((path) => !resolve(path, module.file)).map((path) => `import "${path}";`));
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
