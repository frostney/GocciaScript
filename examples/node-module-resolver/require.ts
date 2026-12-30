// Node's require() for CommonJS packages: find the file, run it as a function, keep its exports.
import fs from "fs";

// A package can have a file for each of these. The ones for browsers ask for nothing of Node's own.
const CONDITIONS = ["browser", "require", "default"];

const isFile = (path: string) => fs.existsSync(path) && fs.statSync(path).isFile();
const directoryOf = (path: string) => path.replace(/\/[^/]*$/, "");
const joinPath = (...parts: string[]) => new URL(parts.join("/"), "file:///").pathname;

const findFile = (path: string) =>
  [path, `${path}.js`, `${path}.json`, `${path}/index.js`].find(isFile);

// "exports" may be a path, or name one for each way to load the package.
const pickTarget = (target) => {
  if (typeof target !== "object" || target === null) return target;
  const condition = Object.keys(target).find((key) => CONDITIONS.includes(key));
  return pickTarget(target[condition]);
};

const findInPackage = (directory: string, subpath: string) => {
  const { exports, main = "index.js" } = JSON.parse(fs.readFileSync(`${directory}/package.json`, "utf8"));
  const hasPaths = typeof exports === "object" && Object.keys(exports)[0].startsWith(".");
  const target = pickTarget(hasPaths ? exports[`.${subpath}`] : subpath === "" ? exports : undefined);
  return findFile(joinPath(directory, target ?? (subpath || main)));
};

const resolve = (name: string, from: string) => {
  if (name.startsWith(".")) return findFile(joinPath(from, name));

  const [, packageName, subpath] = name.match(/^((?:@[^/]+\/)?[^/]+)(.*)$/);
  for (let directory = from; ; directory = directoryOf(directory)) {
    const candidate = `${directory}/node_modules/${packageName}`;
    if (fs.existsSync(`${candidate}/package.json`)) return findInPackage(candidate, subpath);
    if (directory === "") return undefined;
  }
};

const loaded = new Map();

export const createRequire = (from: string) => (name: string) => {
  const path = resolve(name, from);
  if (!path) throw new Error(`Cannot find module '${name}' from '${from || "/"}'`);
  if (loaded.has(path)) return loaded.get(path).exports;

  const module = { exports: {} };
  loaded.set(path, module);
  const source = fs.readFileSync(path, "utf8");
  if (path.endsWith(".json")) {
    module.exports = JSON.parse(source);
  } else {
    const directory = directoryOf(path);
    const run = new Function("module", "exports", "require", "__filename", "__dirname", source);
    run.call(module.exports, module, module.exports, createRequire(directory), path, directory);
  }
  return module.exports;
};
