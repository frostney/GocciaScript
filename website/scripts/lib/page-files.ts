/**
 * The files an example needs in a web page and a visitor does not see: those
 * that take the place of another there, and the packages of its package.json,
 * since a page cannot run `npm install`. They come from the site's own
 * `node_modules/@examples/<package>`, installed as `@examples/<package>`.
 */
import { existsSync, readdirSync, readFileSync } from "node:fs";
import path from "node:path";
import type { ExampleFolder } from "../../../scripts/lib/examples";

const MODULES = path.join(import.meta.dirname, "../../node_modules");

/** What a program can load of a package, without its other builds, such as
 *  React's for development and Hono's for CommonJS, and without what needs a
 *  document. */
const CODE = /(\.(js|mjs|cjs)|package\.json)$/;
const OTHER_BUILD =
  /\.(development|profiling)\.js$|react-server|-client\.production\.js$|\.(node|edge|bun)\.production\.js$|^(dist\/(cjs|types)|umd)\//;

type Package = { version: string; dependencies?: Record<string, string> };
const readPackage = (directory: string): Package =>
  JSON.parse(readFileSync(path.join(directory, "package.json"), "utf8"));

function addPackage(
  name: string,
  directory: string,
  files: Record<string, string>,
): void {
  for (const entry of readdirSync(directory, {
    recursive: true,
    withFileTypes: true,
  })) {
    const file = path
      .relative(directory, path.join(entry.parentPath, entry.name))
      .replaceAll("\\", "/");
    if (!entry.isFile() || file.startsWith("node_modules/")) continue;
    if (!CODE.test(file) || OTHER_BUILD.test(file)) continue;
    files[`node_modules/${name}/${file}`] = readFileSync(
      path.join(directory, file),
      "utf8",
    );
  }
  for (const other of Object.keys(readPackage(directory).dependencies ?? {})) {
    if (files[`node_modules/${other}/package.json`]) continue;
    const own = path.join(directory, "node_modules", other);
    addPackage(other, existsSync(own) ? own : path.join(MODULES, other), files);
  }
}

/** By the path each has in the example's folder; empty when it needs none. */
export function pageFiles(
  { folder, files: names, page }: ExampleFolder,
  root: string,
): Record<string, string> {
  const read = (name: string) =>
    readFileSync(path.join(root, folder, name), "utf8");
  const files = Object.fromEntries(
    Object.entries(page?.instead ?? {}).map(([name, other]) => [
      name,
      read(other),
    ]),
  );
  if (!names.includes("package.json")) return files;
  const { dependencies = {} } = JSON.parse(read("package.json")) as Package;
  for (const [name, version] of Object.entries(dependencies)) {
    const directory = path.join(MODULES, "@examples", name);
    const installed = existsSync(directory) && readPackage(directory).version;
    if (installed !== version)
      throw new Error(
        `examples/${folder} needs ${name} ${version}: run bun add --dev @examples/${name}@npm:${name}@${version} in website/`,
      );
    addPackage(name, directory, files);
  }
  return files;
}
