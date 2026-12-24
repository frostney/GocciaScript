import { readdirSync, readFileSync } from "node:fs";
import path from "node:path";

const PACKAGE = "@astryxdesign/core";
const IMPORT = /(?:\bfrom|\bimport)\s*\(?\s*["']([^"']+)["']/g;
/** StyleX names a class after its declaration: `x` and a hash. */
const STYLEX_CLASS = /\bx[0-9a-z]{4,8}\b/g;

function sourceFiles(directory) {
  return readdirSync(directory, { withFileTypes: true }).flatMap((entry) => {
    const file = path.join(directory, entry.name);
    if (entry.isDirectory())
      return entry.name === "__tests__" ? [] : sourceFiles(file);
    return /\.[cm]?[jt]sx?$/.test(file) ? [file] : [];
  });
}

/** A comment that starts a line. Astryx's examples in them have imports. */
const COMMENT = /^[ \t]*(?:\/\*[\s\S]*?\*\/|\/\/.*)/gm;

const importsOf = (code) =>
  [...code.replace(COMMENT, "").matchAll(IMPORT)].map((match) => match[1]);

/** The StyleX classes in every Astryx module that the source of the site at
 *  `site` can load, by an import or a dynamic one. */
export function usedAstryxClasses(site) {
  const core = path.join(site, "node_modules", PACKAGE);
  const { exports } = JSON.parse(
    readFileSync(path.join(core, "package.json"), "utf8"),
  );
  /** The module `id` names in `file`, or null for another package's. A module
   *  it cannot find would leave a component without its styles. */
  const astryxModule = (id, file) => {
    if (id.startsWith(".") && file.startsWith(core))
      return path.resolve(file, "..", id);
    if (id !== PACKAGE && !id.startsWith(`${PACKAGE}/`)) return null;
    const target = exports[`.${id.slice(PACKAGE.length)}`];
    if (id === PACKAGE || !target)
      throw new Error(
        `${file} imports "${id}": import each Astryx component from its own path, such as "${PACKAGE}/Card", so that the build can tell which styles the site needs`,
      );
    return path.join(core, target.default ?? target);
  };
  const modulesIn = (file) =>
    importsOf(readFileSync(file, "utf8"))
      .map((id) => astryxModule(id, file))
      .filter((module) => module !== null);
  const pending = sourceFiles(path.join(site, "src")).flatMap(modulesIn);
  const modules = new Set();
  const classes = new Set();
  for (let file = pending.pop(); file; file = pending.pop()) {
    if (modules.has(file) || file.endsWith(".css")) continue;
    if (!file.endsWith(".js"))
      throw new Error(`${file} is not a kind of Astryx module this can read`);
    modules.add(file);
    for (const [name] of readFileSync(file, "utf8").matchAll(STYLEX_CLASS))
      classes.add(name);
    pending.push(...modulesIn(file));
  }
  return classes;
}

/** Leaves Astryx's rules for parts the site never loads out of the page's
 *  stylesheet. Astryx ships one stylesheet for all of its components, and its
 *  class names stand in its modules as they are, so a rule for a class that no
 *  loaded module names styles nothing. Production builds only: the dev server
 *  would not see that a new import needs a rule it left out. */
export default function usedAstryxStyles(site = process.cwd()) {
  return {
    postcssPlugin: "used-astryx-styles",
    OnceExit(root) {
      if (process.env.NODE_ENV !== "production") return;
      const used = usedAstryxClasses(site);
      root.walkAtRules("layer", (layer) => {
        if (layer.params !== "astryx-base" || !layer.nodes) return;
        layer.walkRules((rule) => {
          const classes = (selector) =>
            [...selector.matchAll(/\.([\w-]+)/g)].map((match) => match[1]);
          const styles = (selector) =>
            classes(selector).every(
              (name) => used.has(name) || !name.match(STYLEX_CLASS),
            );
          if (!rule.selectors.some(styles)) rule.remove();
        });
        layer.walkAtRules((atRule) => {
          if (atRule.nodes?.length === 0) atRule.remove();
        });
      });
    },
  };
}
usedAstryxStyles.postcss = true;
