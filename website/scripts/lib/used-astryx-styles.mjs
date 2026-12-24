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
    return /\.(tsx?|mjs)$/.test(file) ? [file] : [];
  });
}

const importsOf = (code) => [...code.matchAll(IMPORT)].map((match) => match[1]);

/** The StyleX classes in every Astryx module that the source of the site at
 *  `site` can load, by an import or a dynamic one. */
export function usedAstryxClasses(site) {
  const core = path.join(site, "node_modules", PACKAGE);
  const { exports } = JSON.parse(
    readFileSync(path.join(core, "package.json"), "utf8"),
  );
  const pending = sourceFiles(path.join(site, "src"))
    .flatMap((file) => importsOf(readFileSync(file, "utf8")))
    .filter((id) => id.startsWith(`${PACKAGE}/`))
    .map((id) => exports[`.${id.slice(PACKAGE.length)}`]?.default)
    .filter(Boolean)
    .map((file) => path.join(core, file));
  const modules = new Set();
  const classes = new Set();
  for (let file = pending.pop(); file; file = pending.pop()) {
    if (modules.has(file) || !file.endsWith(".js")) continue;
    modules.add(file);
    const code = readFileSync(file, "utf8");
    for (const [name] of code.matchAll(STYLEX_CLASS)) classes.add(name);
    for (const id of importsOf(code)) {
      if (id.startsWith(".")) pending.push(path.resolve(file, "..", id));
    }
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
