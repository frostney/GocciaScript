/**
 * Which of the programs in binaries.ts a check runs, read from its source: the
 * names it and the local modules it imports take from binaries.ts. Each name
 * there is a program a check runs; a module imported from another directory or
 * a package is not followed. scripts/run-cli-checks.ts uses this to name the
 * programs that are not built before it starts any check.
 */

import { existsSync, readFileSync } from "fs";
import { dirname, extname, resolve } from "path";
import * as binaries from "./binaries";

const BINARIES_MODULE = resolve(import.meta.dir, "binaries.ts");

// import { A, B as C } from "./x"; export { D } from "./y"; import "./z";
const IMPORT_RE = /\b(?:import|export)\s+(?:type\s+)?(?:([\w*\s{},$]*?)\s+from\s+)?["'](\.{1,2}\/[^"']+)["']/g;

function localModule(spec: string, from: string): string | null {
  const base = resolve(dirname(from), spec);
  for (const candidate of extname(base) ? [base] : [`${base}.ts`, `${base}/index.ts`]) {
    if (existsSync(candidate)) return candidate;
  }
  return null;
}

function importedNames(clause: string | undefined): string[] {
  const braces = clause?.match(/\{([^}]*)\}/);
  if (!braces) return [];
  return braces[1]
    .split(",")
    .map((part) => part.trim().replace(/^type\s+/, "").split(/\s+as\s+/)[0])
    .filter((name) => name.length > 0);
}

/** The program paths, as binaries.ts spells them, that the module at `file` runs. */
export function programsRunBy(file: string): string[] {
  const programs = new Set<string>();
  const seen = new Set<string>();
  const visit = (path: string): void => {
    if (seen.has(path)) return;
    seen.add(path);
    for (const [, clause, spec] of readFileSync(path, "utf8").matchAll(IMPORT_RE)) {
      const target = localModule(spec, path);
      if (target === null) continue;
      if (target === BINARIES_MODULE) {
        for (const name of importedNames(clause)) {
          const value = (binaries as Record<string, unknown>)[name];
          if (typeof value === "string" && value in binaries.BUILD_ENTRIES) programs.add(value);
        }
      } else {
        visit(target);
      }
    }
  };
  visit(resolve(file));
  return [...programs].sort();
}
