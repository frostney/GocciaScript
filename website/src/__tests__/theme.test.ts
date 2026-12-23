import { describe, expect, test } from "bun:test";
import { readFileSync } from "node:fs";
import { createRequire } from "node:module";
import path from "node:path";
import { THEME_INIT_SCRIPT, THEME_STORAGE_KEY } from "@/lib/theme";

const GLOBALS = path.resolve(import.meta.dir, "../app/globals.css");
const css = readFileSync(GLOBALS, "utf8");

/** Runs the `<head>` script against a page and returns the theme it set. */
function initialTheme(options: { saved?: string | null; dark: boolean }) {
  const dataset: { theme?: string } = {};
  new Function("localStorage", "matchMedia", "document", THEME_INIT_SCRIPT)(
    {
      getItem(key: string) {
        if (options.saved === undefined) throw new Error("storage is blocked");
        return key === THEME_STORAGE_KEY ? options.saved : null;
      },
    },
    () => ({ matches: options.dark }),
    { documentElement: { dataset } },
  );
  return dataset.theme;
}

describe("theme before first paint", () => {
  test("the visitor's choice wins over the system", () => {
    expect(initialTheme({ saved: "dark", dark: false })).toBe("dark");
    expect(initialTheme({ saved: "light", dark: true })).toBe("light");
  });

  test("without a usable choice the system decides", () => {
    for (const saved of [null, "espresso", undefined]) {
      expect(initialTheme({ saved, dark: true })).toBe("dark");
      expect(initialTheme({ saved, dark: false })).toBe("light");
    }
  });
});

describe("stylesheet layers", () => {
  /** The layers a stylesheet fills or names, in the order it first does. */
  const layersIn = (source: string) =>
    [
      ...source
        .replace(/\/\*[\s\S]*?\*\//g, "")
        .matchAll(/@layer\s+([^;{]+)[;{]/g),
    ].flatMap((match) => match[1].split(",").map((name) => name.trim()));

  test("every imported layer has its place, and resets come first", () => {
    const order = layersIn(css.slice(0, css.indexOf("@import")));
    const require = createRequire(GLOBALS);
    const imported = [...css.matchAll(/^@import "([^"]+)";$/gm)].flatMap(
      ([, id]) =>
        layersIn(
          readFileSync(
            require.resolve(
              id === "tailwindcss" ? "tailwindcss/index.css" : id,
            ),
            "utf8",
          ),
        ),
    );
    expect(imported).toContain("reset");
    expect(imported).toContain("astryx-base");
    // A layer missing here loads after all the others and beats them.
    expect(order).toEqual(expect.arrayContaining(imported));
    expect(order.indexOf("reset")).toBe(0);
    expect(order.indexOf("base")).toBeLessThan(order.indexOf("astryx-base"));
  });
});
