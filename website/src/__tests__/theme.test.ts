import { afterEach, describe, expect, test } from "bun:test";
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

describe("theme after the page has loaded", () => {
  const globals = globalThis as { window?: unknown; document?: unknown };
  const real = { window: globals.window, document: globals.document };
  afterEach(() => Object.assign(globals, real));

  let pages = 0;

  /** A page, with a theme module of its own, whose system theme can change;
   *  `storage` null refuses every use. */
  async function page(storage: Map<string, string> | null) {
    const refuse = () => {
      throw new Error("storage is blocked");
    };
    const dataset: { theme?: string } = {};
    const media = new EventTarget() as EventTarget & { matches: boolean };
    media.matches = false;
    globals.document = { documentElement: { dataset } };
    const window = Object.assign(new EventTarget(), {
      matchMedia: () => media,
      localStorage: {
        getItem: (key: string) =>
          storage ? (storage.get(key) ?? null) : refuse(),
        setItem: (key: string, value: string) =>
          storage ? storage.set(key, value) : refuse(),
      },
    });
    globals.window = window;
    const theme = (await import(
      `../lib/theme?page=${++pages}`
    )) as typeof import("@/lib/theme");
    return {
      ...theme,
      dataset,
      anotherTabChooses(choice: string) {
        storage?.set(THEME_STORAGE_KEY, choice);
        const event = new Event("storage");
        window.dispatchEvent(Object.assign(event, { key: THEME_STORAGE_KEY }));
      },
      systemTurns(dark: boolean) {
        media.matches = dark;
        media.dispatchEvent(new Event("change"));
      },
    };
  }

  test("follows the system until the visitor chooses", async () => {
    const storage = new Map<string, string>();
    const { chooseTheme, followThemeChanges, dataset, systemTurns } =
      await page(storage);
    const stop = followThemeChanges();
    systemTurns(true);
    expect(dataset.theme).toBe("dark");
    systemTurns(false);
    expect(dataset.theme).toBe("light");

    chooseTheme("light");
    expect(storage.get(THEME_STORAGE_KEY)).toBe("light");
    systemTurns(true);
    expect(dataset.theme).toBe("light");
    stop();
  });

  test("follows a choice made in another tab", async () => {
    const { chooseTheme, followThemeChanges, dataset, anotherTabChooses } =
      await page(new Map());
    const stop = followThemeChanges();
    chooseTheme("light");
    anotherTabChooses("dark");
    expect(dataset.theme).toBe("dark");
    stop();
    anotherTabChooses("light");
    expect(dataset.theme).toBe("dark");
  });

  test("keeps the choice for the page when storage is blocked", async () => {
    const { chooseTheme, followThemeChanges, dataset, systemTurns } =
      await page(null);
    const stop = followThemeChanges();
    chooseTheme("dark");
    systemTurns(false);
    expect(dataset.theme).toBe("dark");
    stop();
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
    const imports = [...css.matchAll(/^@import "([^"]+)";$/gm)];
    // An import written another way, such as with `layer(…)`, would go unread.
    expect(imports.length).toBe(css.match(/@import\b/g)?.length ?? 0);
    const imported = imports.flatMap(([, id]) =>
      layersIn(
        readFileSync(
          require.resolve(id === "tailwindcss" ? "tailwindcss/index.css" : id),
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
