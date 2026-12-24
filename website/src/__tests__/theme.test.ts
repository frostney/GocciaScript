import { afterEach, describe, expect, test } from "bun:test";
import { readFileSync } from "node:fs";
import { createRequire } from "node:module";
import path from "node:path";
import { themeBuild } from "@astryxdesign/cli/api";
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
  const globals = globalThis as { window?: unknown };
  const real = globals.window;
  afterEach(() => {
    globals.window = real;
  });

  let pages = 0;

  /** A page that reads the theme when told to, with a theme module of its own
   *  and a system theme that can change. `storage` null refuses every use, and
   *  a `full` one keeps what it has. */
  async function page(storage: Map<string, string> | null, full = false) {
    const refuse = () => {
      throw new Error("storage is blocked");
    };
    const media = new EventTarget() as EventTarget & { matches: boolean };
    media.matches = false;
    const window = Object.assign(new EventTarget(), {
      matchMedia: () => media,
      localStorage: {
        getItem: (key: string) =>
          storage ? (storage.get(key) ?? null) : refuse(),
        setItem: (key: string, value: string) =>
          storage && !full ? storage.set(key, value) : refuse(),
      },
    });
    globals.window = window;
    const theme = (await import(
      `../lib/theme?page=${++pages}`
    )) as typeof import("@/lib/theme");
    let shown = theme.readTheme();
    const stop = theme.subscribeToTheme(() => {
      shown = theme.readTheme();
    });
    return {
      chooseTheme: theme.chooseTheme,
      shown: () => shown,
      stop,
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
    const { chooseTheme, shown, systemTurns } = await page(storage);
    systemTurns(true);
    expect(shown()).toBe("dark");
    systemTurns(false);
    expect(shown()).toBe("light");

    chooseTheme("light");
    expect(storage.get(THEME_STORAGE_KEY)).toBe("light");
    systemTurns(true);
    expect(shown()).toBe("light");
  });

  test("shows a choice at once, and one made in another tab", async () => {
    const { chooseTheme, shown, stop, anotherTabChooses } = await page(
      new Map(),
    );
    chooseTheme("dark");
    expect(shown()).toBe("dark");
    anotherTabChooses("light");
    expect(shown()).toBe("light");
    stop();
    anotherTabChooses("dark");
    expect(shown()).toBe("light");
  });

  test("keeps the choice for the page when storage is blocked", async () => {
    const { chooseTheme, shown, systemTurns } = await page(null);
    chooseTheme("dark");
    systemTurns(false);
    expect(shown()).toBe("dark");
  });

  test("shows a choice that cannot replace the saved one", async () => {
    const { chooseTheme, shown, anotherTabChooses } = await page(
      new Map([[THEME_STORAGE_KEY, "light"]]),
      true,
    );
    chooseTheme("dark");
    expect(shown()).toBe("dark");
    anotherTabChooses("light");
    expect(shown()).toBe("light");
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

test("the generated theme files match gocciaTheme.ts", async () => {
  // If not, run `bunx astryx theme build src/themes/goccia/gocciaTheme.ts`.
  const source = path.join(import.meta.dir, "../themes/goccia/gocciaTheme.ts");
  expect(await themeBuild(source, { check: true })).toMatchObject({
    data: { upToDate: true, stale: [] },
  });
});

describe("text contrast", () => {
  const theme = readFileSync(
    path.join(import.meta.dir, "../themes/goccia/goccia.css"),
    "utf8",
  );
  /** A colour's light and dark value. */
  const color = (name: string) => {
    const [, light = "", dark = light] =
      theme.match(
        new RegExp(` --${name}: (?:light-dark\\()?(#\\w{6})(?:, (#\\w{6}))?`),
      ) ?? [];
    return [light, dark];
  };
  /** WCAG 2.2's relative luminance. */
  const luminance = (hex: string) =>
    [0.2126, 0.7152, 0.0722].reduce((sum, weight, i) => {
      const channel = Number.parseInt(hex.slice(1 + 2 * i, 3 + 2 * i), 16);
      const v = channel / 255;
      return (
        sum + weight * (v <= 0.04045 ? v / 12.92 : ((v + 0.055) / 1.055) ** 2.4)
      );
    }, 0);
  const contrast = (a: string, b: string) => {
    const [low, high] = [luminance(a), luminance(b)].sort((x, y) => x - y);
    return (high + 0.05) / (low + 0.05);
  };

  // Text and its ground. Filled buttons are the first pair the other way round.
  test.each([
    ["amber", "paper"],
    ["amber-2", "paper-2"],
    ["amber-2", "paper-3"],
    ["ink-2", "paper-3"],
    ["ink-3", "paper"],
  ])("%s reads on %s in both themes", (text, ground) => {
    for (const mode of [0, 1])
      expect(contrast(color(text)[mode], color(ground)[mode])).toBeGreaterThan(
        4.5,
      );
  });

  test("the light grey reads on a card, and a code panel's on its header", () => {
    expect(contrast(color("ink-3")[0], color("paper-2")[0])).toBeGreaterThan(
      4.5,
    );
    expect(contrast(color("code-dim")[0], color("paper-3")[1])).toBeGreaterThan(
      4.5,
    );
    for (const token of ["comment", "punctuation"])
      expect(theme).toContain(`--color-syntax-${token}: var(--code-dim);`);
  });

  test("a place with a darker ground takes the colours that read there", () => {
    const css = readFileSync(
      path.join(import.meta.dir, "../app/globals.css"),
      "utf8",
    );
    const declaring = (declaration: string) =>
      css
        .split("}")
        .filter((rule) => rule.includes(`${declaration};`))
        .join();
    // Grey on a code panel.
    for (const panel of [".console-panel", ".astryx-code-block"])
      expect(declaring("--ink-3: var(--code-dim)")).toContain(panel);
    // Links on a tinted box.
    const links = declaring(
      "--accent: light-dark(var(--amber-2), var(--amber))",
    );
    for (const box of [
      ".prestable-banner",
      ".docs-main th",
      ".docs-mobile-nav",
    ])
      expect(links).toContain(box);
  });
});
