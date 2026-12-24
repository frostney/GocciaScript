import { expect, test } from "bun:test";
import { readFileSync } from "node:fs";
import path from "node:path";
import { hasOwnTextSize } from "@/components/site-theme";

const site = path.join(import.meta.dir, "../..");
const read = (file: string) => readFileSync(path.join(site, file), "utf8");

test("the page names the theme that globals.css loads", () => {
  // Without Astryx's `<Theme>`, nothing else applies the stylesheet's rules.
  const [, name] =
    read("src/app/layout.tsx").match(/<html [^>]*data-astryx-theme="(\w+)"/) ??
    [];
  expect(read("src/app/globals.css")).toContain(
    `@import "../themes/${name}/${name}.css";`,
  );
  expect(read(`src/themes/${name}/${name}.css`)).toContain(
    `@scope ([data-astryx-theme="${name}"])`,
  );
});

test.each([
  // A browser without Apple's system font answers "" for it.
  { reader: "an iPhone with no choice", font: "17px", size: 17, own: false },
  { reader: "a Mac", font: "13px", size: 13, own: false },
  { reader: "an iPhone with larger text", font: "23px", size: 23, own: true },
  { reader: "an iPhone with smaller text", font: "14px", size: 14, own: true },
  { reader: "Android with no choice", font: "", size: 100, own: false },
  { reader: "Android with larger text", font: "", size: 130, own: true },
])("the text size of $reader", ({ font, size, own }) => {
  const names = ["document", "getComputedStyle"] as const;
  const saved = names.map((name) =>
    Object.getOwnPropertyDescriptor(globalThis, name),
  );
  const probe = {
    style: {
      fontSize: "",
      get font() {
        return font;
      },
      set font(_value: string) {},
    },
    remove() {},
  };
  const fakes = {
    document: { createElement: () => probe, body: { append() {} } },
    getComputedStyle: () => ({ fontSize: `${size}px` }),
  };
  for (const name of names)
    Object.defineProperty(globalThis, name, {
      configurable: true,
      value: fakes[name],
    });
  try {
    expect(hasOwnTextSize()).toBe(own);
    // Only a browser without Apple's font is asked for a scale.
    expect(probe.style.fontSize !== "").toBe(font === "");
  } finally {
    names.forEach((name, index) => {
      const descriptor = saved[index];
      if (descriptor) Object.defineProperty(globalThis, name, descriptor);
      else Reflect.deleteProperty(globalThis, name);
    });
  }
});
