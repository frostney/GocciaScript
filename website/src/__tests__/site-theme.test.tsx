import { expect, test } from "bun:test";
import { readFileSync } from "node:fs";
import path from "node:path";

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
