import { describe, expect, test } from "bun:test";
import { readFileSync } from "node:fs";
import path from "node:path";
import { LOGO_CUP, LOGO_DROP, LOGO_LIGHT_COLORS } from "@/components/logo-mark";

const REPOSITORY = path.join(import.meta.dir, "../../..");
const read = (file: string) =>
  readFileSync(path.join(REPOSITORY, file), "utf8");

/** The mark's colours in a theme: the tokens the site draws it with. */
function themeColors(selector: string) {
  const css = read("website/src/app/globals.css");
  const start = css.indexOf(`\n${selector} {`);
  const block = css.slice(start, css.indexOf("\n}", start));
  const token = (name: string) =>
    block.match(new RegExp(`--${name}: (#[0-9a-f]{6});`))?.[1] ?? "";
  return { cup: token("forest"), drop: token("amber") };
}
const light = themeColors(":root");
const dark = themeColors('[data-theme="espresso"]');

function attributes(svg: string, name: string) {
  return [...svg.matchAll(new RegExp(` ${name}="([^"]+)"`, "g"))].map(
    (match) => match[1],
  );
}

describe("logo mark", () => {
  // README.md shows the two files; the site draws the component.
  test.each([
    ["logo.svg", light],
    ["logo-dark.svg", dark],
  ] as const)("%s has the site's outlines and theme colours", (file, colors) => {
    const svg = read(file);
    expect(attributes(svg, "d")).toEqual([LOGO_CUP, LOGO_DROP]);
    expect(attributes(svg, "fill")).toEqual([colors.cup, colors.drop]);
  });

  test("the tab icon and the generated images use the theme colours", () => {
    const icon = read("website/src/app/icon.svg");
    expect(attributes(icon, "fill")).toEqual([light.cup, light.drop]);
    expect(icon).toContain(`#cup { fill: ${dark.cup} }`);
    expect(icon).toContain(`#drop { fill: ${dark.drop} }`);
    expect(LOGO_LIGHT_COLORS).toEqual(light);
  });
});
