import { describe, expect, test } from "bun:test";
import { readFileSync } from "node:fs";
import path from "node:path";
import { LOGO_CUP, LOGO_DROP, LOGO_LIGHT_COLORS } from "@/components/logo-mark";

const REPOSITORY = path.join(import.meta.dir, "../../..");
const read = (file: string) =>
  readFileSync(path.join(REPOSITORY, file), "utf8");

const css = read("website/src/themes/goccia/goccia.css");
/** A token's light and dark value. */
const token = (name: string) =>
  css
    .match(
      new RegExp(` --${name}: light-dark\\((#[0-9a-f]{6}), (#[0-9a-f]{6})\\);`),
    )
    ?.slice(1) ?? ["", ""];
const [lightCup, darkCup] = token("forest");
const [lightDrop, darkDrop] = token("logo-drop");
/** The mark's colours in each theme: the tokens the site draws it with. */
const light = { cup: lightCup, drop: lightDrop };
const dark = { cup: darkCup, drop: darkDrop };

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
