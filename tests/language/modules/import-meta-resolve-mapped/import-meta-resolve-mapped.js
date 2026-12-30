import { url as exact } from "./target.js";
import { url as prefixed } from "./folder/target.js";
import { url as noExtension } from "./no-extension";
import { url as named } from "named";
import { url as namedPrefixed } from "named/target";
import { url as namedNoExtension } from "named-no-extension";

// This folder's goccia.json maps these specifiers.
describe("import.meta.resolve of a specifier an import map maps", () => {
  const here = (path) => new URL(path, import.meta.url).href;

  test.each([
    ["./target.js", exact],
    ["./folder/target.js", prefixed],
    ["./no-extension", noExtension],
    ["named", named],
    ["named/target", namedPrefixed],
    ["named-no-extension", namedNoExtension],
  ])("%s answers with the module an import of it loads", (specifier, url) => {
    expect(import.meta.resolve(specifier)).toBe(url);
    expect(url.endsWith("/import-meta-resolve-mapped/helpers/target.js")).toBe(true);
  });

  test.each([
    ["./gone.js", "helpers/gone.js"],
    ["./folder/gone", "helpers/gone"],
    ["named-gone", "helpers/gone.js"],
  ])("%s answers with the mapped path when no file is there", (specifier, path) => {
    expect(import.meta.resolve(specifier)).toBe(here(path));
  });

  test("a path the map does not name stays as it is, without a file there", () => {
    expect(import.meta.resolve("./helpers/target")).toBe(here("helpers/target"));
    expect(import.meta.resolve("./other.js")).toBe(here("other.js"));
  });
});
