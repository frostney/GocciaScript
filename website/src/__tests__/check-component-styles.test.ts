import { expect, test } from "bun:test";
import { mkdirSync, mkdtempSync, rmSync, writeFileSync } from "node:fs";
import { tmpdir } from "node:os";
import path from "node:path";
import { classesWithoutRule } from "../../scripts/check-component-styles";

test("a class of built code that lost its rule is named", () => {
  const next = mkdtempSync(path.join(tmpdir(), "goccia-component-styles-"));
  const write = (file: string, text: string) => {
    mkdirSync(path.dirname(path.join(next, file)), { recursive: true });
    writeFileSync(path.join(next, file), text);
  };
  const astryx =
    ".xbrowser{} .xserver1{} .xkept12{} @media (width<1px){.xmedia1:hover{}} .xunused{}";
  try {
    write("static/chunks/a.css", ".xkept12{}");
    write("static/chunks/a.js", "x={k:'xbrowser xkept12 xmedia1'}");
    // `xvalue12` is no class of Astryx.
    write("server/chunks/ssr/b.js", "x={k:'xserver1'};xvalue12=1");
    expect(classesWithoutRule(next, astryx)).toEqual([
      "xbrowser",
      "xmedia1",
      "xserver1",
    ]);
    write("static/chunks/a.css", astryx);
    expect(classesWithoutRule(next, astryx)).toEqual([]);
    expect(() => classesWithoutRule(next, ".xother1{}")).toThrow(
      "names no Astryx class",
    );
  } finally {
    rmSync(next, { recursive: true, force: true });
  }
});
