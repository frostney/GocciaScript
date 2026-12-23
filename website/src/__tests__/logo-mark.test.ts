import { describe, expect, test } from "bun:test";
import { readFileSync } from "node:fs";
import path from "node:path";
import { LOGO_CUP, LOGO_DROP } from "@/components/logo-mark";

const REPOSITORY = path.join(import.meta.dir, "../../..");

describe("logo mark", () => {
  // README.md shows the two files; the site and its share image draw the
  // component.
  test.each([
    "logo.svg",
    "logo-dark.svg",
  ])("%s has the outlines the site draws", (file) => {
    const svg = readFileSync(path.join(REPOSITORY, file), "utf8");
    const outlines = [...svg.matchAll(/ d="([^"]+)"/g)].map((m) => m[1]);
    expect(outlines).toEqual([LOGO_CUP, LOGO_DROP]);
  });
});
