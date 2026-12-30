import { describe, expect, test } from "bun:test";
import { readFileSync } from "node:fs";
import path from "node:path";
import { renderToStaticMarkup } from "react-dom/server";
import { WebAssemblyPage } from "@/components/webassembly";
import { valueText } from "@/lib/run-sample";
import type { VendorManifest } from "@/lib/vendor-manifest";
import { packageModules } from "@/lib/vendor-manifest";
import {
  FIRST_RUN,
  FRAMEWORKS,
  moduleSizes,
  NEEDS,
  packageCall,
  sizeFigures,
} from "@/lib/webassembly";

const PACKAGE = path.join(import.meta.dir, "../../../packages/gocciascript");
const URLS = { loader: "/a.wasm", testRunner: "/b.wasm", icuData: "/c.dat" };

describe("the page", () => {
  const page = (engine: Parameters<typeof WebAssemblyPage>[0]["engine"]) =>
    renderToStaticMarkup(
      <WebAssemblyPage
        engine={engine}
        sizes={null}
        release={null}
        npmVersion="0.22.0-pre.1"
      />,
    );
  const html = page({ version: "0.22.0", module: { url: URLS.loader } });

  test("has one h1 and skips no heading level", () => {
    const levels = [...html.matchAll(/<h([1-6])\b/g)].map((m) => Number(m[1]));
    expect(levels[0]).toBe(1);
    expect(levels.filter((level) => level === 1)).toHaveLength(1);
    for (const [i, level] of levels.slice(1).entries())
      expect(level).toBeLessThanOrEqual(levels[i] + 1);
  });

  test("has the anchors that other pages and its own button link to", () => {
    for (const id of ["agent", "functions", "hosts"]) {
      expect(html).toContain(`id="${id}"`);
    }
  });

  test("names npm's version, and shows an output before any download", () => {
    expect(html).toContain("Version 0.22.0-pre.1 is on npm.");
    expect(html).toContain("Ada gets 10% off");
  });

  test("offers no run without a module", () => {
    expect(html).toMatch(/>Run</);
    expect(page(null)).not.toMatch(/>Run</);
  });
});

test("the module is the newest one that the package's code can start", () => {
  const version = (tag: string, flags: string[], wasm = true) => ({
    tag,
    binaries: { loader: "a", testRunner: "b" },
    features: {
      loader: ["--deny-read", ...flags],
      testRunner: ["--deny-read"],
    },
    ...(wasm && { wasm: URLS }),
  });
  const newest = (...versions: VendorManifest["versions"]) =>
    packageModules({ defaultVersion: "0.21.0", versions })?.version;
  expect(newest(version("0.21.0", []), version("nightly", ["--cwd"]))).toBe(
    "nightly",
  );
  expect(
    newest(version("0.22.0", ["--cwd"]), version("nightly", ["--cwd"])),
  ).toBe("0.22.0");
  expect(newest(version("0.22.0", ["--cwd"], false))).toBeUndefined();
});

test("the sizes are the build's, and the page leaves out what it lacks", () => {
  const sizes = moduleSizes({
    version: "0.22.0",
    modules: {
      ...URLS,
      brotliBytes: { loader: 2_542_142, testRunner: 1, icuData: 3_161_739 },
    },
  });
  expect(sizes && sizeFigures(sizes).map(({ value }) => value)).toEqual([
    "2.5 MB",
    "+3.2 MB",
  ]);
  expect(moduleSizes({ version: "0.22.0", modules: URLS })).toBeNull();
  const text = (unpacked?: number) =>
    sizeFigures({ version: "0.22.0", download: 2_542_142, unpacked })[0].text;
  expect(text(10_700_000)).toContain("10.7 MB once it's unpacked");
  expect(text()).not.toContain("unpacked");
});

test("the package needs no other one, as the page says", () => {
  const manifest = readFileSync(path.join(PACKAGE, "publish.json"), "utf8");
  expect(JSON.parse(manifest).dependencies).toBeUndefined();
});

test("the package's README has what the page tells an eve user to write", () => {
  const readme = readFileSync(path.join(PACKAGE, "README.md"), "utf8");
  const [{ steps }] = FRAMEWORKS;
  for (const { code } of steps)
    if (!code.includes("model:")) expect(readme).toContain(code);
});

test("a sample shows the functions of the page that it runs with", async () => {
  for (const { program, options } of [FIRST_RUN, ...NEEDS]) {
    const [{ options: runs }] = options;
    expect(Boolean(program)).toBe("functions" in runs);
    if (!program) continue;
    const shown = new Function(`${program.text}return functions;`)();
    expect(Object.keys(shown)).toEqual(Object.keys(runs.functions ?? {}));
    for (const [name, run] of Object.entries(runs.functions ?? {}))
      expect(await shown[name]("open")).toEqual(await run("open"));
  }
});

test("a value is shown as a text, and a long one is cut", () => {
  expect(valueText(108)).toBe("108");
  expect(valueText({ id: "o-17", n: BigInt(2) })).toBe('{"id":"o-17","n":2n}');
  const kinds = [Number.NaN, -Infinity, -0, null, undefined, true, "NaN"];
  expect(valueText(kinds)).toBe('[NaN,-Infinity,-0,null,undefined,true,"NaN"]');
  expect(valueText({ error: new TypeError("no") })).toBe(
    '{"error":TypeError: no}',
  );
  const day = new Date("2026-12-24T00:00:00Z");
  expect(valueText([day, new Date(Number.NaN), new Uint8Array([1, 2])])).toBe(
    "[2026-12-24T00:00:00.000Z,Invalid Date,Uint8Array [1,2]]",
  );
  expect(valueText("x".repeat(5000)).length).toBeLessThan(1100);
});

test("a sample's call has the options it runs with", () => {
  const call = (id: string, option: number) => {
    const need = NEEDS.find((one) => one.id === id) ?? NEEDS[0];
    return packageCall(need, need.options[option]);
  };
  expect(call("network", 0)).toBe(
    'await runFile("net.ts", { files, allowNet: ["icanhazdadjoke.com"] })',
  );
  expect(call("memory", 0)).toBe(
    'await runFile("orders.ts", { files, maxMemory: 16 * 1024 * 1024 })',
  );
  expect(call("functions", 0)).toBe(
    'await runFile("open-orders.ts", { files, functions })',
  );
  expect(call("files", 0)).toBe('await runFile("report.ts", { files })');
});
