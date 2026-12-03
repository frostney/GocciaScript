import { afterAll, describe, expect, test } from "bun:test";
import { mkdirSync, mkdtempSync, rmSync, writeFileSync } from "node:fs";
import { tmpdir } from "node:os";
import { join } from "node:path";
import {
  BROTLI_ACCEPT_ENCODING_PATTERN,
  engineHeaders,
  engineRewrites,
  listStagedEngineAssets,
} from "../lib/engine-compression.mjs";

const root = mkdtempSync(join(tmpdir(), "engine-compression-"));
afterAll(() => rmSync(root, { recursive: true, force: true }));

const brotliRegex = new RegExp(`^${BROTLI_ACCEPT_ENCODING_PATTERN}$`);

describe("engine brotli negotiation", () => {
  test("matches Accept-Encoding headers that accept br", () => {
    for (const header of [
      "br",
      "BR",
      "gzip, deflate, br",
      "gzip, deflate, br, zstd",
      "zstd, br, gzip",
      "br, gzip",
      "gzip,br",
      "br;q=1",
      "br;q=1.",
      "br;q=1.0",
      "br;q=1.000",
      "gzip, br;q=0.8, deflate;q=0.5",
      "gzip, br ; Q=0.001",
      "br;q=0.01",
      "br;q=0.1",
      "gzip, BR;q=0.5, zstd",
    ]) {
      expect(brotliRegex.test(header)).toBe(true);
    }
  });

  test("rejects Accept-Encoding headers without br or with br;q=0", () => {
    for (const header of [
      "",
      "gzip",
      "gzip, deflate",
      "identity",
      "*",
      "zstd",
      "x-br",
      "br2",
      "abra",
      "br;q=0",
      "br;q=0.0",
      "br;q=0.00",
      "br;q=0.000",
      "gzip, br;q=0, deflate",
      "gzip, br ; q=0.000 , zstd",
      "br;q=1.5",
    ]) {
      expect(brotliRegex.test(header)).toBe(false);
    }
  });

  test("emits no brotli rewrites when public/engines is empty", () => {
    const emptyPublic = join(root, "empty-public");
    mkdirSync(emptyPublic, { recursive: true });
    expect(listStagedEngineAssets(emptyPublic)).toEqual([]);
    expect(engineRewrites(emptyPublic)).toEqual([]);
    const headers = engineHeaders(emptyPublic);
    expect(headers).toHaveLength(1);
    expect(headers[0].source).toBe("/engines/:path*.wasm");
  });

  test("emits exact-path headers and rewrites only for staged assets with .br siblings", () => {
    const publicDir = join(root, "staged-public");
    const verDir = join(publicDir, "engines", "0.19.0", "ec58c32b8937cb7c");
    mkdirSync(join(verDir, "icu"), { recursive: true });
    writeFileSync(join(verDir, "GocciaRunner.wasm"), "raw-wasm");
    writeFileSync(join(verDir, "GocciaRunner.wasm.br"), "br-wasm");
    writeFileSync(join(verDir, "GocciaTestRunner.wasm"), "raw-test");
    writeFileSync(join(verDir, "icu", "icudt79l.dat"), "raw-dat");
    writeFileSync(join(verDir, "icu", "icudt79l.dat.br"), "br-dat");

    const assets = listStagedEngineAssets(publicDir);
    expect(assets).toEqual([
      {
        urlPath: "/engines/0.19.0/ec58c32b8937cb7c/GocciaRunner.wasm",
        ext: ".wasm",
        hasBrotli: true,
      },
      {
        urlPath: "/engines/0.19.0/ec58c32b8937cb7c/GocciaTestRunner.wasm",
        ext: ".wasm",
        hasBrotli: false,
      },
      {
        urlPath: "/engines/0.19.0/ec58c32b8937cb7c/icu/icudt79l.dat",
        ext: ".dat",
        hasBrotli: true,
      },
    ]);

    const rewrites = engineRewrites(publicDir);
    expect(rewrites.map((r) => [r.source, r.destination])).toEqual([
      [
        "/engines/0.19.0/ec58c32b8937cb7c/GocciaRunner.wasm",
        "/engines/0.19.0/ec58c32b8937cb7c/GocciaRunner.wasm.br",
      ],
      [
        "/engines/0.19.0/ec58c32b8937cb7c/icu/icudt79l.dat",
        "/engines/0.19.0/ec58c32b8937cb7c/icu/icudt79l.dat.br",
      ],
    ]);
    const expectedHas = [
      {
        type: "header",
        key: "accept-encoding",
        value: BROTLI_ACCEPT_ENCODING_PATTERN,
      },
    ];
    for (const rewrite of rewrites) {
      expect(rewrite.has).toEqual(expectedHas);
    }

    const headers = engineHeaders(publicDir);
    const wasmUrl = "/engines/0.19.0/ec58c32b8937cb7c/GocciaRunner.wasm";
    const testRunnerUrl =
      "/engines/0.19.0/ec58c32b8937cb7c/GocciaTestRunner.wasm";
    const datUrl = "/engines/0.19.0/ec58c32b8937cb7c/icu/icudt79l.dat";

    // Unconditional rules carry immutable caching, Vary: Accept-Encoding, and
    // application/wasm, and must precede the conditional br override rules so
    // `.dat`'s brotli Content-Type (`application/octet-stream`) wins.
    const wasmBaseIdx = headers.findIndex(
      (h) => h.source === wasmUrl && h.has === undefined,
    );
    const wasmBrIdx = headers.findIndex(
      (h) => h.source === wasmUrl && h.has !== undefined,
    );
    expect(wasmBaseIdx).toBeGreaterThanOrEqual(0);
    expect(wasmBrIdx).toBeGreaterThan(wasmBaseIdx);
    expect(headers[wasmBaseIdx].headers).toEqual([
      { key: "Cache-Control", value: "public, max-age=31536000, immutable" },
      { key: "Vary", value: "Accept-Encoding" },
      { key: "Content-Type", value: "application/wasm" },
    ]);
    expect(headers[wasmBrIdx].has).toEqual(expectedHas);
    expect(headers[wasmBrIdx].headers).toEqual([
      { key: "Content-Encoding", value: "br" },
      { key: "Content-Type", value: "application/wasm" },
    ]);

    const wasmDirectBr = headers.find((h) => h.source === `${wasmUrl}.br`);
    expect(wasmDirectBr?.has).toBeUndefined();
    expect(wasmDirectBr?.headers).toEqual([
      { key: "Cache-Control", value: "public, max-age=31536000, immutable" },
      { key: "Content-Encoding", value: "br" },
      { key: "Content-Type", value: "application/wasm" },
    ]);

    // Without a `.br` sibling, only the unconditional rule is emitted.
    expect(
      headers.find((h) => h.source === testRunnerUrl && h.has === undefined)
        ?.headers,
    ).toEqual([
      { key: "Cache-Control", value: "public, max-age=31536000, immutable" },
      { key: "Vary", value: "Accept-Encoding" },
      { key: "Content-Type", value: "application/wasm" },
    ]);
    expect(
      headers.find((h) => h.source === testRunnerUrl && h.has !== undefined),
    ).toBeUndefined();
    expect(
      headers.find((h) => h.source === `${testRunnerUrl}.br`),
    ).toBeUndefined();

    const datBaseIdx = headers.findIndex(
      (h) => h.source === datUrl && h.has === undefined,
    );
    const datBrIdx = headers.findIndex(
      (h) => h.source === datUrl && h.has !== undefined,
    );
    expect(datBaseIdx).toBeGreaterThanOrEqual(0);
    expect(datBrIdx).toBeGreaterThan(datBaseIdx);
    expect(headers[datBaseIdx].headers).toEqual([
      { key: "Cache-Control", value: "public, max-age=31536000, immutable" },
      { key: "Vary", value: "Accept-Encoding" },
      { key: "Content-Type", value: "application/wasm" },
    ]);
    expect(headers[datBrIdx].has).toEqual(expectedHas);
    expect(headers[datBrIdx].headers).toEqual([
      { key: "Content-Encoding", value: "br" },
      { key: "Content-Type", value: "application/octet-stream" },
    ]);

    const datDirectBr = headers.find((h) => h.source === `${datUrl}.br`);
    expect(datDirectBr?.has).toBeUndefined();
    expect(datDirectBr?.headers).toEqual([
      { key: "Cache-Control", value: "public, max-age=31536000, immutable" },
      { key: "Content-Encoding", value: "br" },
      { key: "Content-Type", value: "application/octet-stream" },
    ]);
  });

  test("percent-encodes route metacharacters in both source and destination", () => {
    const publicDir = join(root, "special-tag-public");
    const verDir = join(publicDir, "engines", "v1(a)*2", "0123456789abcdef");
    mkdirSync(verDir, { recursive: true });
    writeFileSync(join(verDir, "GocciaRunner.wasm"), "raw");
    writeFileSync(join(verDir, "GocciaRunner.wasm.br"), "br");

    const rewrites = engineRewrites(publicDir);
    expect(rewrites).toHaveLength(1);
    expect(rewrites[0].source).toBe(
      "/engines/v1%28a%29%2A2/0123456789abcdef/GocciaRunner.wasm",
    );
    expect(rewrites[0].destination).toBe(
      "/engines/v1%28a%29%2A2/0123456789abcdef/GocciaRunner.wasm.br",
    );
  });
});
