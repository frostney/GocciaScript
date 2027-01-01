import { afterAll, describe, expect, test } from "bun:test";
import {
  existsSync,
  mkdirSync,
  mkdtempSync,
  readdirSync,
  readFileSync,
  rmSync,
  writeFileSync,
} from "node:fs";
import { tmpdir } from "node:os";
import { join } from "node:path";
import {
  brotliCompressSync,
  brotliDecompressSync,
  constants,
  gzipSync,
} from "node:zlib";
import {
  brotliFileForUrl,
  checkAssetDigest,
  checkWasmImports,
  DigestMismatchError,
  isWasmModule,
  pruneStagedEngines,
  publicFileForUrl,
  sha256Hex,
  stageWasmModules,
  wasmArchiveName,
  wasmArchiveRoot,
  wasmModulesStaged,
  wasmModuleUrls,
} from "../../scripts/lib/wasm-modules";
import { moduleImporting } from "./wasm-fixtures";

const root = mkdtempSync(join(tmpdir(), "wasm-modules-"));
afterAll(() => rmSync(root, { recursive: true, force: true }));

const WASM = new Uint8Array([0x00, 0x61, 0x73, 0x6d, 0x01, 0x00, 0x00, 0x00]);
const DIGEST = "a".repeat(64);

function brotli11Length(data: Uint8Array): number {
  return brotliCompressSync(data, {
    params: {
      [constants.BROTLI_PARAM_QUALITY]: constants.BROTLI_MAX_QUALITY,
      [constants.BROTLI_PARAM_SIZE_HINT]: data.length,
    },
  }).length;
}

function archive(name: string, files: Record<string, Uint8Array>): string {
  const dir = join(root, name);
  mkdirSync(dir, { recursive: true });
  for (const [file, data] of Object.entries(files)) {
    writeFileSync(join(dir, file), data);
  }
  return dir;
}

describe("wasm module archives", () => {
  test("names match package-release-archive.sh", () => {
    expect(wasmArchiveName("nightly")).toBe(
      "gocciascript-nightly-wasm32-wasip1.tar.gz",
    );
    expect(wasmArchiveRoot("0.19.0")).toBe("gocciascript-0.19.0-wasm32-wasip1");
  });

  test("URLs carry the tag and the archive digest", () => {
    expect(wasmModuleUrls("nightly", DIGEST)).toEqual({
      loader: "/engines/nightly/aaaaaaaaaaaaaaaa/GocciaRunner.wasm",
      testRunner: "/engines/nightly/aaaaaaaaaaaaaaaa/GocciaTestRunner.wasm",
    });
    expect(publicFileForUrl("/site/public", "/engines/v1%2B2/x/a.wasm")).toBe(
      "/site/public/engines/v1+2/x/a.wasm",
    );
  });

  test("checkAssetDigest returns the hash and refuses another digest", () => {
    expect(checkAssetDigest(WASM, `sha256:${sha256Hex(WASM)}`)).toBe(
      sha256Hex(WASM),
    );
    expect(checkAssetDigest(WASM, null)).toBe(sha256Hex(WASM));
    expect(() => checkAssetDigest(WASM, `sha256:${DIGEST}`)).toThrow(
      "digest mismatch",
    );
    // Its own class, so a replaced nightly release can be told apart (#3134).
    expect(() => checkAssetDigest(WASM, `sha256:${DIGEST}`)).toThrow(
      DigestMismatchError,
    );
  });

  test("isWasmModule checks the header", () => {
    expect(isWasmModule(WASM)).toBe(true);
    expect(isWasmModule(new TextEncoder().encode("#!/bin/sh\n"))).toBe(false);
    expect(isWasmModule(new Uint8Array(0))).toBe(false);
  });

  test("stages both modules, replacing what the tag had before", async () => {
    const publicDir = join(root, "public-stage");
    const stale = join(publicDir, "engines", "nightly", "0000000000000000");
    mkdirSync(stale, { recursive: true });
    const dir = archive("good", {
      "GocciaRunner.wasm": WASM,
      "GocciaTestRunner.wasm": WASM,
    });
    const urls = await stageWasmModules({
      archiveRoot: dir,
      tag: "nightly",
      archiveSha256: DIGEST,
      publicDir,
    });
    expect(urls).toEqual({
      ...wasmModuleUrls("nightly", DIGEST),
      bytes: { loader: WASM.length, testRunner: WASM.length },
      brotliBytes: {
        loader: brotli11Length(WASM),
        testRunner: brotli11Length(WASM),
      },
      gzipBytes: {
        loader: gzipSync(WASM).length,
        testRunner: gzipSync(WASM).length,
      },
    });
    expect(
      brotliDecompressSync(
        readFileSync(brotliFileForUrl(publicDir, urls.loader)),
      ),
    ).toEqual(Buffer.from(WASM));
    expect(
      brotliDecompressSync(
        readFileSync(brotliFileForUrl(publicDir, urls.testRunner)),
      ),
    ).toEqual(Buffer.from(WASM));
    expect(wasmModulesStaged(publicDir, urls)).toBe(true);
    expect(existsSync(stale)).toBe(false);
    rmSync(brotliFileForUrl(publicDir, urls.loader));
    expect(wasmModulesStaged(publicDir, urls)).toBe(false);
  });

  test("stages ICU's data file beside the modules when the archive has one", async () => {
    const publicDir = join(root, "public-icu");
    const data = new Uint8Array(4096).fill(7);
    const dir = archive("icu-archive", {
      "GocciaRunner.wasm": WASM,
      "GocciaTestRunner.wasm": WASM,
    });
    mkdirSync(join(dir, "icu"));
    writeFileSync(join(dir, "icu", "icudt79l.dat"), data);
    const urls = await stageWasmModules({
      archiveRoot: dir,
      tag: "nightly",
      archiveSha256: DIGEST,
      publicDir,
    });
    expect(urls.icuData).toBe(
      "/engines/nightly/aaaaaaaaaaaaaaaa/icu/icudt79l.dat",
    );
    expect(urls.bytes?.icuData).toBe(data.length);
    expect(urls.brotliBytes?.icuData).toBe(brotli11Length(data));
    expect(urls.gzipBytes?.icuData).toBe(gzipSync(data).length);
    expect(
      readFileSync(publicFileForUrl(publicDir, urls.icuData as string)),
    ).toEqual(Buffer.from(data));
    expect(
      brotliDecompressSync(
        readFileSync(brotliFileForUrl(publicDir, urls.icuData as string)),
      ),
    ).toEqual(Buffer.from(data));
    expect(wasmModulesStaged(publicDir, urls)).toBe(true);
    rmSync(brotliFileForUrl(publicDir, urls.icuData as string));
    expect(wasmModulesStaged(publicDir, urls)).toBe(false);
    rmSync(publicFileForUrl(publicDir, urls.icuData as string));
    expect(wasmModulesStaged(publicDir, urls)).toBe(false);
  });

  test("refuses an archive whose icu/ holds anything but one data file", async () => {
    const dir = archive("icu-odd", {
      "GocciaRunner.wasm": WASM,
      "GocciaTestRunner.wasm": WASM,
    });
    mkdirSync(join(dir, "icu"));
    writeFileSync(join(dir, "icu", "notes.txt"), "x");
    await expect(
      stageWasmModules({
        archiveRoot: dir,
        tag: "nightly",
        archiveSha256: DIGEST,
        publicDir: join(root, "public-icu-odd"),
      }),
    ).rejects.toThrow("not one icudt<major>l.dat");
  });

  test("checkWasmImports accepts only functions the browser's WASI host provides", () => {
    expect(() =>
      checkWasmImports(
        moduleImporting([
          ["wasi_snapshot_preview1", "fd_write"],
          ["wasi_snapshot_preview1", "proc_exit"],
        ]),
        "ok.wasm",
      ),
    ).not.toThrow();
    expect(() =>
      checkWasmImports(
        moduleImporting([
          ["wasi_snapshot_preview1", "fd_write"],
          ["wasi_snapshot_preview1", "fd_pread"],
          ["env", "host_call"],
        ]),
        "new.wasm",
      ),
    ).toThrow(
      "new.wasm imports what the browser's WASI host lacks: wasi_snapshot_preview1.fd_pread, env.host_call",
    );
  });

  test("refuses to stage a module that imports what the host lacks", async () => {
    const publicDir = join(root, "public-imports");
    const lacking = moduleImporting([["wasi_snapshot_preview1", "fd_pread"]]);
    await expect(
      stageWasmModules({
        archiveRoot: archive("lacking", {
          "GocciaRunner.wasm": WASM,
          "GocciaTestRunner.wasm": lacking,
        }),
        tag: "nightly",
        archiveSha256: DIGEST,
        publicDir,
      }),
    ).rejects.toThrow("wasi_snapshot_preview1.fd_pread");
    expect(existsSync(join(publicDir, "engines"))).toBe(false);
  });

  test("refuses an archive missing a module or holding a non-module", async () => {
    const publicDir = join(root, "public-bad");
    await expect(
      stageWasmModules({
        archiveRoot: archive("missing", { "GocciaRunner.wasm": WASM }),
        tag: "nightly",
        archiveSha256: DIGEST,
        publicDir,
      }),
    ).rejects.toThrow("has no GocciaTestRunner.wasm");
    await expect(
      stageWasmModules({
        archiveRoot: archive("native", {
          "GocciaRunner.wasm": new TextEncoder().encode("\x7fELF"),
          "GocciaTestRunner.wasm": WASM,
        }),
        tag: "nightly",
        archiveSha256: DIGEST,
        publicDir,
      }),
    ).rejects.toThrow("is not a wasm module");
    expect(existsSync(join(publicDir, "engines"))).toBe(false);
  });

  test("prunes tags that are no longer vendored", async () => {
    const publicDir = join(root, "public-prune");
    for (const tag of ["nightly", "0.18.0", "0.17.0"]) {
      mkdirSync(join(publicDir, "engines", tag), { recursive: true });
    }
    await pruneStagedEngines(publicDir, ["nightly"]);
    expect(readdirSync(join(publicDir, "engines"))).toEqual(["nightly"]);
    await pruneStagedEngines(join(root, "no-public"), []);
  });
});
