import { createHash } from "node:crypto";
import { existsSync } from "node:fs";
import { copyFile, mkdir, readdir, readFile, rm } from "node:fs/promises";
import path from "node:path";
import { gzipSync } from "node:zlib";

import type { VendorWasmModules } from "../../src/lib/vendor-manifest";
import { WASI_IMPORTS } from "../../src/lib/wasi-shim";

/** The two modules a `wasm32-wasip1` release archive holds
 *  (`.github/scripts/package-release-archive.sh`). */
export const WASM_MODULE_FILES = {
  loader: "GocciaRunner.wasm",
  testRunner: "GocciaTestRunner.wasm",
} as const;

/** The directory of a `wasm32-wasip1` archive that holds ICU's data file,
 *  `icudt<major>l.dat`, which the modules read on their first use of Intl
 *  (`docs/webassembly.md#icu`). An archive from before ICU was linked in has
 *  none. */
export const ICU_DATA_DIRECTORY = "icu";
const ICU_DATA_FILE = /^icudt\d+l\.dat$/;

/** How a tag's modules are staged. A cached manifest entry staged another
 *  way (before ICU's data was staged) is staged again. */
export const WASM_STAGING_REVISION = 2;

/** The URL path the staged modules are served under: `public/engines/` in
 *  the website, so `/engines/<tag>/<sha256 prefix>/<module>`. */
export const ENGINES_URL_PREFIX = "/engines";

/** Characters of the archive's SHA-256 that name its directory: enough that
 *  two archives of one tag never share a URL. */
const DIGEST_DIRECTORY_LENGTH = 16;

export function wasmArchiveName(tag: string): string {
  return `gocciascript-${tag}-wasm32-wasip1.tar.gz`;
}

/** The directory the archive's contents sit under. */
export function wasmArchiveRoot(tag: string): string {
  return `gocciascript-${tag}-wasm32-wasip1`;
}

export function sha256Hex(bytes: Uint8Array): string {
  return createHash("sha256").update(bytes).digest("hex");
}

/** Hash the bytes downloaded and throw when GitHub's `sha256:<hex>` digest
 *  for the asset names another. A release without a recorded digest passes.
 *  Returns the SHA-256, hex. */
export function checkAssetDigest(
  bytes: Uint8Array,
  digest: string | null | undefined,
): string {
  const actual = sha256Hex(bytes);
  const [algorithm, expected] = digest?.split(":", 2) ?? [];
  if (algorithm === "sha256" && expected && actual !== expected.toLowerCase()) {
    throw new Error(
      `digest mismatch: expected ${digest}, got sha256:${actual}`,
    );
  }
  return actual;
}

/** Whether `bytes` start like a WebAssembly binary module, version 1. */
export function isWasmModule(bytes: Uint8Array): boolean {
  const header = [0x00, 0x61, 0x73, 0x6d, 0x01, 0x00, 0x00, 0x00];
  return (
    bytes.length >= header.length && header.every((b, i) => bytes[i] === b)
  );
}

/** Throw unless every import of the module is a `wasi_snapshot_preview1`
 *  function the playground's WASI host provides (`WASI_IMPORTS`): a module
 *  that needs another would fail every browser run with a LinkError. */
export function checkWasmImports(bytes: Uint8Array, name: string): void {
  const module = new WebAssembly.Module(new Uint8Array(bytes));
  const missing = WebAssembly.Module.imports(module)
    .filter(
      (entry) =>
        entry.module !== "wasi_snapshot_preview1" ||
        !WASI_IMPORTS.includes(entry.name),
    )
    .map((entry) => `${entry.module}.${entry.name}`);
  if (missing.length > 0) {
    throw new Error(
      `${name} imports what the browser's WASI host lacks: ${missing.join(", ")}`,
    );
  }
}

/** The site-relative URLs a tag's modules are served at, under a prefix of
 *  the archive's SHA-256. */
export function wasmModuleUrls(
  tag: string,
  archiveSha256: string,
  icuDataFile?: string,
): Omit<VendorWasmModules, "gzipBytes"> {
  const dir = `${ENGINES_URL_PREFIX}/${encodeURIComponent(tag)}/${archiveSha256.slice(0, DIGEST_DIRECTORY_LENGTH)}`;
  return {
    loader: `${dir}/${WASM_MODULE_FILES.loader}`,
    testRunner: `${dir}/${WASM_MODULE_FILES.testRunner}`,
    ...(icuDataFile
      ? { icuData: `${dir}/${ICU_DATA_DIRECTORY}/${icuDataFile}` }
      : {}),
  };
}

/** The name of the archive's ICU data file, or `undefined` when it has none.
 *  Throws when its `icu/` directory holds anything else. */
export async function findIcuDataFile(
  archiveRoot: string,
): Promise<string | undefined> {
  const dir = path.join(archiveRoot, ICU_DATA_DIRECTORY);
  if (!existsSync(dir)) return undefined;
  const files = await readdir(dir);
  if (files.length !== 1 || !ICU_DATA_FILE.test(files[0])) {
    throw new Error(
      `the archive's ${ICU_DATA_DIRECTORY}/ holds ${files.join(", ") || "nothing"}, not one icudt<major>l.dat`,
    );
  }
  return files[0];
}

/** The file under `publicDir` (the website's `public/`) a URL is served
 *  from. */
export function publicFileForUrl(publicDir: string, url: string): string {
  return path.join(
    publicDir,
    ...url.split("/").filter(Boolean).map(decodeURIComponent),
  );
}

/** Whether both modules of `modules`, and ICU's data when it names it, are
 *  staged under `publicDir`. */
export function wasmModulesStaged(
  publicDir: string,
  modules: Pick<VendorWasmModules, "loader" | "testRunner" | "icuData">,
): boolean {
  return (
    existsSync(publicFileForUrl(publicDir, modules.loader)) &&
    existsSync(publicFileForUrl(publicDir, modules.testRunner)) &&
    (modules.icuData === undefined ||
      existsSync(publicFileForUrl(publicDir, modules.icuData)))
  );
}

/** Copy the two modules, and ICU's data file when the archive has one, out
 *  of an extracted archive into `publicDir/engines/<tag>/<digest>/`,
 *  replacing whatever that tag had staged before. Throws when either module
 *  is missing or is not a WebAssembly module. */
export async function stageWasmModules(options: {
  archiveRoot: string;
  tag: string;
  archiveSha256: string;
  publicDir: string;
}): Promise<VendorWasmModules> {
  const { archiveRoot, tag, archiveSha256, publicDir } = options;
  for (const file of Object.values(WASM_MODULE_FILES)) {
    const source = path.join(archiveRoot, file);
    if (!existsSync(source)) {
      throw new Error(`the wasm32-wasip1 archive of ${tag} has no ${file}`);
    }
    const bytes = await readFile(source);
    if (!isWasmModule(bytes)) {
      throw new Error(`${file} in the archive of ${tag} is not a wasm module`);
    }
    checkWasmImports(bytes, `${file} in the archive of ${tag}`);
  }
  const icuDataFile = await findIcuDataFile(archiveRoot);
  const urls = wasmModuleUrls(tag, archiveSha256, icuDataFile);
  const gzipBytes: NonNullable<VendorWasmModules["gzipBytes"]> = {
    loader: 0,
    testRunner: 0,
  };
  await rm(path.join(publicDir, "engines", tag), {
    recursive: true,
    force: true,
  });
  for (const [kind, file] of Object.entries(WASM_MODULE_FILES) as [
    keyof typeof WASM_MODULE_FILES,
    string,
  ][]) {
    const dest = publicFileForUrl(publicDir, urls[kind]);
    await mkdir(path.dirname(dest), { recursive: true });
    await copyFile(path.join(archiveRoot, file), dest);
    // About what a browser downloads: the host compresses wasm in transit.
    gzipBytes[kind] = gzipSync(await readFile(dest)).length;
  }
  if (icuDataFile && urls.icuData) {
    const dest = publicFileForUrl(publicDir, urls.icuData);
    await mkdir(path.dirname(dest), { recursive: true });
    await copyFile(
      path.join(archiveRoot, ICU_DATA_DIRECTORY, icuDataFile),
      dest,
    );
    gzipBytes.icuData = gzipSync(await readFile(dest)).length;
  }
  return { ...urls, gzipBytes };
}

/** Remove every staged tag directory under `publicDir/engines/` that is not
 *  among `keepTags`, so a version that left the vendored set stops being
 *  deployed. */
export async function pruneStagedEngines(
  publicDir: string,
  keepTags: readonly string[],
): Promise<void> {
  const enginesDir = path.join(publicDir, "engines");
  if (!existsSync(enginesDir)) return;
  for (const entry of await readdir(enginesDir)) {
    if (!keepTags.includes(entry)) {
      await rm(path.join(enginesDir, entry), { recursive: true, force: true });
    }
  }
}
