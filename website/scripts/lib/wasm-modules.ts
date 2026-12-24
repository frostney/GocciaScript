import { createHash } from "node:crypto";
import { existsSync } from "node:fs";
import {
  copyFile,
  mkdir,
  readdir,
  readFile,
  rm,
  writeFile,
} from "node:fs/promises";
import path from "node:path";
import { promisify } from "node:util";
import { brotliCompress, constants, gzipSync } from "node:zlib";
import { WASI_IMPORTS } from "../../../packages/gocciascript/src/wasi-shim";
import { encodeEnginePathSegment } from "../../src/lib/engine-compression.mjs";
import type { VendorWasmModules } from "../../src/lib/vendor-manifest";

const brotliCompressAsync = promisify(brotliCompress);

/** Suffix for precompressed brotli-11 siblings served when `Accept-Encoding`
 *  allows `br`. */
export const BROTLI_FILE_SUFFIX = ".br";

/** Brotli quality level used for build-time precompression (maximum = 11). */
export const BROTLI_QUALITY = constants.BROTLI_MAX_QUALITY;

/** The two modules a `wasm32-wasip1` release archive holds
 *  (`.github/scripts/package-release-archive.sh`). */
export const WASM_MODULE_FILES = {
  loader: "GocciaRunner.wasm",
  testRunner: "GocciaTestRunner.wasm",
} as const;

/** The directory of a `wasm32-wasip1` archive that holds ICU's data file,
 *  `icudt<major>l.dat`, which the modules read on their first use of ICU
 *  (`docs/webassembly.md#icu`). An archive from before ICU was linked in has
 *  none. */
export const ICU_DATA_DIRECTORY = "icu";
const ICU_DATA_FILE = /^icudt\d+l\.dat$/;

/** How a tag's modules are staged. A cached manifest entry staged another
 *  way (e.g. before ICU data or brotli-11 `.br` siblings were staged) is
 *  staged again. */
export const WASM_STAGING_REVISION = 4;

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
    throw new DigestMismatchError(
      `digest mismatch: expected ${digest}, got sha256:${actual}`,
    );
  }
  return actual;
}

/** Downloaded bytes that do not match their release record's digest. */
export class DigestMismatchError extends Error {
  constructor(message: string) {
    super(message);
    this.name = "DigestMismatchError";
  }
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
): Omit<VendorWasmModules, "bytes" | "brotliBytes" | "gzipBytes"> {
  const dir = `${ENGINES_URL_PREFIX}/${encodeEnginePathSegment(tag)}/${archiveSha256.slice(0, DIGEST_DIRECTORY_LENGTH)}`;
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

/** The precompressed brotli-11 sibling file under `publicDir` for `url`. */
export function brotliFileForUrl(publicDir: string, url: string): string {
  return `${publicFileForUrl(publicDir, url)}${BROTLI_FILE_SUFFIX}`;
}

/** Whether both modules of `modules`, ICU's data when named, and each file's
 *  precompressed `.br` sibling are staged under `publicDir`. */
export function wasmModulesStaged(
  publicDir: string,
  modules: Pick<VendorWasmModules, "loader" | "testRunner" | "icuData">,
): boolean {
  const urls = [
    modules.loader,
    modules.testRunner,
    ...(modules.icuData !== undefined ? [modules.icuData] : []),
  ];
  return urls.every(
    (url) =>
      existsSync(publicFileForUrl(publicDir, url)) &&
      existsSync(brotliFileForUrl(publicDir, url)),
  );
}

async function compressBrotli11(raw: Uint8Array): Promise<Buffer> {
  return await brotliCompressAsync(raw, {
    params: {
      [constants.BROTLI_PARAM_QUALITY]: BROTLI_QUALITY,
      [constants.BROTLI_PARAM_SIZE_HINT]: raw.length,
    },
  });
}

/** Copy the two modules, and ICU's data file when the archive has one, out
 *  of an extracted archive into `publicDir/engines/<tag>/<digest>/`, write a
 *  brotli quality-11 `.br` sibling beside each file, and replace whatever that
 *  tag had staged before. Throws when either module is missing or is not a
 *  WebAssembly module. */
export async function stageWasmModules(options: {
  archiveRoot: string;
  tag: string;
  archiveSha256: string;
  publicDir: string;
}): Promise<VendorWasmModules> {
  const { archiveRoot, tag, archiveSha256, publicDir } = options;
  const rawByKind: Record<keyof typeof WASM_MODULE_FILES, Buffer> = {
    loader: Buffer.alloc(0),
    testRunner: Buffer.alloc(0),
  };
  for (const [kind, file] of Object.entries(WASM_MODULE_FILES) as [
    keyof typeof WASM_MODULE_FILES,
    string,
  ][]) {
    const source = path.join(archiveRoot, file);
    if (!existsSync(source)) {
      throw new Error(`the wasm32-wasip1 archive of ${tag} has no ${file}`);
    }
    const bytes = await readFile(source);
    if (!isWasmModule(bytes)) {
      throw new Error(`${file} in the archive of ${tag} is not a wasm module`);
    }
    checkWasmImports(bytes, `${file} in the archive of ${tag}`);
    rawByKind[kind] = bytes;
  }
  const icuDataFile = await findIcuDataFile(archiveRoot);
  const urls = wasmModuleUrls(tag, archiveSha256, icuDataFile);
  const bytes: NonNullable<VendorWasmModules["bytes"]> = {
    loader: 0,
    testRunner: 0,
  };
  const brotliBytes: NonNullable<VendorWasmModules["brotliBytes"]> = {
    loader: 0,
    testRunner: 0,
  };
  const gzipBytes: NonNullable<VendorWasmModules["gzipBytes"]> = {
    loader: 0,
    testRunner: 0,
  };
  const tagDir = path.join(publicDir, "engines", tag);
  await rm(tagDir, {
    recursive: true,
    force: true,
  });

  const entries: {
    key: "loader" | "testRunner" | "icuData";
    sourcePath: string;
    destUrl: string;
    raw?: Buffer;
  }[] = [
    {
      key: "loader",
      sourcePath: path.join(archiveRoot, WASM_MODULE_FILES.loader),
      destUrl: urls.loader,
      raw: rawByKind.loader,
    },
    {
      key: "testRunner",
      sourcePath: path.join(archiveRoot, WASM_MODULE_FILES.testRunner),
      destUrl: urls.testRunner,
      raw: rawByKind.testRunner,
    },
  ];
  if (icuDataFile && urls.icuData) {
    entries.push({
      key: "icuData",
      sourcePath: path.join(archiveRoot, ICU_DATA_DIRECTORY, icuDataFile),
      destUrl: urls.icuData,
    });
  }

  try {
    await Promise.all(
      entries.map(async (item) => {
        const dest = publicFileForUrl(publicDir, item.destUrl);
        await mkdir(path.dirname(dest), { recursive: true });
        await copyFile(item.sourcePath, dest);
        const raw = item.raw ?? (await readFile(dest));
        const compressed = await compressBrotli11(raw);
        await writeFile(brotliFileForUrl(publicDir, item.destUrl), compressed);
        bytes[item.key] = raw.length;
        brotliBytes[item.key] = compressed.length;
        gzipBytes[item.key] = gzipSync(raw).length;
      }),
    );
  } catch (err) {
    await rm(tagDir, { recursive: true, force: true });
    throw err;
  }

  return { ...urls, bytes, brotliBytes, gzipBytes };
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
