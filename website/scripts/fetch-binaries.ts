#!/usr/bin/env bun
/**
 * Fetch GocciaScript engine release archives at prebuild time and stage
 * them under `website/vendor/<tag>/` for the API route handlers to spawn
 * at request time. The set of vendored versions is `nightly` plus the
 * top three stable picks from `pickPrecedenceVersions` — same algorithm
 * the docs already use for "patch / minor / major" precedence.
 *
 * Wired up from `package.json` as part of `prebuild`, so it only runs
 * during `next build`. `next dev` skips it; the API's dev fallback chain
 * uses the locally compiled `../build/<binary>` instead.
 *
 * Two artifacts come out of a run, both describing the same vendored set:
 *
 *   - `vendor/manifest.json` — sits next to the binaries it points at, and is
 *     traced into the `/api/execute` and `/api/test` bundles along with
 *     `vendor/**` (see `next.config.mjs`). Carries `sourceAssetDigest` so a
 *     re-run can skip downloads.
 *   - `src/generated/vendor-manifest.json` — a *statically imported* copy, so
 *     every bundle that needs the version list gets it by construction. The
 *     playground page renders in its own bundle, which does not trace
 *     `vendor/**`; without this artifact its `process.cwd()` read finds
 *     nothing and the page offers an empty version picker.
 *
 * Each version whose release also published `gocciascript-<tag>-wasm32-wasip1.tar.gz`
 * gets its `GocciaRunner.wasm` and `GocciaTestRunner.wasm` staged under
 * `public/engines/<tag>/<digest>/`, which the playground's browser runner
 * fetches as static files, and both manifests record their URLs as the
 * entry's `wasm`. Releases before the WebAssembly build have no such archive;
 * that, and a failed wasm download, leaves the entry without `wasm` and is
 * never fatal.
 *
 * The run hard-fails when the resulting set is not fit to deploy — see
 * `checkVendorManifestFloor`. Individual tag failures stay warnings above
 * that floor.
 *
 * Set `SKIP_VENDOR_FETCH=1` to bypass when offline or when the binaries
 * have already been hand-placed under `vendor/`.
 *
 * Honoured env overrides:
 *   GOCCIA_REPO              — `owner/repo` (default: frostney/GocciaScript)
 *   GOCCIA_NIGHTLY_TAG       — release tag for the rolling nightly (default: nightly)
 *   GOCCIA_PLAYGROUND_TAGS   — comma-separated tag list to vendor instead of
 *                              the precedence-picked set (debug only;
 *                              `nightly` is always implicitly included)
 *   GITHUB_TOKEN             — used as Bearer for higher-quota API calls.
 *                              Unauthenticated GitHub API access is 60
 *                              requests/hour per IP, which shared CI/build
 *                              IPs exhaust; set it in the Vercel project so
 *                              release listing never silently 403s.
 *   ALLOW_NIGHTLY_ONLY_PLAYGROUND=1
 *                            — downgrade the deployability floor to a warning
 *                              (early-stage repo with no safe stable release)
 *   SKIP_VENDOR_FETCH=1      — early-out, no network fetch
 */

import { spawnSync } from "node:child_process";
import { existsSync } from "node:fs";
import {
  chmod,
  copyFile,
  mkdir,
  mkdtemp,
  readFile,
  rm,
  writeFile,
} from "node:fs/promises";
import { tmpdir } from "node:os";
import path from "node:path";
import { fileURLToPath } from "node:url";

import { pickPrecedenceVersions } from "../src/lib/github";
import {
  checkVendorManifestFloor,
  type VendorWasmModules,
} from "../src/lib/vendor-manifest";
import {
  GENERATED_MANIFEST_NOTE,
  GENERATED_MANIFEST_PATH,
} from "./ensure-generated-manifest";
import { resolveArchiveBinaryNames } from "./lib/archive-binaries";
import {
  checkAssetDigest,
  pruneStagedEngines,
  stageWasmModules,
  WASM_STAGING_REVISION,
  wasmArchiveName,
  wasmArchiveRoot,
  wasmModulesStaged,
} from "./lib/wasm-modules";

const REPO = process.env.GOCCIA_REPO ?? "frostney/GocciaScript";
const NIGHTLY_TAG = process.env.GOCCIA_NIGHTLY_TAG ?? "nightly";
const STABLE_PICKS = 3;
const here = path.dirname(fileURLToPath(import.meta.url));
const VENDOR_DIR = path.resolve(here, "..", "vendor");
const MANIFEST_PATH = path.join(VENDOR_DIR, "manifest.json");
const PUBLIC_DIR = path.resolve(here, "..", "public");
const USER_AGENT = "gocciascript-website-build";

type PlatformAsset = {
  os: "linux" | "macos" | "windows";
  arch: "x64" | "arm64" | "x86";
  ext: "zip" | "tar.gz";
};

type GhAsset = {
  name: string;
  browser_download_url: string;
  digest?: string | null;
};

type GhRelease = {
  tag_name: string;
  name?: string | null;
  draft?: boolean;
  prerelease?: boolean;
  published_at?: string | null;
  assets: GhAsset[];
};

type FeatureSet = {
  /** Long-option flags (e.g. `"--asi"`, `"--max-memory"`) the binary's own
   *  `--help` / usage text advertises. The runtime API consults this set to
   *  drop sandbox flags older engines don't recognize, so picking a
   *  pre-0.7.0 version still executes instead of erroring on first
   *  unknown-option. The flag *name* is captured (no `=value` suffix). */
  loader: string[];
  testRunner: string[];
};

type ManifestEntry = {
  tag: string;
  isPrerelease?: boolean;
  publishedAt?: string | null;
  binaries: { loader: string; testRunner: string };
  features?: FeatureSet;
  /** SHA-256 digest of the release archive — used for cache invalidation
   *  on re-runs (skip download when the GitHub-side digest still matches). */
  sourceAssetDigest?: string | null;
  /** Site-relative URLs of the version's WebAssembly modules, when its
   *  release has a `wasm32-wasip1` archive. */
  wasm?: VendorWasmModules;
  /** The wasm archive's GitHub digest, for the same re-run cache. */
  wasmSourceAssetDigest?: string | null;
  /** How the modules were staged (`WASM_STAGING_REVISION`), for the same
   *  cache: an entry staged another way is staged again. */
  wasmStaging?: number;
};

type Manifest = {
  defaultVersion: string;
  versions: ManifestEntry[];
};

function platformAsset(): PlatformAsset {
  const p = process.platform;
  const a = process.arch;
  // Match exactly the asset matrix `.github/workflows/ci.yml` publishes.
  // Anything else is a real "no asset built for this host" — fail loudly.
  if (p === "darwin") {
    if (a === "arm64" || a === "x64")
      return { os: "macos", arch: a, ext: "zip" };
    throw new Error(`unsupported macOS arch: ${a}`);
  }
  if (p === "linux") {
    if (a === "arm64" || a === "x64")
      return { os: "linux", arch: a, ext: "tar.gz" };
    throw new Error(`unsupported Linux arch: ${a}`);
  }
  if (p === "win32") {
    if (a === "ia32") return { os: "windows", arch: "x86", ext: "zip" };
    if (a === "x64") return { os: "windows", arch: "x64", ext: "zip" };
    throw new Error(`unsupported Windows arch: ${a}`);
  }
  throw new Error(`unsupported build host: ${p}/${a}`);
}

function ghHeaders(): Record<string, string> {
  const headers: Record<string, string> = {
    Accept: "application/vnd.github+json",
    "X-GitHub-Api-Version": "2022-11-28",
    "User-Agent": USER_AGENT,
  };
  if (process.env.GITHUB_TOKEN) {
    headers.Authorization = `Bearer ${process.env.GITHUB_TOKEN}`;
  }
  return headers;
}

async function fetchReleases(): Promise<GhRelease[]> {
  const url = `https://api.github.com/repos/${REPO}/releases?per_page=30`;
  const res = await fetch(url, { headers: ghHeaders() });
  if (!res.ok) {
    throw new Error(`releases list HTTP ${res.status} ${res.statusText}`);
  }
  return (await res.json()) as GhRelease[];
}

async function fetchSingleRelease(tag: string): Promise<GhRelease> {
  const url = `https://api.github.com/repos/${REPO}/releases/tags/${encodeURIComponent(tag)}`;
  const res = await fetch(url, { headers: ghHeaders() });
  if (!res.ok) {
    throw new Error(`release ${tag} HTTP ${res.status} ${res.statusText}`);
  }
  return (await res.json()) as GhRelease;
}

function pickStableTags(releases: GhRelease[]): string[] {
  const stable: string[] = [];
  for (const r of releases) {
    if (r.draft || r.prerelease) continue;
    const tag = r.tag_name;
    if (typeof tag !== "string") continue;
    if (tag.toLowerCase() === NIGHTLY_TAG.toLowerCase()) continue;
    stable.push(tag);
  }
  return pickPrecedenceVersions(stable);
}

function selectExplicitTags(): string[] | null {
  const raw = process.env.GOCCIA_PLAYGROUND_TAGS;
  if (!raw) return null;
  const tags = raw
    .split(",")
    .map((s) => s.trim())
    .filter(Boolean);
  if (tags.length === 0) return null;
  return tags.filter((t) => t.toLowerCase() !== NIGHTLY_TAG.toLowerCase());
}

function findAsset(
  release: GhRelease,
  asset: PlatformAsset,
  tag: string,
): GhAsset {
  // Asset filenames follow `gocciascript-<tag>-<os>-<arch>.<ext>` from 0.4.0
  // onward (and for nightly). Older releases don't ship the same matrix; we
  // skip vendoring them in `pickStableTags` indirectly because precedence
  // picks always select the latest patch in each line.
  const wanted = `gocciascript-${tag}-${asset.os}-${asset.arch}.${asset.ext}`;
  const match = release.assets.find((a) => a.name === wanted);
  if (!match) {
    throw new Error(
      `release ${tag} has no asset named ${wanted}; available: ${release.assets
        .map((a) => a.name)
        .join(", ")}`,
    );
  }
  return match;
}

/** Spawn a binary in two probe modes — `--help` and no-args — and union
 *  every long-option flag advertised in the resulting usage text.
 *
 *  Pre-0.7.0 `TestRunner` doesn't recognize `--help` and prints a friendly
 *  usage banner only when run with no args; modern binaries respond to
 *  `--help` cleanly. Probing both modes catches the union without needing
 *  per-version awareness here.
 *
 *  The regex anchors on indented lines (`^\s+--name`) so flags mentioned
 *  inside descriptions ("Run with --help for usage", "implies --coverage")
 *  aren't mistaken for option entries. */
function probeFlags(binaryPath: string): string[] {
  const flags = new Set<string>();
  const probes: string[][] = [["--help"], []];
  for (const args of probes) {
    const result = spawnSync(binaryPath, args, {
      encoding: "utf8",
      timeout: 5_000,
      stdio: ["ignore", "pipe", "pipe"],
    });
    const text = `${result.stdout ?? ""}\n${result.stderr ?? ""}`;
    const re = /^\s+(--[a-z][a-z0-9-]*)/gm;
    let m: RegExpExecArray | null;
    // biome-ignore lint/suspicious/noAssignInExpressions: idiomatic exec loop
    while ((m = re.exec(text)) !== null) {
      flags.add(m[1]);
    }
  }
  return Array.from(flags).sort();
}

function probeBinaryFeatures(binaries: {
  loader: string;
  testRunner: string;
}): FeatureSet {
  return {
    loader: probeFlags(path.join(VENDOR_DIR, binaries.loader)),
    testRunner: probeFlags(path.join(VENDOR_DIR, binaries.testRunner)),
  };
}

async function extractAsset(
  archivePath: string,
  ext: PlatformAsset["ext"],
  dest: string,
): Promise<void> {
  const { status, stderr } =
    ext === "zip"
      ? spawnSync("unzip", ["-q", archivePath, "-d", dest], {
          encoding: "utf8",
        })
      : spawnSync("tar", ["xzf", archivePath, "-C", dest], {
          encoding: "utf8",
        });
  if (status !== 0) {
    throw new Error(`extraction failed: ${stderr ?? "no stderr"}`);
  }
}

/** Copy the two needed binaries from an extracted archive into
 *  `vendor/<tag>/`, preserving their archive-side filenames so the
 *  manifest's recorded path matches what's on disk. The names are probed
 *  from the archive (`GocciaRunner`, then `GocciaScriptLoader`, then
 *  `ScriptLoader`) rather than derived from the tag. */
async function vendorBinaries(
  tag: string,
  archiveRoot: string,
  isWindows: boolean,
): Promise<{ loader: string; testRunner: string }> {
  const names = resolveArchiveBinaryNames(archiveRoot, isWindows);
  const versionDir = path.join(VENDOR_DIR, tag);
  await mkdir(versionDir, { recursive: true });

  for (const fname of [names.loader, names.testRunner]) {
    const src = path.join(archiveRoot, fname);
    const dest = path.join(versionDir, fname);
    await rm(dest, { force: true });
    // `rename()` fails with EXDEV when `tmpdir()` is on a different mount —
    // common on CI workers. Use `copyFile` for a reliable cross-device move.
    await copyFile(src, dest);
    if (!isWindows) {
      // Defensive: tar/unzip should preserve POSIX modes, but a permissive
      // 0o755 ensures the function can `execve` the binary.
      await chmod(dest, 0o755);
    }
  }

  // Manifest paths are relative to `vendor/`.
  return {
    loader: path.posix.join(tag, names.loader),
    testRunner: path.posix.join(tag, names.testRunner),
  };
}

/** Mirror the manifest into `src/generated/` so every bundle can import it
 *  statically. `sourceAssetDigest` is a build-cache detail and is dropped —
 *  the runtime never reads it. */
async function writeGeneratedManifest(manifest: Manifest): Promise<void> {
  const payload = {
    _note: GENERATED_MANIFEST_NOTE,
    defaultVersion: manifest.defaultVersion,
    versions: manifest.versions.map(
      ({
        sourceAssetDigest: _ignored,
        wasmSourceAssetDigest: _ignoredWasm,
        wasmStaging: _ignoredStaging,
        ...entry
      }) => entry,
    ),
  };
  await mkdir(path.dirname(GENERATED_MANIFEST_PATH), { recursive: true });
  await writeFile(
    GENERATED_MANIFEST_PATH,
    `${JSON.stringify(payload, null, 2)}\n`,
    "utf8",
  );
  console.log(
    `[fetch-binaries] wrote ${GENERATED_MANIFEST_PATH} (static import for the playground page)`,
  );
}

/** Refuse to hand a manifest to the build when it would deploy a playground
 *  with no released engine in it. Individual tag failures are warnings; this
 *  floor is not. */
function enforceDeployableFloor(manifest: Manifest): void {
  const violation = checkVendorManifestFloor(manifest);
  if (!violation) return;
  if (process.env.ALLOW_NIGHTLY_ONLY_PLAYGROUND === "1") {
    console.warn(
      `[fetch-binaries] WARN: ${violation.code}: ${violation.message} (allowed by ALLOW_NIGHTLY_ONLY_PLAYGROUND=1)`,
    );
    return;
  }
  throw new Error(
    `${violation.code}: ${violation.message}. Vendored: ${
      manifest.versions.map((v) => v.tag).join(", ") || "(nothing)"
    }. Re-run with ALLOW_NIGHTLY_ONLY_PLAYGROUND=1 only if shipping a playground without a stable engine is intended.`,
  );
}

async function loadExistingManifest(): Promise<Manifest | null> {
  if (!existsSync(MANIFEST_PATH)) return null;
  try {
    const raw = await readFile(MANIFEST_PATH, "utf8");
    return JSON.parse(raw) as Manifest;
  } catch {
    return null;
  }
}

/** Download a release asset into a new temporary directory, check it
 *  against GitHub's digest, and extract it there. The caller removes `work`.
 *  Returns the directory and the archive's SHA-256. */
async function downloadArchive(
  ghAsset: GhAsset,
  ext: PlatformAsset["ext"],
  prefix: string,
): Promise<{ work: string; sha256: string }> {
  console.log(
    `[fetch-binaries] fetching ${ghAsset.name} ← ${ghAsset.browser_download_url}`,
  );
  const work = await mkdtemp(path.join(tmpdir(), prefix));
  try {
    const res = await fetch(ghAsset.browser_download_url, {
      headers: { "user-agent": USER_AGENT },
    });
    if (!res.ok) {
      throw new Error(
        `download ${ghAsset.name} HTTP ${res.status} ${res.statusText}`,
      );
    }
    const bytes = new Uint8Array(await res.arrayBuffer());
    const sha256 = checkAssetDigest(bytes, ghAsset.digest);
    const archive = path.join(work, ghAsset.name);
    await writeFile(archive, bytes);
    await extractAsset(archive, ext, work);
    return { work, sha256 };
  } catch (err) {
    await rm(work, { recursive: true, force: true });
    throw err;
  }
}

async function fetchOne(
  tag: string,
  release: GhRelease,
  asset: PlatformAsset,
  cached: ManifestEntry | null,
): Promise<ManifestEntry> {
  const ghAsset = findAsset(release, asset, tag);
  const isWindows = asset.os === "windows";

  // Cache hit: same digest *and* both binaries already on disk.
  if (
    cached?.sourceAssetDigest &&
    ghAsset.digest &&
    cached.sourceAssetDigest === ghAsset.digest &&
    existsSync(path.join(VENDOR_DIR, cached.binaries.loader)) &&
    existsSync(path.join(VENDOR_DIR, cached.binaries.testRunner))
  ) {
    console.log(`[fetch-binaries] cache hit: ${tag} (${ghAsset.digest})`);
    // Reprobe features when the cached entry predates this field — keeps
    // older manifests forward-compatible without forcing a re-download.
    const features = cached.features ?? probeBinaryFeatures(cached.binaries);
    return {
      ...cached,
      features,
      isPrerelease: release.prerelease ? true : undefined,
      publishedAt: release.published_at ?? cached.publishedAt ?? null,
    };
  }

  const { work } = await downloadArchive(
    ghAsset,
    asset.ext,
    `goccia-vendor-${tag}-`,
  );
  try {
    const archiveRoot = path.join(
      work,
      `gocciascript-${tag}-${asset.os}-${asset.arch}`,
    );
    const binaries = await vendorBinaries(tag, archiveRoot, isWindows);
    const features = probeBinaryFeatures(binaries);

    return {
      tag,
      isPrerelease: release.prerelease ? true : undefined,
      publishedAt: release.published_at ?? null,
      binaries,
      features,
      sourceAssetDigest: ghAsset.digest ?? null,
    };
  } finally {
    await rm(work, { recursive: true, force: true });
  }
}

/** The entry with its `wasm` fields set from this release: the modules of
 *  its `wasm32-wasip1` archive, staged under `public/engines/`, or none when
 *  the release has no such archive. A failure here is a warning; the native
 *  binaries still serve the version. */
async function withWasmModules(
  tag: string,
  release: GhRelease,
  entry: ManifestEntry,
  cached: ManifestEntry | null,
): Promise<ManifestEntry> {
  const {
    wasm: _previous,
    wasmSourceAssetDigest: _previousDigest,
    wasmStaging: _previousStaging,
    ...base
  } = entry;
  const name = wasmArchiveName(tag);
  const ghAsset = release.assets.find((a) => a.name === name);
  if (!ghAsset) {
    console.log(`[fetch-binaries] ${tag}: no ${name} (browser runs off)`);
    return base;
  }

  if (
    cached?.wasm &&
    cached.wasmSourceAssetDigest &&
    ghAsset.digest &&
    cached.wasmSourceAssetDigest === ghAsset.digest &&
    cached.wasmStaging === WASM_STAGING_REVISION &&
    wasmModulesStaged(PUBLIC_DIR, cached.wasm)
  ) {
    console.log(`[fetch-binaries] cache hit: ${name} (${ghAsset.digest})`);
    return {
      ...base,
      wasm: cached.wasm,
      wasmSourceAssetDigest: cached.wasmSourceAssetDigest,
      wasmStaging: WASM_STAGING_REVISION,
    };
  }

  let work: string | null = null;
  try {
    const download = await downloadArchive(
      ghAsset,
      "tar.gz",
      `goccia-vendor-wasm-${tag}-`,
    );
    work = download.work;
    const wasm = await stageWasmModules({
      archiveRoot: path.join(work, wasmArchiveRoot(tag)),
      tag,
      archiveSha256: download.sha256,
      publicDir: PUBLIC_DIR,
    });
    return {
      ...base,
      wasm,
      wasmSourceAssetDigest: ghAsset.digest ?? null,
      wasmStaging: WASM_STAGING_REVISION,
    };
  } catch (err) {
    console.warn(
      `[fetch-binaries] WARN: ${tag}: WebAssembly modules skipped: ${(err as Error).message}`,
    );
    return base;
  } finally {
    if (work) await rm(work, { recursive: true, force: true });
  }
}

async function main(): Promise<void> {
  if (process.env.SKIP_VENDOR_FETCH === "1") {
    console.log("[fetch-binaries] SKIP_VENDOR_FETCH=1 — leaving vendor/ as-is");
    // Still mirror whatever is already staged: a hand-populated `vendor/`
    // otherwise reaches the API routes but never the playground page, which
    // reads the static import.
    const staged = await loadExistingManifest();
    if (staged) await writeGeneratedManifest(staged);
    return;
  }

  const asset = platformAsset();
  console.log(
    `[fetch-binaries] platform: ${asset.os}/${asset.arch} (.${asset.ext})`,
  );

  const cachedManifest = await loadExistingManifest();
  const cachedByTag = new Map<string, ManifestEntry>();
  if (cachedManifest) {
    for (const entry of cachedManifest.versions) {
      cachedByTag.set(entry.tag, entry);
    }
  }

  // Pick which stable tags to vendor. `GOCCIA_PLAYGROUND_TAGS` overrides for
  // debugging; otherwise fall back to the precedence picker. Either way we
  // always include `nightly`.
  const explicit = selectExplicitTags();
  let stableTags: string[];
  if (explicit) {
    stableTags = explicit.slice(0, STABLE_PICKS);
    console.log(
      `[fetch-binaries] GOCCIA_PLAYGROUND_TAGS override: ${stableTags.join(", ")}`,
    );
  } else {
    const releases = await fetchReleases();
    stableTags = pickStableTags(releases);
    console.log(
      `[fetch-binaries] precedence picks: ${stableTags.join(", ") || "(none)"}`,
    );
  }

  await mkdir(VENDOR_DIR, { recursive: true });

  const versions: ManifestEntry[] = [];

  // Fetch stable picks first (newest-first), then nightly so it ends up last
  // in the manifest order — that mirrors the dropdown UX.
  for (const tag of stableTags) {
    try {
      const release = await fetchSingleRelease(tag);
      const cached = cachedByTag.get(tag) ?? null;
      const entry = await fetchOne(tag, release, asset, cached);
      versions.push(await withWasmModules(tag, release, entry, cached));
    } catch (err) {
      // Stable miss is non-fatal: the playground will simply omit that tag
      // from the dropdown. Nightly is the hard requirement (below).
      console.warn(
        `[fetch-binaries] WARN: ${tag} skipped: ${(err as Error).message}`,
      );
    }
  }

  // Nightly: hard-fail if it doesn't land *and* there's no cached binary,
  // matching the existing fail-loud behavior of fetch-nightly-binary.mjs.
  let nightlyEntry: ManifestEntry | null = null;
  try {
    const release = await fetchSingleRelease(NIGHTLY_TAG);
    const cached = cachedByTag.get(NIGHTLY_TAG) ?? null;
    nightlyEntry = await withWasmModules(
      NIGHTLY_TAG,
      release,
      await fetchOne(NIGHTLY_TAG, release, asset, cached),
      cached,
    );
  } catch (err) {
    const cached = cachedByTag.get(NIGHTLY_TAG);
    if (
      cached &&
      existsSync(path.join(VENDOR_DIR, cached.binaries.loader)) &&
      existsSync(path.join(VENDOR_DIR, cached.binaries.testRunner))
    ) {
      console.warn(
        `[fetch-binaries] nightly fetch failed (${(err as Error).message}); reusing cached vendor/${NIGHTLY_TAG}`,
      );
      const { wasm, wasmSourceAssetDigest, wasmStaging, ...rest } = cached;
      nightlyEntry =
        wasm && wasmModulesStaged(PUBLIC_DIR, wasm)
          ? { ...rest, wasm, wasmSourceAssetDigest, wasmStaging }
          : rest;
    } else {
      throw new Error(
        `nightly is required but fetch failed and no cached binary exists: ${(err as Error).message}`,
      );
    }
  }
  versions.push(nightlyEntry);

  // Default to the latest stable pick — that's `versions[0]` because stable
  // entries are pushed newest-first before nightly is appended. Falling back
  // to nightly only happens when no stable was vendored (early-stage repo
  // with no releases yet).
  const defaultVersion =
    versions.find((v) => !v.isPrerelease)?.tag ?? NIGHTLY_TAG;
  const manifest: Manifest = {
    defaultVersion,
    versions,
  };
  await writeFile(
    MANIFEST_PATH,
    `${JSON.stringify(manifest, null, 2)}\n`,
    "utf8",
  );
  console.log(
    `[fetch-binaries] wrote ${MANIFEST_PATH} (${versions.length} version${versions.length === 1 ? "" : "s"})`,
  );

  // A version that left the vendored set, or lost its wasm archive, stops
  // being deployed as static files.
  await pruneStagedEngines(
    PUBLIC_DIR,
    versions.filter((v) => v.wasm).map((v) => v.tag),
  );

  // Order matters: the disk manifest is written first so a retry can reuse
  // its download cache even when the floor rejects this run.
  enforceDeployableFloor(manifest);
  await writeGeneratedManifest(manifest);
}

main().catch((err) => {
  console.error("[fetch-binaries] failed:", err.message ?? err);
  process.exit(1);
});
