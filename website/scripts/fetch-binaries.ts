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
 * never fatal. A nightly archive (native or wasm) whose digest no longer
 * matches the release record sends the nightly through again with a fresh
 * record when the release was replaced meanwhile (#3134).
 *
 * The run hard-fails when the resulting set is not fit to deploy — see
 * `checkVendorManifestFloor`. Individual tag failures stay warnings above
 * that floor.
 *
 * The release lookups ask GitHub's API with `GITHUB_TOKEN`, or
 * `GITHUB_ARTIFACT_TOKEN` when that is unset or empty. When GitHub refuses the
 * releases list, the build vendors what the live site serves instead of
 * failing: `scripts/lib/release-lookup.ts` says how, and what such a build
 * goes without.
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
 *   GITHUB_TOKEN             — Bearer token for GitHub's API (and only for
 *                              `https://api.github.com/`)
 *   GITHUB_ARTIFACT_TOKEN    — the same, read when GITHUB_TOKEN is unset or
 *                              empty
 *   GOCCIA_GITHUB_API_URL    — the API root the lookups use (default:
 *                              https://api.github.com; for stand-ins: no
 *                              token is sent anywhere else)
 *   GOCCIA_SITE_VERSIONS_URL — the live site's version list, read when
 *                              GitHub refuses the releases list (default:
 *                              https://www.gocciascript.dev/api/versions)
 *   ALLOW_NIGHTLY_ONLY_PLAYGROUND=1
 *                            — downgrade the deployability floor to a warning
 *                              (early-stage repo with no safe stable release)
 *   SKIP_VENDOR_FETCH=1      — early-out, no network fetch
 */

import { spawnSync } from "node:child_process";
import { existsSync } from "node:fs";
import { mkdir, mkdtemp, readFile, rm, writeFile } from "node:fs/promises";
import { tmpdir } from "node:os";
import path from "node:path";
import { fileURLToPath } from "node:url";

import {
  checkVendorManifestFloor,
  type VendorWasmModules,
} from "../src/lib/vendor-manifest";
import {
  GENERATED_MANIFEST_NOTE,
  GENERATED_MANIFEST_PATH,
} from "./ensure-generated-manifest";
import {
  BinaryPairChangedError,
  placeArchiveBinaries,
  resolveArchiveBinaryNames,
} from "./lib/archive-binaries";
import { probeVendoredEntries } from "./lib/probe-binary";
import {
  downloadReleaseAsset,
  type GhAsset,
  type GhRelease,
  isNightlyTag,
  type LookupContext,
  planReleases,
  vendorReplaceableRelease,
} from "./lib/release-lookup";
import {
  checkAssetDigest,
  DigestMismatchError,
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

type PlatformAsset = {
  os: "linux" | "macos" | "windows";
  arch: "x64" | "arm64" | "x86";
  ext: "zip" | "tar.gz";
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

const lookupContext: LookupContext = {
  fetch: (url, init) => fetch(url, init),
  env: process.env,
  log: (line) => console.log(`[fetch-binaries] ${line}`),
  warn: (line) => console.warn(`[fetch-binaries] WARN: ${line}`),
};

function selectExplicitTags(): string[] | null {
  const raw = process.env.GOCCIA_PLAYGROUND_TAGS;
  if (!raw) return null;
  const tags = raw
    .split(",")
    .map((s) => s.trim())
    .filter(Boolean);
  if (tags.length === 0) return null;
  return tags.filter((t) => !isNightlyTag(t, NIGHTLY_TAG));
}

/** The platform archive's name: `gocciascript-<tag>-<os>-<arch>.<ext>` from
 *  0.4.0 onward (and for nightly). Older releases don't ship the same
 *  matrix; precedence picks always select the latest patch in each line, so
 *  they are not picked. */
function platformArchiveName(tag: string, asset: PlatformAsset): string {
  return `gocciascript-${tag}-${asset.os}-${asset.arch}.${asset.ext}`;
}

function findAsset(
  release: GhRelease,
  asset: PlatformAsset,
  tag: string,
): GhAsset {
  const wanted = platformArchiveName(tag, asset);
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
  await placeArchiveBinaries(archiveRoot, versionDir, names, isWindows);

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
 *  Returns the directory and the archive's SHA-256. The nightly's archives
 *  are asked again for a while after a `404`: the nightly workflow deletes
 *  and recreates its release (#3134). `afterEarlierArchive` is passed on to
 *  `downloadReleaseAsset`. */
async function downloadArchive(
  tag: string,
  ghAsset: GhAsset,
  ext: PlatformAsset["ext"],
  prefix: string,
  afterEarlierArchive = false,
): Promise<{ work: string; sha256: string }> {
  console.log(
    `[fetch-binaries] fetching ${ghAsset.name} ← ${ghAsset.browser_download_url}`,
  );
  const work = await mkdtemp(path.join(tmpdir(), prefix));
  try {
    const bytes = await downloadReleaseAsset(
      tag,
      NIGHTLY_TAG,
      ghAsset,
      lookupContext,
      { afterEarlierArchive },
    );
    const sha256 = checkAssetDigest(bytes, ghAsset.digest);
    const archive = path.join(work, ghAsset.name);
    await writeFile(archive, bytes);
    await extractAsset(archive, ext, work);
    return { work, sha256 };
  } catch (err) {
    await removeWorkDir(work);
    throw err;
  }
}

/** Remove an archive's temporary directory. A failure is a warning: it must
 *  not replace the error being reported, nor turn binaries or modules already
 *  in place into a failed step, after which an earlier manifest entry would
 *  be returned for files it no longer describes. */
async function removeWorkDir(work: string): Promise<void> {
  try {
    await rm(work, { recursive: true, force: true });
  } catch (err) {
    console.warn(
      `[fetch-binaries] WARN: could not remove ${work}: ${(err as Error).message}`,
    );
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
    // The cached features are not reused: `main` probes every entry's
    // binaries on this machine (`probeVendoredEntries`).
    return {
      ...cached,
      isPrerelease: release.prerelease ? true : undefined,
      publishedAt: release.published_at ?? cached.publishedAt ?? null,
    };
  }

  const { work } = await downloadArchive(
    tag,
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

    return {
      tag,
      isPrerelease: release.prerelease ? true : undefined,
      publishedAt: release.published_at ?? null,
      binaries,
      sourceAssetDigest: ghAsset.digest ?? null,
    };
  } finally {
    await removeWorkDir(work);
  }
}

/** The entry without its `wasm` fields. */
function withoutWasmFields(entry: ManifestEntry): ManifestEntry {
  const {
    wasm: _previous,
    wasmSourceAssetDigest: _previousDigest,
    wasmStaging: _previousStaging,
    ...base
  } = entry;
  return base;
}

function warnWasmSkipped(tag: string, err: Error): void {
  console.warn(
    `[fetch-binaries] WARN: ${tag}: WebAssembly modules skipped: ${err.message}`,
  );
}

/** The entry with its `wasm` fields set from this release: the modules of
 *  its `wasm32-wasip1` archive, staged under `public/engines/`, or none when
 *  the release has no such archive. A failure here is a warning; the native
 *  binaries still serve the version. With `throwDigestMismatch` (the
 *  nightly), a digest mismatch is thrown instead, so the caller can read a
 *  replaced release again. */
async function withWasmModules(
  tag: string,
  release: GhRelease,
  entry: ManifestEntry,
  cached: ManifestEntry | null,
  options: { throwDigestMismatch?: boolean } = {},
): Promise<ManifestEntry> {
  const base = withoutWasmFields(entry);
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
      tag,
      ghAsset,
      "tar.gz",
      `goccia-vendor-wasm-${tag}-`,
      true,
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
    if (options.throwDigestMismatch && err instanceof DigestMismatchError) {
      throw err;
    }
    warnWasmSkipped(tag, err as Error);
    return base;
  } finally {
    if (work) await removeWorkDir(work);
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
  // debugging; otherwise the precedence picker over GitHub's releases, or
  // over the live site's tags when GitHub refuses the list. Either way we
  // always include `nightly`.
  const plan = await planReleases(
    {
      repo: REPO,
      nightlyTag: NIGHTLY_TAG,
      explicitTags: selectExplicitTags()?.slice(0, STABLE_PICKS) ?? null,
      assetNames: (tag) => [
        platformArchiveName(tag, asset),
        wasmArchiveName(tag),
      ],
    },
    lookupContext,
  );
  const stableTags = plan.stableTags;
  console.log(
    plan.source === "explicit"
      ? `[fetch-binaries] GOCCIA_PLAYGROUND_TAGS override: ${stableTags.join(", ")}`
      : `[fetch-binaries] precedence picks${plan.source === "site" ? " (from the live site)" : ""}: ${stableTags.join(", ") || "(none)"}`,
  );

  await mkdir(VENDOR_DIR, { recursive: true });

  const versions: ManifestEntry[] = [];

  // Fetch stable picks first (newest-first), then nightly so it ends up last
  // in the manifest order — that mirrors the dropdown UX.
  for (const tag of stableTags) {
    try {
      const release = await plan.release(tag);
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
  // The nightly workflow can replace the release while this runs (#3134): an
  // archive that no longer matches the record read earlier sends the nightly
  // through again with a fresh record. A wasm mismatch nothing explains is
  // the warning it always was.
  let nightlyEntry: ManifestEntry | null = null;
  try {
    const cached = cachedByTag.get(NIGHTLY_TAG) ?? null;
    nightlyEntry = await vendorReplaceableRelease(
      await plan.release(NIGHTLY_TAG),
      {
        refresh: () => plan.refresh(NIGHTLY_TAG),
        native: (release) => fetchOne(NIGHTLY_TAG, release, asset, cached),
        wasm: (release, entry) =>
          withWasmModules(NIGHTLY_TAG, release, entry, cached, {
            throwDigestMismatch: true,
          }),
        withoutWasm: (entry, err) => {
          warnWasmSkipped(NIGHTLY_TAG, err);
          return withoutWasmFields(entry);
        },
        warn: lookupContext.warn,
      },
    );
  } catch (err) {
    // A step that stopped partway through replacing the binaries left a pair
    // no entry describes, the cached one included.
    if (err instanceof BinaryPairChangedError) throw err;
    const cached = cachedByTag.get(NIGHTLY_TAG);
    if (
      cached &&
      existsSync(path.join(VENDOR_DIR, cached.binaries.loader)) &&
      existsSync(path.join(VENDOR_DIR, cached.binaries.testRunner))
    ) {
      console.warn(
        `[fetch-binaries] nightly fetch failed (${(err as Error).message}); reusing cached vendor/${NIGHTLY_TAG}`,
      );
      nightlyEntry =
        cached.wasm && wasmModulesStaged(PUBLIC_DIR, cached.wasm)
          ? cached
          : withoutWasmFields(cached);
    } else {
      throw new Error(
        `nightly is required but fetch failed and no cached binary exists: ${(err as Error).message}`,
      );
    }
  }
  versions.push(nightlyEntry);

  // Every entry's flags come from running its binaries on this machine,
  // whichever path above vendored it.
  const probed = probeVendoredEntries(versions, VENDOR_DIR, (message) =>
    console.warn(`[fetch-binaries] WARN: ${message}`),
  );

  // Default to the latest stable pick — that's `versions[0]` because stable
  // entries are pushed newest-first before nightly is appended. Falling back
  // to nightly only happens when no stable was vendored (early-stage repo
  // with no releases yet).
  const defaultVersion =
    versions.find((v) => !v.isPrerelease)?.tag ?? NIGHTLY_TAG;
  const manifest: Manifest = {
    defaultVersion,
    versions: probed,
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
