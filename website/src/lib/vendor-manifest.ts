/** Long-option flag names (e.g. `"--asi"`, `"--max-memory"`) the binary's own
 *  `--help`/usage text advertises. Probed at vendor time and stored so the
 *  API can drop sandbox flags older engines don't recognize — picking a
 *  pre-0.7.0 version still executes instead of erroring on first
 *  unknown-option. The flag *name* is captured (no `=value` suffix); see
 *  `isFlagSupported`. */
export type VendorFeatureSet = {
  loader: string[];
  testRunner: string[];
};

/** A single vendored engine release. `binaries.loader` and `binaries.testRunner`
 *  are paths *relative to* the `vendor/` directory — joining with
 *  `process.cwd()/vendor` yields the absolute path the API spawns.
 *
 *  Pre-0.7.0 archives ship `ScriptLoader` / `TestRunner`; 0.7.0-0.13 ship
 *  `GocciaScriptLoader` / `GocciaTestRunner` (rename in #333); 0.14+ ship
 *  `GocciaRunner` in place of `GocciaScriptLoader`. The `loader` field keeps
 *  its name across all three. The build script probes the archive and
 *  preserves whichever name it found, so the per-version paths captured here
 *  are the source of truth — no naming heuristics in the API. */
export type VendorEntry = {
  tag: string;
  isPrerelease?: boolean;
  publishedAt?: string | null;
  binaries: {
    loader: string;
    testRunner: string;
  };
  features?: VendorFeatureSet;
  /** The version's WebAssembly modules, for running it in the visitor's
   *  browser: site-relative URLs of `GocciaRunner.wasm` and
   *  `GocciaTestRunner.wasm`, staged under `public/engines/<tag>/<digest>/`
   *  by `scripts/fetch-binaries.ts`. Absent when the release published no
   *  `wasm32-wasip1` archive, as every release before it did. */
  wasm?: VendorWasmModules;
};

/** Site-relative URLs of a version's two WebAssembly modules, and of ICU's
 *  data file when its archive has one, which a module reads on its first use
 *  of ICU (`docs/webassembly.md#icu`). Each path carries a prefix of the
 *  archive's SHA-256, so a URL never changes content and can be cached for
 *  good. `bytes` gives each file's own size, and `brotliBytes` its precompressed
 *  brotli quality 11 size
 *  (what brotli-capable browsers actually download); `gzipBytes` keeps the
 *  gzip size as a fallback for manifests staged before brotli precompression
 *  and for clients without `br`. */
export type VendorWasmModuleSizes = {
  loader: number;
  testRunner: number;
  icuData?: number;
};

export type VendorWasmModules = {
  loader: string;
  testRunner: string;
  icuData?: string;
  bytes?: VendorWasmModuleSizes;
  brotliBytes?: VendorWasmModuleSizes;
  gzipBytes?: VendorWasmModuleSizes;
};

export type VendorManifest = {
  /** The tag the API picks when the request omits `version`. Set by the
   *  build script to the latest stable pick (`versions[0]` once stable
   *  entries are sorted newest-first); falls back to `"nightly"` only when
   *  no stable was vendored, e.g. an early-stage repo with no releases. */
  defaultVersion: string;
  /** Newest-first stable picks plus `nightly`. Order matches the
   *  order in which tags should appear in the playground dropdown. */
  versions: VendorEntry[];
};

export const EMPTY_MANIFEST: VendorManifest = {
  defaultVersion: "nightly",
  versions: [],
};

/** Extract the long-option names advertised by a binary's help text. */
export function parseAdvertisedFlags(helpText: string): string[] {
  return [...new Set(helpText.match(/--[a-z][a-z0-9-]*/g) ?? [])];
}

/** Coerce arbitrary JSON into a `VendorManifest`, dropping malformed entries
 *  and supplying defaults. Exposed so the server-side loader and tests both
 *  go through the same validation path. */
export function normalizeManifest(raw: unknown): VendorManifest {
  if (!raw || typeof raw !== "object") return EMPTY_MANIFEST;
  const r = raw as Partial<VendorManifest>;
  const versions = Array.isArray(r.versions)
    ? r.versions.filter(isValidEntry).map(withValidWasm)
    : [];
  return {
    defaultVersion:
      typeof r.defaultVersion === "string" && r.defaultVersion.length > 0
        ? r.defaultVersion
        : "nightly",
    versions,
  };
}

function isValidEntry(value: unknown): value is VendorEntry {
  if (!value || typeof value !== "object") return false;
  const entry = value as Partial<VendorEntry>;
  return (
    typeof entry.tag === "string" &&
    entry.tag.length > 0 &&
    typeof entry.binaries === "object" &&
    entry.binaries !== null &&
    typeof entry.binaries.loader === "string" &&
    typeof entry.binaries.testRunner === "string" &&
    isValidFeatures(entry.features)
  );
}

/** A malformed `wasm` field drops the field, not the entry: the native
 *  binaries still run on the server without it. */
function withValidWasm(entry: VendorEntry): VendorEntry {
  if (entry.wasm === undefined) return entry;
  if (!isValidWasm(entry.wasm)) {
    const { wasm: _malformed, ...rest } = entry;
    return rest;
  }
  const { bytes, brotliBytes, gzipBytes, ...urls } = entry.wasm;
  const sizes = Object.entries({ bytes, brotliBytes, gzipBytes });
  return {
    ...entry,
    wasm: {
      ...urls,
      ...Object.fromEntries(sizes.filter(([, size]) => isValidSizes(size))),
    },
  };
}

function isValidSizes(value: unknown): boolean {
  if (!value || typeof value !== "object") return false;
  const b = value as {
    loader?: unknown;
    testRunner?: unknown;
    icuData?: unknown;
  };
  return (
    typeof b.loader === "number" &&
    Number.isFinite(b.loader) &&
    b.loader > 0 &&
    typeof b.testRunner === "number" &&
    Number.isFinite(b.testRunner) &&
    b.testRunner > 0 &&
    (b.icuData === undefined ||
      (typeof b.icuData === "number" &&
        Number.isFinite(b.icuData) &&
        b.icuData > 0))
  );
}

function isValidWasm(value: unknown): value is VendorWasmModules {
  if (!value || typeof value !== "object") return false;
  const w = value as Partial<VendorWasmModules>;
  return (
    typeof w.loader === "string" &&
    w.loader.startsWith("/") &&
    typeof w.testRunner === "string" &&
    w.testRunner.startsWith("/") &&
    (w.icuData === undefined ||
      (typeof w.icuData === "string" && w.icuData.startsWith("/")))
  );
}

function isValidFeatures(
  value: unknown,
): value is VendorFeatureSet | undefined {
  if (value === undefined) return true;
  if (!value || typeof value !== "object") return false;
  const f = value as Partial<VendorFeatureSet>;
  return (
    Array.isArray(f.loader) &&
    f.loader.every((s) => typeof s === "string") &&
    Array.isArray(f.testRunner) &&
    f.testRunner.every((s) => typeof s === "string")
  );
}

/** Test whether the engine accepts an arg that begins with a known flag name.
 *  Long options come in two shapes:
 *
 *  - `--name=value` — split on `=` and look up the prefix.
 *  - `--name <value>` (separate args, e.g. the pre-0.14 `--allowed-host
 *    api.example.com`) — the caller passes just `--name`; we look it up
 *    directly.
 *
 *  Bare positional args (e.g. the test file path) and short options aren't
 *  flag-shaped so they always pass through. */
export function isFlagSupported(
  features: VendorFeatureSet | undefined,
  arg: string,
  kind: "loader" | "testRunner",
): boolean {
  if (!arg.startsWith("--")) return true;
  if (!features) return true; // Pre-feature manifest: don't filter.
  const name = arg.split("=", 1)[0];
  return features[kind].includes(name);
}

/** The execution backends the `--mode` flag of a release up to 0.14 selects
 *  between. GocciaScript 0.15.0 removed the flag and the tree-walk
 *  interpreter, so a newer binary only runs bytecode. */
export type ExecutionMode = "interpreted" | "bytecode";

/** The backend the website runs when the request names none (#871). */
export const DEFAULT_EXECUTION_MODE: ExecutionMode = "bytecode";

/** Whether a binary advertises `--mode`, so its backend is selectable. Only
 *  releases up to 0.14 do: 0.15.0 removed the option and exits with status 2
 *  when it is passed. The playground shows its execution-mode toggle only for
 *  such binaries, and the API sends `--mode` only to them; any other binary
 *  runs bytecode. A missing feature set is a locally built engine that was
 *  never probed. It is built from this repository, which has no `--mode`, so
 *  it does not count as supporting the flag. */
export function supportsModeFlag(
  features: VendorFeatureSet | undefined,
  kind: "loader" | "testRunner",
): boolean {
  if (!features) return false;
  return isFlagSupported(features, "--mode", kind);
}

/** The backend a binary actually runs for a request: the requested mode (or
 *  the default) when the binary takes `--mode`, and bytecode otherwise, since
 *  a binary without the option ignores the request's mode. */
export function effectiveExecutionMode(
  requested: ExecutionMode | undefined,
  features: VendorFeatureSet | undefined,
  kind: "loader" | "testRunner",
): ExecutionMode {
  if (!supportsModeFlag(features, kind)) return "bytecode";
  return requested ?? DEFAULT_EXECUTION_MODE;
}

/** The flags that refuse every host read, including imports from the
 *  project: `--deny-read` from GocciaScript 0.14.0 (ADR 0122), and the
 *  `--no-host-filesystem` it replaced. Newest first. */
export const HOST_FILESYSTEM_BOUNDARY_FLAGS = [
  "--deny-read",
  "--no-host-filesystem",
] as const;

/** The host-filesystem boundary flag a binary advertises, or null. */
export function hostFilesystemBoundaryFlag(
  flags: readonly string[] | undefined,
): string | null {
  if (!flags) return null;
  return (
    HOST_FILESYSTEM_BOUNDARY_FLAGS.find((flag) => flags.includes(flag)) ?? null
  );
}

/** Public execute/test endpoints accept attacker-controlled source, so a
 * vendored engine is selectable only when both binaries advertise the
 * fail-closed host-filesystem capability. Missing probe data is unsafe here:
 * it cannot prove that the boundary exists. */
export function isPublicExecutionSafe(entry: VendorEntry): boolean {
  return (
    hostFilesystemBoundaryFlag(entry.features?.loader) !== null &&
    hostFilesystemBoundaryFlag(entry.features?.testRunner) !== null
  );
}

/** Why a freshly vendored manifest is not fit to deploy. Each code is a
 *  state that used to ship silently and surface as a playground offering
 *  nothing but `nightly`. */
export type VendorManifestFloorViolation = {
  code:
    | "NO_STABLE_VENDORED"
    | "NO_PUBLIC_SAFE_ENGINE"
    | "NO_PUBLIC_SAFE_STABLE";
  message: string;
};

/** The deployable floor for a vendored manifest, checked by
 *  `scripts/fetch-binaries.ts` before the build is allowed to continue.
 *
 *  Per-tag fetch failures stay warnings — losing one of three precedence
 *  picks still leaves a usable playground. These three states do not:
 *  every one of them leaves the version picker with no released engine in
 *  it, which is indistinguishable from "the playground is broken".
 *
 *  Returns `null` when the manifest is fit to deploy. */
export function checkVendorManifestFloor(
  manifest: VendorManifest,
): VendorManifestFloorViolation | null {
  const stable = manifest.versions.filter((entry) => !entry.isPrerelease);
  if (stable.length === 0) {
    return {
      code: "NO_STABLE_VENDORED",
      message:
        "no stable release could be vendored — the playground would offer only prereleases",
    };
  }
  if (!manifest.versions.some(isPublicExecutionSafe)) {
    return {
      code: "NO_PUBLIC_SAFE_ENGINE",
      message:
        "no vendored engine advertises --deny-read (or --no-host-filesystem) on both binaries — the playground version picker would be empty",
    };
  }
  if (!stable.some(isPublicExecutionSafe)) {
    return {
      code: "NO_PUBLIC_SAFE_STABLE",
      message:
        "no vendored *stable* engine advertises --deny-read (or --no-host-filesystem) on both binaries — the playground would offer only nightly",
    };
  }
  return null;
}

/** Choose between the manifest read from `vendor/manifest.json` on disk and
 *  the one bundled at `src/generated/vendor-manifest.json`.
 *
 *  Both are written by the same `scripts/fetch-binaries.ts` run, so they agree
 *  on content; they differ in *reachability*. `vendor/` is traced into the
 *  API route bundles only (`next.config.mjs` → `outputFileTracingIncludes`),
 *  so a `process.cwd()` read returns nothing when the playground page renders
 *  in its own bundle. The generated JSON is a static import, so bundling
 *  includes it by construction, everywhere.
 *
 *  Disk wins when it has entries: it is the literal truth about which
 *  binaries are spawnable, and it stays correct for hand-populated `vendor/`
 *  trees built with `SKIP_VENDOR_FETCH=1`. */
export function pickVendorManifestSource(
  disk: unknown,
  generated: unknown,
): VendorManifest {
  const fromDisk = normalizeManifest(disk);
  if (fromDisk.versions.length > 0) return fromDisk;
  return normalizeManifest(generated);
}

/** The ASI flag the API actually sends for a binary, or `null` when it sends
 *  none. The flag was renamed `--asi` -> `--compat-asi` after 0.7.x (aligning it
 *  with the other `--compat-*` flags): vendored 0.7.x binaries advertise
 *  `--asi`; 0.8.0+ and `nightly` advertise `--compat-asi`. Resolved per runner
 *  kind, since the loader and test runner advertise their flags independently.
 *  `buildEngineArgs` uses this, and the playground passes both kinds to the
 *  banner, so the displayed command matches the real invocation. A missing
 *  feature set is a locally built (current) engine that was never probed, so
 *  default to the new name; `null` means the binary advertises neither name and
 *  the API omits ASI entirely. */
export function resolveAsiFlag(
  features: VendorFeatureSet | undefined,
  kind: "loader" | "testRunner",
): string | null {
  if (!features) return "--compat-asi";
  if (features[kind].includes("--compat-asi")) return "--compat-asi";
  if (features[kind].includes("--asi")) return "--asi";
  return null;
}

/** The file names of an entry's vendored binaries, for display. The loader
 *  is `GocciaScriptLoader` through 0.13 and `GocciaRunner` from 0.14.0; the
 *  manifest records whichever the archive shipped, so the playground banner
 *  names the binary the API actually spawns. */
export function binaryNames(entry: VendorEntry): {
  loader: string;
  testRunner: string;
} {
  const fileName = (binaryPath: string) =>
    binaryPath.split(/[\\/]/).pop() || binaryPath;
  return {
    loader: fileName(entry.binaries.loader),
    testRunner: fileName(entry.binaries.testRunner),
  };
}

/** Strip a leading `v` so `"v0.7.0"` and `"0.7.0"` compare equal.
 *  `"nightly"` and other non-semver tags pass through unchanged. */
function canonicalTag(tag: string): string {
  return tag.startsWith("v") ? tag.slice(1) : tag;
}

/** Look up a manifest entry by tag, accepting both `"v0.7.0"` and `"0.7.0"`.
 *  Returns `null` when the tag isn't vendored. */
export function findVersion(
  manifest: VendorManifest,
  tag: string,
): VendorEntry | null {
  const wanted = canonicalTag(tag);
  for (const entry of manifest.versions) {
    if (canonicalTag(entry.tag) === wanted) return entry;
  }
  return null;
}

/** The tag list rendered in the playground's version dropdown.
 *  Preserves the manifest's order (newest stable first, `nightly` last). */
export function listPlaygroundVersions(manifest: VendorManifest): string[] {
  return manifest.versions
    .filter(isPublicExecutionSafe)
    .map((entry) => entry.tag);
}

/** What the playground needs to run a version in the visitor's browser: its
 *  modules' URLs and the flags its binaries advertise, from which the browser
 *  builds the same arguments the API would. */
export type BrowserEngineEntry = {
  modules: VendorWasmModules;
  features: VendorFeatureSet;
};

/** The versions the playground can run in the browser, by tag: those it
 *  offers at all (`listPlaygroundVersions`) whose release has WebAssembly
 *  modules. */
export function listBrowserEngines(
  manifest: VendorManifest,
): Record<string, BrowserEngineEntry> {
  const engines: Record<string, BrowserEngineEntry> = {};
  for (const entry of manifest.versions) {
    // A public-safe entry always has its probed features.
    if (!entry.wasm || !entry.features || !isPublicExecutionSafe(entry)) {
      continue;
    }
    engines[entry.tag] = { modules: entry.wasm, features: entry.features };
  }
  return engines;
}

/** The newest version whose module the npm package's own code can run: the
 *  package starts it with options the engine has from `--cwd` on. */
export function packageModules(
  manifest: VendorManifest,
): { version: string; modules: VendorWasmModules } | null {
  const [found] = Object.entries(listBrowserEngines(manifest)).filter(
    ([, { features }]) => features.loader.includes("--cwd"),
  );
  return found ? { version: found[0], modules: found[1].modules } : null;
}

export function resolvePublicDefaultVersion(manifest: VendorManifest): string {
  const configured = findVersion(manifest, manifest.defaultVersion);
  if (configured && isPublicExecutionSafe(configured)) return configured.tag;
  return (
    manifest.versions.find(isPublicExecutionSafe)?.tag ??
    manifest.defaultVersion
  );
}
