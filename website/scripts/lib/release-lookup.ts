/** The release lookups of `scripts/fetch-binaries.ts`: which tags to vendor
 *  and the release record each one is downloaded from.
 *
 *  GitHub's API answers them, usually in one request: the releases list
 *  holds each release's record, and only a tag no list gave (`nightly` once
 *  30 newer releases exist, or a `GOCCIA_PLAYGROUND_TAGS` tag) is asked for
 *  by itself. A token (`githubToken`) goes to `https://api.github.com/`
 *  only. A lookup GitHub refuses with a token (401, 403 or 429: an expired
 *  or revoked token, or its limit) is sent once more without one, with a
 *  warning that names the variable. When the releases list is still
 *  refused that way, which is how GitHub answers an unauthenticated caller
 *  over its hourly limit, the build vendors what the live site serves: the
 *  plain version tags of its `/api/versions`, picked by the same precedence
 *  rule, and `nightly`, each from its release download address on
 *  `github.com`, which the API's limit does not count. Those archives are
 *  not checked against GitHub's digests, their entries carry no publication
 *  date, and such a build cannot learn of a release newer than the site
 *  serves (the ignore step builds again when GitHub's newest stable release
 *  is missing from the site). Server errors (`500`, `502`, `503`, `504`),
 *  `429` (except with a refused token, which falls back to unauthenticated at
 *  once), timeouts, and network errors go through `scripts/lib/retry-fetch.ts`
 *  before failing. A request whose unauthenticated attempts saw a `429`
 *  still falls back to the live site, also when it then ends in a 5xx, a
 *  timeout or a network failure, as on `main`; a 404, 5xx, timeout or
 *  network failure with no refusal fails without asking the live site.
 *
 *  Everything reaches the network through the `fetch` the caller passes, so
 *  the tests run these lookups against stand-ins. */

import { pickPrecedenceVersions } from "../../src/lib/github";
import { BinaryPairChangedError } from "./archive-binaries";
import { type GithubToken, githubToken } from "./github-token";
import {
  downloadAssetBytes,
  formatDuration,
  formatElapsed,
  formatFailureDetail,
  formatHttpFailure,
  formatHttpStatus,
  formatRetryLine,
  type NotFoundWaitInfo,
  RETRYABLE_STATUSES,
  RetryFetchError,
  type RetryFetchResult,
  type RetryOptions,
  retryFetch,
} from "./retry-fetch";
import { DigestMismatchError } from "./wasm-modules";

/** How long the nightly's lookup and archive downloads keep asking a `404`
 *  (#3134). The nightly workflow replaces its release by deleting it and
 *  creating it again, and its "Update nightly release" step, which holds that
 *  gap, took 8 s at least, 9 s in the middle and 26 s at most in the 25 runs
 *  that replaced the release among the 40 most recent on 22 Dec 2026: 60 s
 *  covers the longest more than twice. A released version's `404` is final
 *  and asked once. */
export const NIGHTLY_NOT_FOUND_WAIT_MS = 60_000;

/** The warning for one pause of a `404` wait. */
export function notFoundWaitLine(subject: string, info: NotFoundWaitInfo) {
  return `${subject}: HTTP 404 Not Found; asking again in ${formatElapsed(info.delayMs)} (a release being replaced answers 404 for a while; ${formatElapsed(info.waitedMs)} of up to ${formatDuration(info.waitMs)})`;
}

/** Whether `tag` is the rolling nightly's tag. */
export function isNightlyTag(tag: string, nightlyTag: string): boolean {
  return tag.toLowerCase() === nightlyTag.toLowerCase();
}

/** The retry options an archive download of `tag` adds to the shared rule:
 *  the nightly's archives wait out a `404` (#3134), a released version's do
 *  not. Neither does a nightly archive fetched after another one when its
 *  record has no digest: an archive that comes back after a `404` can be the
 *  next release's, and beside binaries fetched earlier only a digest tells
 *  (`checkAssetDigest` then refuses the bytes and the release is vendored
 *  again). */
function archiveRetryOptions(
  tag: string,
  nightlyTag: string,
  asset: { name: string; digest?: string | null },
  warn: (line: string) => void,
  afterEarlierArchive: boolean,
): RetryOptions | undefined {
  if (!isNightlyTag(tag, nightlyTag)) return undefined;
  if (afterEarlierArchive && !asset.digest) return undefined;
  return {
    notFoundWaitMs: NIGHTLY_NOT_FOUND_WAIT_MS,
    onNotFound: (info) =>
      warn(notFoundWaitLine(`download ${asset.name}`, info)),
  };
}

/** Download a release archive of `tag` under the shared retry rule
 *  (#2972); the nightly's archives also wait out a `404` while the nightly
 *  workflow replaces its release (#3134). `afterEarlierArchive` says another
 *  archive of the same release was fetched before this one (the wasm archive
 *  after the native one): when its record has no digest, its `404` is then
 *  final, as a released version's is. */
export function downloadReleaseAsset(
  tag: string,
  nightlyTag: string,
  asset: {
    name: string;
    browser_download_url: string;
    digest?: string | null;
  },
  ctx: Pick<LookupContext, "fetch" | "warn" | "retry">,
  options: { afterEarlierArchive?: boolean } = {},
): Promise<Uint8Array> {
  return downloadAssetBytes(asset, {
    fetch: ctx.fetch,
    userAgent: USER_AGENT,
    warn: ctx.warn,
    retry: {
      ...ctx.retry,
      ...archiveRetryOptions(
        tag,
        nightlyTag,
        asset,
        ctx.warn,
        options.afterEarlierArchive ?? false,
      ),
    },
  });
}

/** The one origin a GitHub token is sent to. */
export const GITHUB_API_ORIGIN = "https://api.github.com";

/** Where the build reads the live site's vendored tags when GitHub refuses
 *  the releases list. `scripts/vercel-ignore.sh` reads the same address. */
export const DEFAULT_SITE_VERSIONS_URL =
  "https://www.gocciascript.dev/api/versions";

/** What the build's requests call themselves. */
export const USER_AGENT = "gocciascript-website-build";

/** Statuses that refuse the caller rather than the thing asked for: a
 *  credential GitHub does not accept, or a rate limit. */
const REFUSED_STATUSES: ReadonlySet<number> = new Set([401, 403, 429]);

/** A stable release's tag as the live site may list it: `0.20.0` or
 *  `v0.20.0`, nothing more. */
const PLAIN_VERSION_TAG = /^v?\d+\.\d+\.\d+$/;

export type GhAsset = {
  name: string;
  browser_download_url: string;
  digest?: string | null;
};

export type GhRelease = {
  tag_name: string;
  name?: string | null;
  draft?: boolean;
  prerelease?: boolean;
  published_at?: string | null;
  assets: GhAsset[];
};

export type LookupContext = {
  fetch: (url: string, init: RequestInit) => Promise<Response>;
  env: Record<string, string | undefined>;
  /** One line of the build log. */
  log: (line: string) => void;
  /** One warning line of the build log. */
  warn: (line: string) => void;
  /** Retry and timeout overrides (defaults to `retry-fetch.ts`'s policy). */
  retry?: RetryOptions;
};

/** GitHub refused a lookup with every credential it was sent with. */
export class GithubRefusalError extends Error {
  constructor(
    readonly label: string,
    /** Each attempt's status and credential, in order. */
    readonly attempts: string[],
  ) {
    super(`GitHub refused the ${label}: ${attempts.join(", then ")}`);
    this.name = "GithubRefusalError";
  }
}

/** Whether `url` is on GitHub's API, the only host a token may go to. */
export function isGithubApiUrl(url: string): boolean {
  try {
    return new URL(url).origin === GITHUB_API_ORIGIN;
  } catch {
    return false;
  }
}

/** The API root the lookups use: `GOCCIA_GITHUB_API_URL`, for tests and
 *  stand-ins, or GitHub's API. A token goes only to GitHub's API, whatever
 *  this says. */
export function githubApiRoot(env: LookupContext["env"]): string {
  return (env.GOCCIA_GITHUB_API_URL || GITHUB_API_ORIGIN).replace(/\/+$/, "");
}

/** GET a GitHub API resource and parse its JSON. Logs each attempt's status
 *  and the variable its token came from (never the token). Transient server
 *  errors, timeouts and network errors are retried through `retryFetch` (and
 *  unauthenticated `429` as well); a token GitHub refuses (`401`, `403` or
 *  `429`) is not sent again and gets a fresh lookup without it. Throws
 *  `GithubRefusalError` when the last request was refused at any attempt
 *  (so a `429` retried into a `5xx` still falls back), and a plain `Error`
 *  with `<label> HTTP <status>` (plus attempt count when retried) for any
 *  other failure. */
export async function githubApiGet<T>(
  url: string,
  label: string,
  ctx: LookupContext,
  retry: RetryOptions = {},
): Promise<T> {
  const attempts: string[] = [];
  // The last refused answer (401, 403 or 429) of the current `send`, which
  // may be followed by other failures while an unauthenticated 429 is
  // retried.
  let refusal: string | null = null;
  const send = async (
    token: GithubToken | null,
  ): Promise<RetryFetchResult<string>> => {
    const headers: Record<string, string> = {
      Accept: "application/vnd.github+json",
      "X-GitHub-Api-Version": "2022-11-28",
      "User-Agent": USER_AGENT,
    };
    if (token) headers.Authorization = `Bearer ${token.value}`;
    const credential = token ? `with ${token.variable}` : "without a token";
    refusal = null;
    const watchRefusal = async (u: string, init: RequestInit) => {
      const res = await ctx.fetch(u, init);
      if (REFUSED_STATUSES.has(res.status)) {
        refusal = `${formatHttpStatus(res)} ${credential}`;
      }
      return res;
    };
    const retryOptions: RetryOptions = {
      ...ctx.retry,
      ...retry,
      onNotFound: (info) => {
        ctx.warn(notFoundWaitLine(`${label} ${credential}`, info));
        ctx.retry?.onNotFound?.(info);
      },
      // A refused token (401, 403 or 429) must not be sent again; fall back
      // to an unauthenticated lookup immediately instead of retrying with it.
      isRetryableStatus: token
        ? (status) =>
            (ctx.retry?.isRetryableStatus?.(status) ??
              RETRYABLE_STATUSES.has(status)) &&
            !REFUSED_STATUSES.has(status)
        : ctx.retry?.isRetryableStatus,
      onRetry: (info) => {
        ctx.warn(formatRetryLine(label, info, credential));
        ctx.retry?.onRetry?.(info);
      },
    };
    let result: RetryFetchResult<string>;
    try {
      result = await retryFetch(
        watchRefusal,
        url,
        { headers },
        (res) => res.text(),
        retryOptions,
      );
    } catch (err) {
      if (err instanceof RetryFetchError) {
        if (refusal) {
          attempts.push(refusal, err.message);
          throw new GithubRefusalError(label, attempts);
        }
        throw new Error(`${label}: ${err.message}`, { cause: err });
      }
      throw err;
    }
    const status = formatHttpStatus(result.response);
    const detail = result.ok ? "" : formatFailureDetail(result);
    const attempt = `${status} ${credential}${detail}`;
    if (
      !result.ok &&
      refusal &&
      !REFUSED_STATUSES.has(result.response.status)
    ) {
      attempts.push(refusal);
    }
    attempts.push(attempt);
    if (token && REFUSED_STATUSES.has(result.response.status)) {
      ctx.warn(`${label}: ${attempt}; asking again without a token`);
    } else {
      ctx.log(`${label}: ${attempt}`);
    }
    return result;
  };

  const token = isGithubApiUrl(url) ? githubToken(ctx.env) : null;
  let result = await send(token);
  if (token && !result.ok && REFUSED_STATUSES.has(result.response.status)) {
    result = await send(null);
  }
  if (result.ok) return JSON.parse(result.body) as T;
  // As on `main`, a refusal falls back (to the live site, or the nightly's
  // download address), also when an unauthenticated `429` was retried and
  // the request then failed otherwise.
  if (REFUSED_STATUSES.has(result.response.status) || refusal) {
    throw new GithubRefusalError(label, attempts);
  }
  throw new Error(`${label} ${formatHttpFailure(result)}`);
}

/** A release record built from GitHub's release download addresses
 *  (`https://github.com/<repo>/releases/download/<tag>/<asset>`, each
 *  asset's `browser_download_url`) instead of the API. It names the assets
 *  the build asks for without knowing they exist, and carries no digest and
 *  no publication date. */
export function downloadAddressRelease(
  repo: string,
  tag: string,
  assetNames: string[],
  prerelease: boolean,
): GhRelease {
  const base = `https://github.com/${repo}/releases/download/${encodeURIComponent(tag)}`;
  return {
    tag_name: tag,
    prerelease,
    published_at: null,
    assets: assetNames.map((name) => ({
      name,
      browser_download_url: `${base}/${encodeURIComponent(name)}`,
      digest: null,
    })),
  };
}

/** The tags the live site vendors, from its `/api/versions`. */
async function fetchSiteVendoredTags(
  url: string,
  ctx: LookupContext,
): Promise<string[]> {
  const result = await retryFetch(
    ctx.fetch,
    url,
    { headers: { Accept: "application/json", "User-Agent": USER_AGENT } },
    (res) => res.text(),
    {
      ...ctx.retry,
      onRetry: (info) => {
        ctx.warn(formatRetryLine(`live site version list (${url})`, info));
        ctx.retry?.onRetry?.(info);
      },
    },
  );
  if (!result.ok) throw new Error(formatHttpFailure(result));
  const body = JSON.parse(result.body) as { vendored?: unknown };
  const vendored = body?.vendored;
  if (
    !Array.isArray(vendored) ||
    !vendored.every((tag) => typeof tag === "string")
  ) {
    throw new Error("its answer has no `vendored` list of tags");
  }
  return vendored;
}

export type PlanOptions = {
  /** `owner/repo`. */
  repo: string;
  nightlyTag: string;
  /** `GOCCIA_PLAYGROUND_TAGS`, already trimmed to the picks, or `null`. */
  explicitTags: string[] | null;
  /** The archive names a download-address record lists for a tag. */
  assetNames: (tag: string) => string[];
};

export type ReleasePlan = {
  /** The stable tags to vendor, newest first. `nightly` is always vendored
   *  besides them. */
  stableTags: string[];
  /** Where the tags came from, for the log. */
  source: "explicit" | "github" | "site";
  /** The release record a tag is downloaded from. Throws when it cannot be
   *  had; a stable tag is then skipped, as before. */
  release: (tag: string) => Promise<GhRelease>;
  /** The tag's record asked for again, never the copy the releases list
   *  gave: for a release replaced since the list was read. */
  refresh: (tag: string) => Promise<GhRelease>;
};

/** The stable tags of a releases list, by `pickPrecedenceVersions`. */
export function pickStableTags(
  releases: GhRelease[],
  nightlyTag: string,
): string[] {
  const stable: string[] = [];
  for (const r of releases) {
    if (r.draft || r.prerelease) continue;
    const tag = r.tag_name;
    if (typeof tag !== "string") continue;
    if (isNightlyTag(tag, nightlyTag)) continue;
    stable.push(tag);
  }
  return pickPrecedenceVersions(stable);
}

/** Decide which tags to vendor and where each one's release record comes
 *  from (see the module comment). */
export async function planReleases(
  options: PlanOptions,
  ctx: LookupContext,
): Promise<ReleasePlan> {
  const { repo, nightlyTag } = options;
  const isNightly = (tag: string) => isNightlyTag(tag, nightlyTag);
  const repoUrl = `${githubApiRoot(ctx.env)}/repos/${repo}`;
  const fromDownloads = (tag: string) =>
    downloadAddressRelease(repo, tag, options.assetNames(tag), isNightly(tag));

  /** The single-release lookup, for a tag no releases list gave a record
   *  for. A refused one for `nightly` falls back to its download address;
   *  anything else throws as before. */
  const lookUp = async (tag: string): Promise<GhRelease> => {
    try {
      return await githubApiGet<GhRelease>(
        `${repoUrl}/releases/tags/${encodeURIComponent(tag)}`,
        `release ${tag}`,
        ctx,
        isNightly(tag) ? { notFoundWaitMs: NIGHTLY_NOT_FOUND_WAIT_MS } : {},
      );
    } catch (err) {
      if (!(err instanceof GithubRefusalError) || !isNightly(tag)) throw err;
      ctx.warn(`${err.message}; using its release download address`);
      return fromDownloads(tag);
    }
  };

  if (options.explicitTags) {
    return {
      stableTags: options.explicitTags,
      source: "explicit",
      release: lookUp,
      refresh: lookUp,
    };
  }

  let releases: GhRelease[];
  try {
    releases = await githubApiGet<GhRelease[]>(
      `${repoUrl}/releases?per_page=30`,
      "releases list",
      ctx,
    );
  } catch (err) {
    if (!(err instanceof GithubRefusalError)) throw err;
    const siteUrl =
      ctx.env.GOCCIA_SITE_VERSIONS_URL || DEFAULT_SITE_VERSIONS_URL;
    let vendored: string[];
    try {
      vendored = await fetchSiteVendoredTags(siteUrl, ctx);
    } catch (siteErr) {
      throw new Error(
        `${err.message}; and the live site's version list at ${siteUrl} could not be read either: ${(siteErr as Error).message}`,
      );
    }
    // Only tags the site lists, picked as the site picked them; nightly is
    // vendored besides them. A tag becomes a directory name and part of a
    // download address, so one that is not a plain version is left out.
    const stableTags = pickPrecedenceVersions(
      vendored.filter((tag) => !isNightly(tag) && PLAIN_VERSION_TAG.test(tag)),
    );
    ctx.warn(
      `${err.message}; vendoring what the live site serves instead (${[...stableTags, nightlyTag].join(", ")}, from ${siteUrl}) through the release download addresses, without GitHub's digests`,
    );
    const lookUpSite = async (tag: string) => fromDownloads(tag);
    return {
      stableTags,
      source: "site",
      release: lookUpSite,
      refresh: lookUpSite,
    };
  }

  // The list holds each published release's record, so a build asks the API
  // once. A draft can carry a published release's tag, so none is kept.
  const listed = new Map(
    releases.filter((r) => !r.draft).map((r) => [r.tag_name, r]),
  );
  return {
    stableTags: pickStableTags(releases, nightlyTag),
    source: "github",
    release: async (tag) => listed.get(tag) ?? lookUp(tag),
    refresh: lookUp,
  };
}

/** Whether `fresh` is a new release in place of `old`: an archive `old`
 *  names with a digest has another digest in `fresh`. A record without
 *  digests (a download-address record, after a refused lookup) proves
 *  nothing, so it is no replacement. */
function replacedBy(old: GhRelease, fresh: GhRelease): boolean {
  return old.assets.some((asset) => {
    if (!asset.digest) return false;
    const now = fresh.assets.find((a) => a.name === asset.name)?.digest;
    return Boolean(now) && now !== asset.digest;
  });
}

/** Vendor a release that its workflow may replace while the build runs (the
 *  nightly, #3134): `native` and then `wasm`, which throws a digest mismatch
 *  rather than skipping the modules. When an archive does not match its
 *  record, the record is read again, and if the release was replaced the
 *  whole release is vendored again from the new record (at most
 *  `maxRefreshes` times). A mismatch no new record explains stays what it
 *  was: the end of a native download, and for the wasm archive `withoutWasm`,
 *  the entry without its modules, as before. Once native binaries were
 *  vendored, a later failure returns `withoutWasm` of the last ones: a native
 *  step that fails leaves the binaries vendored before as they were, so that
 *  entry still describes the files on disk. The one failure that does not,
 *  `BinaryPairChangedError`, is thrown on. */
export async function vendorReplaceableRelease<E>(
  first: GhRelease,
  options: {
    refresh: () => Promise<GhRelease>;
    native: (release: GhRelease) => Promise<E>;
    wasm: (release: GhRelease, entry: E) => Promise<E>;
    withoutWasm: (entry: E, err: Error) => E;
    warn: (line: string) => void;
    maxRefreshes?: number;
  },
): Promise<E> {
  const maxRefreshes = options.maxRefreshes ?? 2;
  let release = first;
  // The native binaries last vendored, which stay on disk when a later pass
  // fails before vendoring its own.
  let entry: E | undefined;
  for (let refreshes = 0; ; refreshes++) {
    try {
      entry = await options.native(release);
      return await options.wasm(release, entry);
    } catch (err) {
      if (err instanceof BinaryPairChangedError) throw err;
      if (!(err instanceof DigestMismatchError)) {
        if (entry !== undefined)
          return options.withoutWasm(entry, err as Error);
        throw err;
      }
      let failure: Error = err;
      if (refreshes < maxRefreshes) {
        let fresh: GhRelease | undefined;
        try {
          fresh = await options.refresh();
        } catch (refreshErr) {
          failure = new DigestMismatchError(
            `${err.message}; and reading the release again failed: ${(refreshErr as Error).message}`,
          );
        }
        if (fresh && replacedBy(release, fresh)) {
          options.warn(
            `${release.tag_name}: ${err.message}; the release was replaced since its record was read, so it is fetched again from the new record`,
          );
          release = fresh;
          continue;
        }
      }
      if (entry !== undefined) return options.withoutWasm(entry, failure);
      throw failure;
    }
  }
}
