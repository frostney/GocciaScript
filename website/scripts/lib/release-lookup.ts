/** The release lookups of `scripts/fetch-binaries.ts`: which tags to vendor
 *  and the release record each one is downloaded from.
 *
 *  GitHub's API answers them. A token (`githubToken`) goes to
 *  `https://api.github.com/` only. A lookup GitHub refuses with a token
 *  (401, 403 or 429: an expired or revoked token, or its limit) is sent once
 *  more without one. When the releases list is still refused that way, which
 *  is how GitHub answers an unauthenticated caller over its hourly limit, the
 *  build vendors what the live site serves: the tags of its `/api/versions`,
 *  each from its release download address on `github.com`, which the API's
 *  limit does not count. Any other failure (a 404, a 5xx, the network) is not
 *  a refusal and fails as it always did.
 *
 *  Everything reaches the network through the `fetch` the caller passes, so
 *  the tests run these lookups against stand-ins. */

import {
  GITHUB_REFUSED_STATUSES,
  type GithubToken,
  githubToken,
  pickPrecedenceVersions,
} from "../../src/lib/github";

/** The one origin a GitHub token is sent to. */
export const GITHUB_API_ORIGIN = "https://api.github.com";

/** Where the build reads the live site's vendored tags when GitHub refuses
 *  the releases list. `scripts/vercel-ignore.sh` reads the same address. */
export const DEFAULT_SITE_VERSIONS_URL =
  "https://www.gocciascript.dev/api/versions";

const USER_AGENT = "gocciascript-website-build";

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
 *  and the variable its token came from (never the token). A token GitHub
 *  refuses gets one more attempt without it. Throws `GithubRefusalError`
 *  when the last attempt was refused, and a plain `Error` with today's
 *  `<label> HTTP <status>` text for any other failure. */
export async function githubApiGet<T>(
  url: string,
  label: string,
  ctx: LookupContext,
): Promise<T> {
  const attempts: string[] = [];
  const send = async (token: GithubToken | null): Promise<Response> => {
    const headers: Record<string, string> = {
      Accept: "application/vnd.github+json",
      "X-GitHub-Api-Version": "2022-11-28",
      "User-Agent": USER_AGENT,
    };
    if (token) headers.Authorization = `Bearer ${token.value}`;
    const res = await ctx.fetch(url, { headers });
    const status = `HTTP ${res.status}${res.statusText ? ` ${res.statusText}` : ""}`;
    const attempt = `${status} ${token ? `with ${token.variable}` : "without a token"}`;
    attempts.push(attempt);
    ctx.log(`${label}: ${attempt}`);
    return res;
  };

  const token = isGithubApiUrl(url) ? githubToken(ctx.env) : null;
  let res = await send(token);
  if (token && GITHUB_REFUSED_STATUSES.has(res.status)) {
    res = await send(null);
  }
  if (res.ok) return (await res.json()) as T;
  if (GITHUB_REFUSED_STATUSES.has(res.status)) {
    throw new GithubRefusalError(label, attempts);
  }
  throw new Error(`${label} HTTP ${res.status} ${res.statusText}`);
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
  const res = await ctx.fetch(url, {
    headers: { Accept: "application/json", "User-Agent": USER_AGENT },
  });
  if (!res.ok) throw new Error(`HTTP ${res.status} ${res.statusText}`);
  const body = (await res.json()) as { vendored?: unknown };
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
    if (tag.toLowerCase() === nightlyTag.toLowerCase()) continue;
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
  const isNightly = (tag: string) =>
    tag.toLowerCase() === nightlyTag.toLowerCase();
  const repoUrl = `${githubApiRoot(ctx.env)}/repos/${repo}`;
  const fromDownloads = (tag: string) =>
    downloadAddressRelease(repo, tag, options.assetNames(tag), isNightly(tag));

  /** The single-release lookup. A refused one falls back to the record the
   *  releases list gave for the tag, or for `nightly` to its download
   *  address; anything else throws as before. */
  const lookUp =
    (listed: Map<string, GhRelease>) =>
    async (tag: string): Promise<GhRelease> => {
      try {
        return await githubApiGet<GhRelease>(
          `${repoUrl}/releases/tags/${encodeURIComponent(tag)}`,
          `release ${tag}`,
          ctx,
        );
      } catch (err) {
        if (!(err instanceof GithubRefusalError)) throw err;
        const record = listed.get(tag);
        if (record) {
          ctx.warn(`${err.message}; using its record from the releases list`);
          return record;
        }
        if (isNightly(tag)) {
          ctx.warn(`${err.message}; using its release download address`);
          return fromDownloads(tag);
        }
        throw err;
      }
    };

  if (options.explicitTags) {
    return {
      stableTags: options.explicitTags,
      source: "explicit",
      release: lookUp(new Map()),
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
    return {
      stableTags,
      source: "site",
      release: async (tag) => fromDownloads(tag),
    };
  }

  return {
    stableTags: pickStableTags(releases, nightlyTag),
    source: "github",
    release: lookUp(new Map(releases.map((r) => [r.tag_name, r]))),
  };
}
