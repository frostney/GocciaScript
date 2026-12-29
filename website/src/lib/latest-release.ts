import manifest from "@/generated/vendor-manifest.json";
import {
  fetchLatestRelease,
  GITHUB_RELEASES_URL,
  type ReleaseInfo,
} from "@/lib/github";
import type { VendorManifest } from "@/lib/vendor-manifest";

/** The release whose engine the site was built with. Each release builds the
 *  site again, so no page needs a version in its source for the time GitHub
 *  does not answer. */
export function builtInRelease({
  defaultVersion,
  versions,
}: Pick<VendorManifest, "defaultVersion" | "versions">): ReleaseInfo | null {
  const entry = versions.find(({ tag }) => tag === defaultVersion);
  if (!entry || entry.tag === "nightly") return null;
  return {
    tagName: entry.tag,
    name: null,
    htmlUrl: `${GITHUB_RELEASES_URL}/tag/${entry.tag}`,
    publishedAt: entry.publishedAt ?? null,
    assets: [],
    highlights: [],
  };
}

/** The latest release, with what its notes put first. */
export async function latestRelease(): Promise<ReleaseInfo | null> {
  return (
    (await fetchLatestRelease()) ?? builtInRelease(manifest as VendorManifest)
  );
}
