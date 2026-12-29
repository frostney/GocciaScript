import {
  GITHUB_RELEASES_URL,
  isPreStable,
  type ReleaseInfo,
  versionOfTag,
} from "@/lib/github";
import { dayIn } from "@/lib/utc-date";

// What Home and the Installation page say about the latest release, and their
// Markdown alternates. All of it is from the release itself.

export function releaseText(release: ReleaseInfo): string {
  const version = `Version ${versionOfTag(release.tagName)}`;
  return release.publishedAt
    ? `${version}, released on ${dayIn(release.publishedAt)}`
    : version;
}

export const statusText = (release: ReleaseInfo | null) =>
  isPreStable(release)
    ? "It is pre-1.0: options and the host API can change between releases, so pin a version."
    : null;

export const releaseNotesLink = (release: ReleaseInfo | null) => ({
  href: release?.htmlUrl ?? `${GITHUB_RELEASES_URL}/latest`,
  label: "Release notes",
});

export const ALL_WAYS = {
  href: "/installation",
  label: "All ways to install",
} as const;
