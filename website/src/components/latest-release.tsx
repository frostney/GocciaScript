import { HStack } from "@astryxdesign/core/HStack";
import { Text } from "@astryxdesign/core/Text";
import { VStack } from "@astryxdesign/core/VStack";
import type { ReactNode } from "react";
import { Prose, TextLink } from "@/components/page-section";
import type { ReleaseInfo } from "@/lib/github";
import { releaseNotesLink, releaseText, statusText } from "@/lib/release-text";

/** The latest release: its version, its day, what is new in it, and its notes.
 *  `children` are more links. */
export function LatestRelease({
  release,
  children,
}: {
  release: ReleaseInfo | null;
  children?: ReactNode;
}) {
  const notes = releaseNotesLink(release);
  const status = statusText(release);
  return (
    <VStack gap={3}>
      {release && (
        <Text display="block" weight="medium">
          {releaseText(release)}
        </Text>
      )}
      {release && release.highlights.length > 0 && (
        <VStack as="ul" gap={1} className="list-disc ps-5">
          {release.highlights.map((highlight) => (
            <li key={highlight}>
              <Text>{highlight}</Text>
            </li>
          ))}
        </VStack>
      )}
      {status && <Prose>{status}</Prose>}
      <HStack gap={6} wrap="wrap">
        <TextLink href={notes.href}>{notes.label}</TextLink>
        {children}
      </HStack>
    </VStack>
  );
}
