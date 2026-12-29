import { HStack } from "@astryxdesign/core/HStack";
import { List, ListItem } from "@astryxdesign/core/List";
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
        <List listStyle="disc" density="compact">
          {release.highlights.map((highlight) => (
            <ListItem key={highlight} label={highlight} />
          ))}
        </List>
      )}
      {status && <Prose>{status}</Prose>}
      <HStack gap={6} wrap="wrap">
        <TextLink href={notes.href}>{notes.label}</TextLink>
        {children}
      </HStack>
    </VStack>
  );
}
