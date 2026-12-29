import { HStack } from "@astryxdesign/core/HStack";
import { Text } from "@astryxdesign/core/Text";
import { VStack } from "@astryxdesign/core/VStack";
import type { ReactNode } from "react";
import { Prose, TextLink } from "@/components/page-section";
import type { ReleaseInfo } from "@/lib/github";
import {
  newsText,
  releaseNotesLink,
  releaseText,
  statusText,
} from "@/lib/release-text";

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
  const news = newsText(release);
  const status = statusText(release);
  return (
    <VStack gap={3}>
      {release && (
        <Text display="block" weight="medium">
          {releaseText(release)}
        </Text>
      )}
      {news && <Prose>{news}</Prose>}
      {status && <Prose>{status}</Prose>}
      <HStack gap={6} wrap="wrap">
        <TextLink href={notes.href}>{notes.label}</TextLink>
        {children}
      </HStack>
    </VStack>
  );
}
