import { Text } from "@astryxdesign/core/Text";
import { VStack } from "@astryxdesign/core/VStack";
import { Prose } from "@/components/page-section";
import type { ReleaseInfo } from "@/lib/github";
import {
  newsText,
  notesText,
  releaseText,
  statusText,
} from "@/lib/release-text";

/** The latest release: its version, its day, what is new in it, and its notes.
 *  `more` is what the page adds to it. */
export function LatestRelease({
  release,
  more,
}: {
  release: ReleaseInfo | null;
  more?: string;
}) {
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
      <Prose>{[notesText(release), more].filter(Boolean).join(" ")}</Prose>
    </VStack>
  );
}
