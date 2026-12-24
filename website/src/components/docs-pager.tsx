import { Grid } from "@astryxdesign/core/Grid";
import { Text } from "@astryxdesign/core/Text";
import { VStack } from "@astryxdesign/core/VStack";
import { TextLink } from "@/components/page-section";
import {
  type DocsPage,
  docsNeighbours,
  docsPageTitle,
} from "@/lib/docs-source";

/** The pages before and after this one. */
export function DocsPager({ page }: { page: DocsPage }) {
  const { previous, next } = docsNeighbours(page);
  return (
    <VStack as="nav" aria-label="Previous and next page">
      <Grid columns={2} gap={6}>
        <VStack gap={1} hAlign="start">
          {previous && (
            <>
              <Text color="secondary">Previous</Text>
              <TextLink href={previous.url}>{docsPageTitle(previous)}</TextLink>
            </>
          )}
        </VStack>
        <VStack gap={1} hAlign="end">
          {next && (
            <>
              <Text color="secondary">Next</Text>
              <TextLink href={next.url}>{docsPageTitle(next)}</TextLink>
            </>
          )}
        </VStack>
      </Grid>
    </VStack>
  );
}
