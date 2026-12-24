import { Grid } from "@astryxdesign/core/Grid";
import { Heading } from "@astryxdesign/core/Heading";
import { Text } from "@astryxdesign/core/Text";
import { VStack } from "@astryxdesign/core/VStack";
import { DocsMovedAnchors } from "@/components/docs-moved-anchors";
import { PageHead, PageSection, TextLink } from "@/components/page-section";
import { DOCS_DESCRIPTION, DOCS_TITLE, docsParts } from "@/lib/docs-source";

type Group = ReturnType<typeof docsParts>[number]["groups"][number];

/** The groups in up to three columns about as long as each other, read from top
 *  to bottom, so that the order stays the same on a screen with fewer. */
export function docsColumns<T extends { links: unknown[] }>(
  groups: T[],
  count = 3,
): T[][] {
  // A heading takes about the room of two links.
  const length = (column: T[]) =>
    column.reduce((sum, { links }) => sum + links.length + 2, 0);
  if (count === 1 || groups.length <= 1) return [groups];
  const splits = groups
    .slice(1)
    .map((_, index) => [
      groups.slice(0, index + 1),
      ...docsColumns(groups.slice(index + 1), count - 1),
    ]);
  const tallest = (columns: T[][]) => Math.max(...columns.map(length));
  return splits.reduce((best, split) =>
    tallest(split) < tallest(best) ? split : best,
  );
}

/** `/docs`: every page of the docs in its group. */
export function DocsIndex() {
  const [use, work] = docsParts();
  return (
    <VStack>
      <DocsMovedAnchors />
      <PageSection isTop>
        <VStack gap={10}>
          <PageHead
            title={
              <Heading level={1} type="display-2">
                {DOCS_TITLE}
              </Heading>
            }
            text={DOCS_DESCRIPTION}
          />
          <DocsGroups groups={use.groups} level={2} />
        </VStack>
      </PageSection>
      <PageSection>
        <VStack gap={8}>
          <Heading level={2} type="display-3" textWrap="balance">
            {work.title}
          </Heading>
          <DocsGroups groups={work.groups} level={3} />
        </VStack>
      </PageSection>
    </VStack>
  );
}

function DocsGroups({ groups, level }: { groups: Group[]; level: 2 | 3 }) {
  return (
    <Grid columns={{ minWidth: 300, max: 3 }} columnGap={10} rowGap={10}>
      {docsColumns(groups).map((column) => (
        <VStack key={column[0].id} gap={10}>
          {column.map(({ id, title, text, links }) => (
            <VStack key={id} gap={4}>
              <VStack gap={1}>
                <Heading id={id} level={level}>
                  {title}
                </Heading>
                <Text color="secondary">{text}</Text>
              </VStack>
              <DocsLinks links={links} />
            </VStack>
          ))}
        </VStack>
      ))}
    </Grid>
  );
}

function DocsLinks({
  links,
}: {
  links: { href: string; title: string; text: string }[];
}) {
  return (
    <VStack gap={3}>
      {links.map(({ href, title, text }) => (
        <VStack key={href} gap={0.5} hAlign="start">
          <TextLink href={href}>{title}</TextLink>
          <Text color="secondary">{text}</Text>
        </VStack>
      ))}
    </VStack>
  );
}
