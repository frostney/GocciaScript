import { Grid } from "@astryxdesign/core/Grid";
import { Heading } from "@astryxdesign/core/Heading";
import { Text } from "@astryxdesign/core/Text";
import { VStack } from "@astryxdesign/core/VStack";
import { DocsMovedAnchors } from "@/components/docs-moved-anchors";
import { DocsSearchButton } from "@/components/docs-search-button";
import { InlineText } from "@/components/inline-text";
import { PageHead, PageSection, TextLink } from "@/components/page-section";
import { DOCS_DESCRIPTION, DOCS_TITLE, docsParts } from "@/lib/docs-source";

type Group = ReturnType<typeof docsParts>[number]["groups"][number];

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
          >
            <DocsSearchButton />
          </PageHead>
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
      {groups.map(({ id, title, text, links }) => (
        <VStack key={id} gap={4}>
          <VStack gap={1}>
            <Heading id={id} level={level}>
              {title}
            </Heading>
            <Text color="secondary">
              <InlineText>{text}</InlineText>
            </Text>
          </VStack>
          <DocsLinks links={links} />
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
          <Text color="secondary">
            <InlineText>{text}</InlineText>
          </Text>
        </VStack>
      ))}
    </VStack>
  );
}
