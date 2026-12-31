import { Button } from "@astryxdesign/core/Button";
import { Grid } from "@astryxdesign/core/Grid";
import { Heading } from "@astryxdesign/core/Heading";
import { HStack } from "@astryxdesign/core/HStack";
import { Section } from "@astryxdesign/core/Section";
import { Text } from "@astryxdesign/core/Text";
import { VStack } from "@astryxdesign/core/VStack";
import { CodePanel } from "@/components/code-panel";
import {
  HostTabs,
  MovedSections,
  QuickInstall,
  SettingControls,
} from "@/components/home-controls";
import { InlineText } from "@/components/inline-text";
import { LatestRelease } from "@/components/latest-release";
import {
  PageHead,
  PageSection,
  Prose,
  SectionHeading,
  TextLink,
} from "@/components/page-section";
import { UseCard } from "@/components/use-card";
import type { ReleaseInfo } from "@/lib/github";
import {
  CONTROLS_TEXT,
  CONTROLS_TITLE,
  type CodeSample,
  EMBED,
  EVIDENCE_TITLE,
  EXAMPLE,
  INSTALLS,
  OTHER_WAYS_TEXT,
  OTHER_WAYS_TITLE,
  TRY,
  USE_GROUPS,
  USES_TEXT,
  USES_TITLE,
} from "@/lib/home";
import type { Figure } from "@/lib/home-figures";
import { HOME_INTRO, HOME_TITLE_PARTS } from "@/lib/positioning";
import { OTHER_INSTALLS } from "@/lib/release-text";

const [first, second, third] = EXAMPLE.steps;

/** One step of the example: what happens in it, its code, and what that
 *  printed. */
function Step({
  number,
  step,
  sample,
}: {
  number: number;
  step: string;
  sample: CodeSample;
}) {
  return (
    <VStack gap={3}>
      <Heading level={3}>
        {number}. {step}
      </Heading>
      <CodePanel sample={sample} />
    </VStack>
  );
}

function EvidenceFigure({ value, text, hasPassed }: Figure) {
  return (
    <VStack gap={1}>
      <Text
        type="figure"
        display="block"
        color={hasPassed ? "passed" : "primary"}
      >
        {value}
      </Text>
      <Text color="secondary" display="block">
        <InlineText>{text}</InlineText>
      </Text>
    </VStack>
  );
}

export function Home({
  release,
  figures,
}: {
  release: ReleaseInfo | null;
  figures: readonly Figure[];
}) {
  return (
    <>
      <MovedSections />
      <Section variant="page-hero">
        <VStack gap={6}>
          <Heading level={1} type="display-1" textWrap="balance">
            {HOME_TITLE_PARTS.before} Java<em>Script</em>{" "}
            {HOME_TITLE_PARTS.after}
          </Heading>
          <VStack maxWidth="26rem">
            <Prose>{HOME_INTRO}</Prose>
          </VStack>
          <HStack gap={6} wrap="wrap" vAlign="center">
            <Button variant="primary" size="lg" {...EMBED} />
            <TextLink href={TRY.href}>{TRY.label}</TextLink>
          </HStack>
        </VStack>
        <VStack gap={5} id="install">
          <QuickInstall />
          <Prose>{INSTALLS}</Prose>
          <LatestRelease release={release} more={OTHER_INSTALLS} />
        </VStack>
      </Section>

      <PageSection>
        <VStack gap={8}>
          <PageHead
            title={<SectionHeading>{EXAMPLE.title}</SectionHeading>}
            text={EXAMPLE.text}
          />
          <Grid columns={{ minWidth: 340, max: 2 }} columnGap={10} rowGap={8}>
            <VStack gap={8}>
              <Step number={1} {...first} />
              <Step number={2} {...second} />
            </VStack>
            <VStack gap={8}>
              <Step number={3} {...third} />
              <VStack gap={3}>
                <Heading level={3}>{OTHER_WAYS_TITLE}</Heading>
                <Prose>{OTHER_WAYS_TEXT}</Prose>
                <HostTabs />
              </VStack>
            </VStack>
          </Grid>
        </VStack>
      </PageSection>

      <Section variant="page-split" id="design-principles">
        <SettingControls>
          <SectionHeading>{CONTROLS_TITLE}</SectionHeading>
          <Prose>{CONTROLS_TEXT}</Prose>
        </SettingControls>
      </Section>

      <PageSection>
        <VStack gap={8}>
          <PageHead
            title={<SectionHeading>{USES_TITLE}</SectionHeading>}
            text={USES_TEXT}
          />
          <VStack gap={10}>
            {USE_GROUPS.map(({ id, title, text, uses }) => (
              <VStack key={id} gap={5}>
                <VStack gap={1}>
                  <Heading level={3} type="group">
                    {title}
                  </Heading>
                  <Prose>{text}</Prose>
                </VStack>
                <Grid
                  columns={{ minWidth: 300, max: uses.length === 3 ? 3 : 2 }}
                  columnGap={8}
                  rowGap={8}
                >
                  {uses.map((use) => (
                    <UseCard key={use.id} {...use} />
                  ))}
                </Grid>
              </VStack>
            ))}
          </VStack>
        </VStack>
      </PageSection>

      <PageSection>
        <VStack gap={8} id="evidence">
          <SectionHeading>{EVIDENCE_TITLE}</SectionHeading>
          <Grid columns={{ minWidth: 320, max: 2 }} gap={8}>
            {[figures.slice(0, 2), figures.slice(2)].map((pair) => (
              <Grid key={pair[0].value} columns={2} gap={8}>
                {pair.map((figure) => (
                  <EvidenceFigure key={figure.value} {...figure} />
                ))}
              </Grid>
            ))}
          </Grid>
        </VStack>
      </PageSection>
    </>
  );
}
