import { Button } from "@astryxdesign/core/Button";
import { Grid } from "@astryxdesign/core/Grid";
import { Heading } from "@astryxdesign/core/Heading";
import { HStack } from "@astryxdesign/core/HStack";
import { Link } from "@astryxdesign/core/Link";
import { Section } from "@astryxdesign/core/Section";
import { Text } from "@astryxdesign/core/Text";
import { VStack } from "@astryxdesign/core/VStack";
import type { ReactNode } from "react";
import { CodePanel } from "@/components/code-panel";
import {
  HostTabs,
  MovedSections,
  QuickInstall,
  ReachControls,
} from "@/components/home-controls";
import { LatestRelease } from "@/components/latest-release";
import {
  PageHead,
  PageSection,
  Prose,
  SectionHeading,
  TextLink,
} from "@/components/page-section";
import type { ReleaseInfo } from "@/lib/github";
import {
  CONTROLS_TITLE,
  EMBED,
  EVIDENCE_TITLE,
  EXAMPLE,
  INSTALLS,
  LANGUAGE,
  TRY,
} from "@/lib/home";
import type { Figure } from "@/lib/home-figures";
import { HOME_INTRO, HOME_TITLE_PARTS } from "@/lib/positioning";
import { ALL_WAYS } from "@/lib/release-text";

/** One step of the example: what happens in it, and what there is to see. */
function Step({
  number,
  text,
  children,
}: {
  number: number;
  text: string;
  children: ReactNode;
}) {
  return (
    <VStack gap={3}>
      <Heading level={3}>
        {number}. {text}
      </Heading>
      {children}
    </VStack>
  );
}

function EvidenceFigure({ value, text, link, hasPassed }: Figure) {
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
        {text}
      </Text>
      <Text display="block">
        <Link href={link.href} color="primary" hasUnderline>
          {link.label}
        </Link>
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
          <LatestRelease release={release}>
            <TextLink href={ALL_WAYS.href}>{ALL_WAYS.label}</TextLink>
          </LatestRelease>
        </VStack>
      </Section>

      <PageSection>
        <VStack gap={8}>
          <PageHead
            title={<SectionHeading>{EXAMPLE.title}</SectionHeading>}
            text={EXAMPLE.text}
          />
          <Grid columns={{ minWidth: 340, max: 2 }} columnGap={10} rowGap={6}>
            <VStack gap={6}>
              <Step number={1} text={EXAMPLE.file.step}>
                <CodePanel sample={EXAMPLE.file.sample} />
              </Step>
              <Step number={2} text={EXAMPLE.script.step}>
                <CodePanel sample={EXAMPLE.script.sample} />
              </Step>
            </VStack>
            <VStack gap={6}>
              <Step number={3} text={EXAMPLE.run.step}>
                <HostTabs />
              </Step>
              <Prose>{EXAMPLE.run.result}</Prose>
              <Prose>
                {EXAMPLE.usedBy}{" "}
                <TextLink href={EXAMPLE.user.href}>
                  {EXAMPLE.user.label}
                </TextLink>
                .
              </Prose>
              <TextLink href={EXAMPLE.link.href}>{EXAMPLE.link.label}</TextLink>
            </VStack>
          </Grid>
        </VStack>
      </PageSection>

      <Section variant="page-split">
        <ReachControls>
          <SectionHeading>{CONTROLS_TITLE}</SectionHeading>
        </ReachControls>
      </Section>

      <PageSection>
        <VStack gap={8} id="evidence">
          <SectionHeading>{EVIDENCE_TITLE}</SectionHeading>
          <Grid columns={{ minWidth: 320, max: 2 }} gap={8}>
            {[figures.slice(0, 2), figures.slice(2)].map((pair) => (
              <Grid key={pair[0].value} columns={2} gap={8}>
                {pair.map((figure) => (
                  <EvidenceFigure key={figure.link.label} {...figure} />
                ))}
              </Grid>
            ))}
          </Grid>
        </VStack>
      </PageSection>

      <Section variant="page-split" id="design-principles">
        <SectionHeading>{LANGUAGE.title}</SectionHeading>
        <VStack gap={6}>
          <Prose>
            {LANGUAGE.text.split("`").map((part, index) =>
              index % 2 === 0 ? (
                part
              ) : (
                <Text key={part} type="code">
                  {part}
                </Text>
              ),
            )}
          </Prose>
          <TextLink href={LANGUAGE.link.href}>{LANGUAGE.link.label}</TextLink>
        </VStack>
      </Section>
    </>
  );
}
