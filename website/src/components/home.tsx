import { Button } from "@astryxdesign/core/Button";
import { Grid } from "@astryxdesign/core/Grid";
import { Heading } from "@astryxdesign/core/Heading";
import { HStack } from "@astryxdesign/core/HStack";
import { Link } from "@astryxdesign/core/Link";
import { Section } from "@astryxdesign/core/Section";
import { Text } from "@astryxdesign/core/Text";
import { VStack } from "@astryxdesign/core/VStack";
import { CodePanel } from "@/components/code-panel";
import {
  HostTabs,
  InstallCommand,
  InstallMethods,
  MovedSections,
  ReachControls,
} from "@/components/home-controls";
import { PageSection, Prose, TextLink } from "@/components/page-section";
import type { ReleaseInfo } from "@/lib/github";
import {
  ALL_DOWNLOADS,
  CONTROLS_TITLE,
  EVIDENCE_TITLE,
  INSTALL_TITLE,
  installMethods,
  LANGUAGE,
  SANDBOX,
  versionText,
} from "@/lib/home";
import type { Figure } from "@/lib/home-figures";
import { HOME_INTRO } from "@/lib/positioning";

function SectionHeading({ children }: { children: string }) {
  return (
    <Heading level={2} type="display-3" textWrap="balance">
      {children}
    </Heading>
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
            A configurable Java<em>Script</em> engine to embed
          </Heading>
          <VStack maxWidth="26rem">
            <Prose>{HOME_INTRO}</Prose>
          </VStack>
          <HStack gap={6} wrap="wrap" vAlign="center">
            <Button
              variant="primary"
              size="lg"
              label="Embed it"
              href="/docs/embedding"
            />
            <TextLink href="/playground">Try it in the browser</TextLink>
          </HStack>
          <InstallCommand />
        </VStack>
        <HostTabs />
      </Section>

      <Section variant="page-code-first">
        <VStack gap={6}>
          <SectionHeading>{SANDBOX.title}</SectionHeading>
          <Prose>{SANDBOX.text}</Prose>
          <Prose>
            GocciaScript is the engine behind{" "}
            <TextLink href="https://shotcup.dev">
              Shotcup&apos;s hosted sandboxes
            </TextLink>
            .
          </Prose>
          <TextLink href="/sandbox">How the sandbox works</TextLink>
        </VStack>
        <CodePanel sample={SANDBOX.sample} isFirst />
      </Section>

      <Section variant="page-split" id="design-principles">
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

      <Section variant="page-split">
        <SectionHeading>{LANGUAGE.title}</SectionHeading>
        <VStack gap={6}>
          <Prose>
            {LANGUAGE.files} <Text type="code">var</Text>,{" "}
            <Text type="code">function</Text> declarations and{" "}
            <Text type="code">==</Text> are off by default, and you can turn
            each one on.
          </Prose>
          <TextLink href={LANGUAGE.link.href}>{LANGUAGE.link.label}</TextLink>
        </VStack>
      </Section>

      <Section variant="page-code-first">
        <InstallMethods
          methods={installMethods(release)}
          heading={<SectionHeading>{INSTALL_TITLE}</SectionHeading>}
        >
          <Prose>{versionText(release)}</Prose>
          <TextLink href={ALL_DOWNLOADS.href}>{ALL_DOWNLOADS.label}</TextLink>
        </InstallMethods>
      </Section>
    </>
  );
}
