import { CodeBlock } from "@astryxdesign/core/CodeBlock";
import { Grid } from "@astryxdesign/core/Grid";
import { Heading } from "@astryxdesign/core/Heading";
import { HStack } from "@astryxdesign/core/HStack";
import { Section } from "@astryxdesign/core/Section";
import { Text } from "@astryxdesign/core/Text";
import { VStack } from "@astryxdesign/core/VStack";
import { CodePanel } from "@/components/code-panel";
import { InlineText } from "@/components/inline-text";
import {
  InstallWays,
  SystemChoice,
  SystemCommands,
} from "@/components/install-panels";
import { LatestRelease } from "@/components/latest-release";
import {
  PageHead,
  PageSection,
  Prose,
  SectionHeading,
  TextLink,
} from "@/components/page-section";
import type { ReleaseInfo } from "@/lib/github";
import { NPM_INSTALL } from "@/lib/install-commands";
import {
  DOWNLOADS,
  downloads,
  FIRST_RUN,
  INSTALLATION_INTRO,
  INSTALLATION_TITLE,
  installWays,
  PIN,
  SOURCE,
  WASM,
} from "@/lib/installation";

export function Install({ release }: { release: ReleaseInfo | null }) {
  const archives = downloads(release);
  return (
    <SystemChoice>
      <Section variant="page-hero">
        <InstallWays
          ways={installWays(release)}
          heading={
            <>
              <Heading id="quick" level={1} type="display-2" textWrap="balance">
                {INSTALLATION_TITLE}
              </Heading>
              <Prose>{INSTALLATION_INTRO}</Prose>
            </>
          }
        >
          <LatestRelease release={release} />
        </InstallWays>
      </Section>

      <Section variant="page-split">
        <VStack gap={6}>
          <SectionHeading id="first-run">{FIRST_RUN.title}</SectionHeading>
          <VStack gap={3}>
            {FIRST_RUN.programs.map(({ name, text }) => (
              <Prose key={name}>{`\`${name}\` ${text}`}</Prose>
            ))}
          </VStack>
          <Prose>{FIRST_RUN.more}</Prose>
        </VStack>
        <CodePanel sample={FIRST_RUN.sample} />
      </Section>

      <Section variant="page-code-first">
        <VStack gap={6}>
          <SectionHeading id="version">{PIN.title}</SectionHeading>
          <Prose>{PIN.text}</Prose>
        </VStack>
        <SystemCommands samples={PIN.samples(release)} isFirst />
      </Section>

      <PageSection>
        <VStack gap={8}>
          <PageHead
            title={
              <SectionHeading id="binaries">{DOWNLOADS.title}</SectionHeading>
            }
            text={DOWNLOADS.text}
          />
          {archives.length > 0 && (
            <Grid columns={{ minWidth: 220, max: 4 }} columnGap={10} rowGap={8}>
              {archives.map(({ system, text, builds }) => (
                <VStack key={system} gap={3} hAlign="start">
                  <Heading level={3}>{system}</Heading>
                  {builds.map(({ label, url, size }) => (
                    <HStack key={url} gap={2} vAlign="center">
                      <TextLink href={url}>{label}</TextLink>
                      <Text color="secondary">{size}</Text>
                    </HStack>
                  ))}
                  <Text color="secondary" display="block">
                    <InlineText>{text}</InlineText>
                  </Text>
                </VStack>
              ))}
            </Grid>
          )}
        </VStack>
      </PageSection>

      <Section variant="page-split">
        <VStack gap={6}>
          <SectionHeading id="webassembly">{WASM.title}</SectionHeading>
          <Prose>{WASM.text}</Prose>
          <Prose>{WASM.npm}</Prose>
          <CodeBlock
            code={NPM_INSTALL}
            language="bash"
            hasLanguageLabel={false}
            width="fit-content"
          />
        </VStack>
        <SystemCommands samples={WASM.samples(release)} />
      </Section>

      <Section variant="page-code-first">
        <VStack gap={6}>
          <SectionHeading id="from-source">{SOURCE.title}</SectionHeading>
          <Prose>{SOURCE.text}</Prose>
        </VStack>
        <SystemCommands samples={SOURCE.samples} isFirst />
      </Section>
    </SystemChoice>
  );
}
