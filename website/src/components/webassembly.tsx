import { Button } from "@astryxdesign/core/Button";
import { CodeBlock } from "@astryxdesign/core/CodeBlock";
import { Grid } from "@astryxdesign/core/Grid";
import { Heading } from "@astryxdesign/core/Heading";
import { HStack } from "@astryxdesign/core/HStack";
import { Section } from "@astryxdesign/core/Section";
import { Text } from "@astryxdesign/core/Text";
import { VStack } from "@astryxdesign/core/VStack";
import { ExampleStep } from "@/components/example-step";
import { InlineText } from "@/components/inline-text";
import {
  PageHead,
  PageSection,
  Prose,
  SectionHeading,
} from "@/components/page-section";
import {
  FirstRun,
  FrameworkTabs,
  HostTabs,
  NeedControls,
  type PageEngine,
  SessionTurns,
} from "@/components/webassembly-controls";
import type { ReleaseInfo } from "@/lib/github";
import { NPM_INSTALL } from "@/lib/install-commands";
import {
  AGENT_TEXT,
  AGENT_TITLE,
  CROSSING_TEXT,
  CROSSING_TITLE,
  DIFFERENCES,
  DIFFERENCES_TEXT,
  DIFFERENCES_TITLE,
  EXTEND_STEPS,
  EXTEND_TEXT,
  EXTEND_TITLE,
  HOSTS_TEXT,
  HOSTS_TITLE,
  type ModuleSizes,
  moduleText,
  NEEDS_TEXT,
  NEEDS_TITLE,
  npmVersionText,
  SESSION_TEXT,
  SESSION_TITLE,
  SIZE_TITLE,
  sizeFigures,
  sizeText,
  WASM_INTRO,
  WASM_TITLE,
} from "@/lib/webassembly";

const [first, second, third] = EXTEND_STEPS;

export function WebAssemblyPage({
  engine,
  sizes,
  release,
  npmVersion,
}: {
  engine: PageEngine | null;
  sizes: ModuleSizes | null;
  release: ReleaseInfo | null;
  npmVersion: string | null;
}) {
  return (
    <>
      <Section variant="page-hero">
        <VStack gap={6}>
          <Heading level={1} type="display-2" textWrap="balance">
            {WASM_TITLE}
          </Heading>
          <VStack maxWidth="30rem">
            <Prose>{WASM_INTRO}</Prose>
          </VStack>
          <VStack gap={2}>
            <CodeBlock
              code={NPM_INSTALL}
              language="bash"
              hasLanguageLabel={false}
              width="fit-content"
            />
            {npmVersion && (
              <Text color="secondary">{npmVersionText(npmVersion)}</Text>
            )}
            <Text color="secondary">
              <InlineText>{moduleText(release)}</InlineText>
            </Text>
          </VStack>
          <HStack>
            <Button
              variant="primary"
              size="lg"
              label="Add your functions"
              href="#functions"
            />
          </HStack>
        </VStack>
        <FirstRun engine={engine} />
      </Section>

      <PageSection>
        <VStack gap={8}>
          <PageHead
            title={
              <SectionHeading id="functions">{EXTEND_TITLE}</SectionHeading>
            }
            text={EXTEND_TEXT}
          />
          <Grid columns={{ minWidth: 340, max: 2 }} columnGap={10} rowGap={8}>
            <VStack gap={8}>
              <ExampleStep number={1} {...first} />
              <ExampleStep number={2} {...second} />
            </VStack>
            <VStack gap={8}>
              <ExampleStep number={3} {...third} />
              <VStack gap={3}>
                <Heading level={3}>{CROSSING_TITLE}</Heading>
                {CROSSING_TEXT.map((text) => (
                  <Prose key={text}>{text}</Prose>
                ))}
              </VStack>
            </VStack>
          </Grid>
        </VStack>
      </PageSection>

      <Section variant="page-split">
        <HostTabs release={release}>
          <SectionHeading id="hosts">{HOSTS_TITLE}</SectionHeading>
          <Prose>{HOSTS_TEXT}</Prose>
        </HostTabs>
      </Section>

      <Section variant="page-split">
        <NeedControls engine={engine}>
          <SectionHeading id="options">{NEEDS_TITLE}</SectionHeading>
          <Prose>{NEEDS_TEXT}</Prose>
        </NeedControls>
      </Section>

      {sizes && (
        <PageSection>
          <VStack gap={8}>
            <PageHead
              title={<SectionHeading id="size">{SIZE_TITLE}</SectionHeading>}
              text={sizeText(sizes)}
            />
            <Grid columns={{ minWidth: 220, max: 3 }} gap={8}>
              {sizeFigures(sizes).map(({ value, text }) => (
                <VStack key={value} gap={1}>
                  <Text type="figure" display="block">
                    {value}
                  </Text>
                  <Text color="secondary" display="block">
                    <InlineText>{text}</InlineText>
                  </Text>
                </VStack>
              ))}
            </Grid>
          </VStack>
        </PageSection>
      )}

      <Section variant="page-split">
        <FrameworkTabs>
          <SectionHeading id="agent">{AGENT_TITLE}</SectionHeading>
          {AGENT_TEXT.map((text) => (
            <Prose key={text}>{text}</Prose>
          ))}
        </FrameworkTabs>
      </Section>

      <Section variant="page-code-first">
        <SessionTurns>
          <SectionHeading id="session">{SESSION_TITLE}</SectionHeading>
          <Prose>{SESSION_TEXT}</Prose>
        </SessionTurns>
      </Section>

      <Section variant="page-split">
        <VStack gap={6}>
          <SectionHeading id="differences">{DIFFERENCES_TITLE}</SectionHeading>
          <Prose>{DIFFERENCES_TEXT}</Prose>
        </VStack>
        <VStack gap={6}>
          {DIFFERENCES.map(({ title, text }) => (
            <VStack key={title} gap={2} hAlign="start">
              <Heading level={3}>{title}</Heading>
              <Prose>{text}</Prose>
            </VStack>
          ))}
        </VStack>
      </Section>
    </>
  );
}
