import { Button } from "@astryxdesign/core/Button";
import { CodeBlock } from "@astryxdesign/core/CodeBlock";
import { Grid } from "@astryxdesign/core/Grid";
import { Heading } from "@astryxdesign/core/Heading";
import { HStack } from "@astryxdesign/core/HStack";
import { Section } from "@astryxdesign/core/Section";
import { Text } from "@astryxdesign/core/Text";
import { VStack } from "@astryxdesign/core/VStack";
import {
  CodeText,
  PageHead,
  PageSection,
  Prose,
  TextLink,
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
  AGENT_TITLE,
  DIFFERENCES,
  DIFFERENCES_LINK,
  DIFFERENCES_TITLE,
  HOSTS_TITLE,
  type ModuleSizes,
  moduleDownload,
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

function SectionHeading({ id, children }: { id: string; children: string }) {
  return (
    <Heading id={id} level={2} type="display-3" textWrap="balance">
      {children}
    </Heading>
  );
}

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
  const download = moduleDownload(release);
  return (
    <>
      <Section variant="page-hero">
        <VStack gap={6}>
          <Heading level={1} type="display-2" textWrap="balance">
            {WASM_TITLE.before} <em>{WASM_TITLE.file}</em> {WASM_TITLE.after}
          </Heading>
          <VStack maxWidth="30rem">
            <Prose>{WASM_INTRO}</Prose>
          </VStack>
          <HStack gap={6} wrap="wrap" vAlign="center">
            <Button
              variant="primary"
              size="lg"
              label="Add it to your agent"
              href="#agent"
            />
            <TextLink href={download.href}>{download.label}</TextLink>
          </HStack>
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
          </VStack>
        </VStack>
        <FirstRun engine={engine} />
      </Section>

      <Section variant="page-split">
        <FrameworkTabs>
          <SectionHeading id="agent">{AGENT_TITLE}</SectionHeading>
        </FrameworkTabs>
      </Section>

      <Section variant="page-code-first">
        <SessionTurns>
          <SectionHeading id="session">{SESSION_TITLE}</SectionHeading>
          <Prose>{SESSION_TEXT}</Prose>
        </SessionTurns>
      </Section>

      <PageSection>
        <VStack gap={8}>
          <PageHead
            title={<SectionHeading id="size">{SIZE_TITLE}</SectionHeading>}
            text={sizes ? sizeText(sizes) : undefined}
          />
          <Grid columns={{ minWidth: 220, max: 4 }} gap={8}>
            {sizeFigures(sizes).map(({ value, text }) => (
              <VStack key={value} gap={1}>
                <Text type="figure" display="block">
                  {value}
                </Text>
                <Text color="secondary" display="block">
                  {text}
                </Text>
              </VStack>
            ))}
          </Grid>
        </VStack>
      </PageSection>

      <Section variant="page-split">
        <HostTabs download={download}>
          <SectionHeading id="hosts">{HOSTS_TITLE}</SectionHeading>
        </HostTabs>
      </Section>

      <Section variant="page-split">
        <NeedControls engine={engine}>
          <SectionHeading id="options">{NEEDS_TITLE}</SectionHeading>
          <Prose>{NEEDS_TEXT}</Prose>
        </NeedControls>
      </Section>

      <Section variant="page-split">
        <VStack gap={6}>
          <SectionHeading id="differences">{DIFFERENCES_TITLE}</SectionHeading>
          <TextLink href={DIFFERENCES_LINK.href}>
            {DIFFERENCES_LINK.label}
          </TextLink>
        </VStack>
        <VStack gap={6}>
          {DIFFERENCES.map(({ title, text, link }) => (
            <VStack key={title} gap={2} hAlign="start">
              <Heading level={3}>{title}</Heading>
              <Prose>
                <CodeText>{text}</CodeText>
              </Prose>
              {link && <TextLink href={link.href}>{link.label}</TextLink>}
            </VStack>
          ))}
        </VStack>
      </Section>
    </>
  );
}
