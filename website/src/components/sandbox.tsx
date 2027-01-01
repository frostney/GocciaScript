import { Button } from "@astryxdesign/core/Button";
import { Grid } from "@astryxdesign/core/Grid";
import { Heading } from "@astryxdesign/core/Heading";
import { HStack } from "@astryxdesign/core/HStack";
import { Section } from "@astryxdesign/core/Section";
import { Text } from "@astryxdesign/core/Text";
import { VStack } from "@astryxdesign/core/VStack";
import { InlineText } from "@/components/inline-text";
import {
  PageSection,
  Prose,
  SectionHeading,
  TextLink,
} from "@/components/page-section";
import {
  CommandPanel,
  LimitControls,
  ProgramTabs,
} from "@/components/sandbox-run";
import {
  ADD,
  ADD_TITLE,
  HOSTS_TEXT,
  HOSTS_TITLE,
  LIMITS_ALWAYS,
  LIMITS_TEXT,
  LIMITS_TITLE,
  ONE_CALL,
  SANDBOX_INTRO,
  SANDBOX_TITLE,
  TASK,
} from "@/lib/sandbox";
import type { SandboxEngine } from "@/lib/sandbox-engine";

export function Sandbox({ engine }: { engine: SandboxEngine | null }) {
  return (
    <>
      <Section variant="page-hero">
        <VStack gap={6}>
          <Heading id="overview" level={1} type="display-2" textWrap="balance">
            {SANDBOX_TITLE}
          </Heading>
          <VStack maxWidth="28rem">
            <Prose>{SANDBOX_INTRO}</Prose>
          </VStack>
          <HStack gap={6} wrap="wrap" vAlign="center">
            <Button
              variant="primary"
              size="lg"
              label="Install"
              href="/installation"
            />
            <TextLink href="#virtual-filesystem">Try the limits</TextLink>
          </HStack>
        </VStack>
        <CommandPanel sample={TASK} engine={engine} />
      </Section>

      <Section variant="page-split">
        <LimitControls engine={engine}>
          <SectionHeading id="virtual-filesystem">
            {LIMITS_TITLE}
          </SectionHeading>
          <Prose>{`${LIMITS_TEXT} ${LIMITS_ALWAYS}`}</Prose>
        </LimitControls>
      </Section>

      <Section variant="page-code-first">
        <VStack gap={6}>
          <SectionHeading id="integration">{HOSTS_TITLE}</SectionHeading>
          <Prose>{HOSTS_TEXT}</Prose>
        </VStack>
        <ProgramTabs />
      </Section>

      <Section variant="page-split">
        <VStack gap={6}>
          <SectionHeading id="tool-call-comparison">
            {ONE_CALL.title}
          </SectionHeading>
          <Prose>{ONE_CALL.text}</Prose>
        </VStack>
        <Grid columns={{ minWidth: 150, max: 3 }} gap={8}>
          {ONE_CALL.figures.map(({ value, text }) => (
            <VStack key={text} gap={1}>
              <Text type="figure" display="block">
                {value}
              </Text>
              <Text color="secondary" display="block">
                <InlineText>{text}</InlineText>
              </Text>
            </VStack>
          ))}
        </Grid>
      </Section>

      <PageSection>
        <VStack gap={8}>
          <SectionHeading id="what-to-add-yourself">{ADD_TITLE}</SectionHeading>
          <Grid columns={{ minWidth: 300, max: 3 }} columnGap={10} rowGap={8}>
            {ADD.map(({ title, text }) => (
              <VStack key={title} gap={2} hAlign="start">
                <Heading level={3}>{title}</Heading>
                <Prose>{text}</Prose>
              </VStack>
            ))}
          </Grid>
        </VStack>
      </PageSection>
    </>
  );
}
