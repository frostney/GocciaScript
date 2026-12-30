import { Divider } from "@astryxdesign/core/Divider";
import { Grid } from "@astryxdesign/core/Grid";
import { Heading } from "@astryxdesign/core/Heading";
import { Section } from "@astryxdesign/core/Section";
import { VStack } from "@astryxdesign/core/VStack";
import { Fragment } from "react";
import { PanelCode, PanelFrame, PanelOutput } from "@/components/code-panel";
import { ExampleFiles } from "@/components/example-files";
import {
  OptionText,
  PageSection,
  Prose,
  SectionHeading,
  TextLink,
} from "@/components/page-section";
import { outputText, type Run, type ShownExample } from "@/lib/example-folders";
import {
  EXAMPLE_PROGRAMS,
  EXAMPLES_INTRO,
  EXAMPLES_TITLE,
  INSTALL_LINK,
  SECOND_TERMINAL,
  SOURCE_LABEL,
} from "@/lib/examples-page";

/** A command to copy, and what it printed. */
function RunLines({ run }: { run: Run }) {
  return (
    <>
      <Divider />
      <PanelCode code={run.command} language="command" hasCopyButton />
      <PanelOutput
        lines={run.output.map((line) => ({ text: outputText(line) }))}
      />
      {run.meanwhile && (
        <>
          <Divider />
          <PanelOutput lines={[{ text: SECOND_TERMINAL, tone: "dimmed" }]} />
          {run.meanwhile.map((one) => (
            <RunLines key={one.command} run={one} />
          ))}
        </>
      )}
    </>
  );
}

function ExampleProgram({ example }: { example: ShownExample }) {
  const { id, title, text, files, get, runs, sourceUrl } = example;
  return (
    <Section variant="page-split">
      <VStack gap={6}>
        <SectionHeading id={id}>{title}</SectionHeading>
        <Prose>
          <OptionText>{text}</OptionText>
        </Prose>
        <PanelFrame label={`${title}: how to run it`}>
          <PanelCode code={get} language="command" hasCopyButton />
          {runs.map((run) => (
            <Fragment key={run.command}>
              <RunLines run={run} />
            </Fragment>
          ))}
        </PanelFrame>
        <TextLink href={sourceUrl}>{SOURCE_LABEL}</TextLink>
      </VStack>
      <ExampleFiles title={title} files={files} />
    </Section>
  );
}

export function Examples() {
  return (
    <>
      <PageSection isTop>
        <VStack gap={8}>
          <VStack gap={6}>
            <Heading level={1} type="display-2" textWrap="balance">
              {EXAMPLES_TITLE}
            </Heading>
            <VStack maxWidth="38rem">
              <Prose>{EXAMPLES_INTRO}</Prose>
            </VStack>
            <TextLink href={INSTALL_LINK.href}>{INSTALL_LINK.label}</TextLink>
          </VStack>
          <Grid columns={{ minWidth: 220, max: 3 }} gap={3}>
            {EXAMPLE_PROGRAMS.map(({ id, title }) => (
              <TextLink key={id} href={`#${id}`}>
                {title}
              </TextLink>
            ))}
          </Grid>
        </VStack>
      </PageSection>
      {EXAMPLE_PROGRAMS.map((example) => (
        <ExampleProgram key={example.id} example={example} />
      ))}
    </>
  );
}
