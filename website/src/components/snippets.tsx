import { Divider } from "@astryxdesign/core/Divider";
import { Grid } from "@astryxdesign/core/Grid";
import { Heading } from "@astryxdesign/core/Heading";
import { Section } from "@astryxdesign/core/Section";
import { VStack } from "@astryxdesign/core/VStack";
import { Fragment } from "react";
import { PanelCode, PanelFrame, PanelOutput } from "@/components/code-panel";
import {
  OptionText,
  PageSection,
  Prose,
  SectionHeading,
  TextLink,
} from "@/components/page-section";
import { SnippetFiles } from "@/components/snippet-files";
import { outputText, type Run, type ShownExample } from "@/lib/example-folders";
import {
  INSTALL_LINK,
  SECOND_TERMINAL,
  SNIPPETS,
  SNIPPETS_INTRO,
  SNIPPETS_TITLE,
  SOURCE_LABEL,
} from "@/lib/snippets";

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

function Snippet({ snippet }: { snippet: ShownExample }) {
  const { id, title, text, files, get, runs, sourceUrl } = snippet;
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
      <SnippetFiles title={title} files={files} />
    </Section>
  );
}

export function Snippets() {
  return (
    <>
      <PageSection isTop>
        <VStack gap={8}>
          <VStack gap={6}>
            <Heading level={1} type="display-2" textWrap="balance">
              {SNIPPETS_TITLE}
            </Heading>
            <VStack maxWidth="38rem">
              <Prose>{SNIPPETS_INTRO}</Prose>
            </VStack>
            <TextLink href={INSTALL_LINK.href}>{INSTALL_LINK.label}</TextLink>
          </VStack>
          <Grid columns={{ minWidth: 220, max: 3 }} gap={3}>
            {SNIPPETS.map(({ id, title }) => (
              <TextLink key={id} href={`#${id}`}>
                {title}
              </TextLink>
            ))}
          </Grid>
        </VStack>
      </PageSection>
      {SNIPPETS.map((snippet) => (
        <Snippet key={snippet.id} snippet={snippet} />
      ))}
    </>
  );
}
