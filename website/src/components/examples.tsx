import { Grid } from "@astryxdesign/core/Grid";
import { Heading } from "@astryxdesign/core/Heading";
import { Section } from "@astryxdesign/core/Section";
import { VStack } from "@astryxdesign/core/VStack";
import {
  ExampleWorkbench,
  MachineCommands,
} from "@/components/example-workbench";
import {
  OptionText,
  PageSection,
  Prose,
  SectionHeading,
  TextLink,
} from "@/components/page-section";
import type { ShownExample } from "@/lib/example-folders";
import {
  EXAMPLE_PROGRAMS,
  EXAMPLES_INTRO,
  EXAMPLES_TITLE,
  INSTALL_LINK,
  SOURCE_LABEL,
  whyOnlyShown,
} from "@/lib/examples-page";
import type { SandboxEngine } from "@/lib/sandbox-engine";

/** What a browser downloads for the first run of an example. */
function downloadOf(
  { runs }: ShownExample,
  { bytes = 0, testBytes = 0 }: SandboxEngine,
): number {
  const has = (program: string) =>
    runs.some(({ command }) => command.startsWith(`${program} `));
  return (
    (has("GocciaRunner") ? bytes : 0) +
    (has("GocciaTestRunner") ? testBytes : 0)
  );
}

function ExampleProgram({
  example,
  engine,
}: {
  example: ShownExample;
  engine: SandboxEngine | null;
}) {
  const { id, title, text, sourceUrl } = example;
  const why = engine ? whyOnlyShown(example, engine.version) : undefined;
  return (
    <Section variant="page-split">
      <VStack gap={6}>
        <SectionHeading id={id}>{title}</SectionHeading>
        <Prose>
          <OptionText>{text}</OptionText>
        </Prose>
        <MachineCommands example={example} />
        <TextLink href={sourceUrl}>{SOURCE_LABEL}</TextLink>
      </VStack>
      <ExampleWorkbench
        example={example}
        engine={why ? null : engine}
        bytes={engine ? downloadOf(example, engine) : undefined}
        why={why}
      />
    </Section>
  );
}

export function Examples({ engine }: { engine: SandboxEngine | null }) {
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
        <ExampleProgram key={example.id} example={example} engine={engine} />
      ))}
    </>
  );
}
