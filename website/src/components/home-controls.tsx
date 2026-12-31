"use client";

import { Divider } from "@astryxdesign/core/Divider";
import { Grid } from "@astryxdesign/core/Grid";
import { Heading } from "@astryxdesign/core/Heading";
import { HStack } from "@astryxdesign/core/HStack";
import { VStack } from "@astryxdesign/core/VStack";
import { useRouter } from "next/navigation";
import { type ReactNode, useEffect, useState } from "react";
import { ChoiceRows, ChoiceSwitch } from "@/components/choice-rows";
import {
  CodePanel,
  PanelCode,
  PanelFrame,
  PanelOutput,
} from "@/components/code-panel";
import { Prose, SectionHeading } from "@/components/page-section";
import { useVisitorOs } from "@/components/visitor-system";
import {
  CONTROLS,
  CONTROLS_TITLE,
  type CodeSample,
  type Control,
  choiceCommand,
  EXAMPLE,
  type ExampleStep,
  HOSTS,
  MOVED_SECTIONS,
  samplesOf,
} from "@/lib/home";
import { INSTALL_WAYS } from "@/lib/install-commands";
import { systemOf } from "@/lib/os";

const byId = <Item extends { id: string }>(
  items: readonly Item[],
  id: string,
) => items.find((item) => item.id === id) ?? items[0];

/** The engine on the command line and as WebAssembly. */
export function HostTabs() {
  const [id, setId] = useState(HOSTS[0].id);
  return (
    <CodePanel
      sample={byId(HOSTS, id)}
      tabs={{ label: "Host", samples: HOSTS, onChange: setId }}
    />
  );
}

/** One step of the example: what happens in it, its code in the chosen
 *  language, and what that printed. */
function Step({ step, language }: { step: ExampleStep; language: string }) {
  const samples = samplesOf(step);
  return (
    <VStack gap={3}>
      <Heading level={3}>
        {EXAMPLE.steps.indexOf(step) + 1}. {step.title}
      </Heading>
      <CodePanel sample={byId(samples, language)} others={samples} />
    </VStack>
  );
}

/** The program and the script that call each other, in the language the visitor
 *  chooses. `children` come after the last step. */
export function ProgramExample({ children }: { children: ReactNode }) {
  const [id, setId] = useState<string>(EXAMPLE.languages[0].id);
  const [first, second, third] = EXAMPLE.steps;
  return (
    <VStack gap={8}>
      <VStack gap={5}>
        <VStack gap={4}>
          <SectionHeading>{EXAMPLE.title}</SectionHeading>
          {/* The page's HTML has the others too, as it has their code. */}
          {EXAMPLE.languages.map((one) => (
            <VStack key={one.id} hidden={one.id !== id} maxWidth="38rem">
              <Prose>{one.text}</Prose>
            </VStack>
          ))}
        </VStack>
        <ChoiceSwitch
          label="Language of the program"
          options={EXAMPLE.languages}
          value={id}
          onChange={setId}
        />
      </VStack>
      <Grid columns={{ minWidth: 340, max: 2 }} columnGap={10} rowGap={8}>
        <VStack gap={8}>
          <Step step={first} language={id} />
          <Step step={second} language={id} />
        </VStack>
        <VStack gap={8}>
          <Step step={third} language={id} />
          <VStack gap={3}>{children}</VStack>
        </VStack>
      </Grid>
    </VStack>
  );
}

const WAYS = Object.values(INSTALL_WAYS);

/** The command that installs GocciaScript, first the one for the visitor's
 *  machine. */
export function QuickInstall() {
  const [chosen, setChosen] = useState<string | null>(null);
  const system = systemOf(useVisitorOs());
  return (
    <CodePanel
      sample={byId<CodeSample>(WAYS, chosen ?? system)}
      tabs={{ label: "Way to install", samples: WAYS, onChange: setChosen }}
      hasCopyButton
    />
  );
}

/** A control's script, the ways to run it, and what the chosen way prints. */
function SettingPanel({ control }: { control: Control }) {
  const [id, setId] = useState(control.choices[0].id);
  const choice = byId(control.choices, id);
  return (
    <PanelFrame label={`${control.label}: ${choice.label}`}>
      <PanelCode code={control.code} language="ts" />
      <Divider />
      <HStack padding={3}>
        <ChoiceSwitch
          label={control.label}
          options={control.choices}
          value={id}
          onChange={setId}
        />
      </HStack>
      {choice.file && (
        <>
          <Divider />
          <PanelCode
            code={`// ${choice.file.name}\n${choice.file.code}`}
            language="ts"
          />
        </>
      )}
      <Divider />
      <PanelOutput
        lines={[
          { text: `$ ${choiceCommand(control, choice)}`, tone: "dimmed" },
          choice.output,
        ]}
        isLive
      />
    </PanelFrame>
  );
}

/** What a host can set, one at a time, with a script that shows it. */
export function SettingControls({ children }: { children: ReactNode }) {
  const [id, setId] = useState(CONTROLS[0].id);
  const control = byId(CONTROLS, id);
  return (
    <>
      <VStack gap={6}>
        {children}
        <ChoiceRows
          label={CONTROLS_TITLE}
          rows={CONTROLS}
          value={id}
          onChange={setId}
        />
      </VStack>
      <VStack gap={5}>
        <SettingPanel key={id} control={control} />
        <Prose>{control.more}</Prose>
      </VStack>
    </>
  );
}

/** Sends a link to a part the home page once had to where it is now. */
export function MovedSections() {
  const router = useRouter();
  useEffect(() => {
    const follow = () => {
      const target = MOVED_SECTIONS.get(window.location.hash.slice(1));
      if (target) router.replace(target);
    };
    follow();
    window.addEventListener("hashchange", follow);
    return () => window.removeEventListener("hashchange", follow);
  }, [router]);
  return null;
}
