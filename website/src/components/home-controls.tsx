"use client";

import { Divider } from "@astryxdesign/core/Divider";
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
import { TextLink } from "@/components/page-section";
import { useVisitorOs } from "@/components/visitor-system";
import {
  CONTROLS,
  CONTROLS_TITLE,
  type CodeSample,
  type Control,
  choiceCommand,
  HOSTS,
  MOVED_SECTIONS,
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
        <HStack gap={5} wrap="wrap">
          {control.links.map(({ href, label }) => (
            <TextLink key={href} href={href}>
              {label}
            </TextLink>
          ))}
        </HStack>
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
