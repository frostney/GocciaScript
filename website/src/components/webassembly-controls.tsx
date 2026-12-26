"use client";

import { Divider } from "@astryxdesign/core/Divider";
import { VStack } from "@astryxdesign/core/VStack";
import { Fragment, type ReactNode, useState } from "react";
import { ChoiceRows } from "@/components/choice-rows";
import { CodePanel, PanelCode, PanelFrame } from "@/components/code-panel";
import { CodeText, Prose, TextLink } from "@/components/page-section";
import { type PanelHost, RunPanel } from "@/components/run-panel";
import type { PackageEngine } from "@/lib/package-engine";
import {
  AGENT_LINK,
  AGENT_TITLE,
  FIRST_RUN,
  FRAMEWORKS,
  HOSTS,
  HOSTS_TITLE,
  NEEDS,
  NEEDS_LINK,
  NEEDS_TITLE,
  type PackageOption,
  packageCall,
  SESSION,
  SESSION_TITLE,
} from "@/lib/webassembly";

/** What a script on the page runs on, and what a visitor downloads for it. */
export type PageEngine = PackageEngine & { download?: string };

const engineCode = () => import("@/lib/package-engine");

/** The npm package, in this page. */
const packageHost = (engine: PageEngine | null): PanelHost<PackageOption> => ({
  call: packageCall,
  ...(engine && {
    code: engineCode,
    run: async (...args) => {
      const { runPackageSample } = await engineCode();
      return runPackageSample(engine, ...args);
    },
    download: engine.download,
  }),
});

export function FirstRun({ engine }: { engine: PageEngine | null }) {
  return <RunPanel sample={FIRST_RUN} host={packageHost(engine)} />;
}

/** What to write for each agent framework, file by file. */
export function FrameworkTabs({ children }: { children: ReactNode }) {
  const [id, setId] = useState(FRAMEWORKS[0].id);
  const framework = FRAMEWORKS.find((one) => one.id === id) ?? FRAMEWORKS[0];
  return (
    <>
      <VStack gap={6}>
        {children}
        {framework.text.map((text) => (
          <Prose key={text}>
            <CodeText>{text}</CodeText>
          </Prose>
        ))}
        <TextLink href={AGENT_LINK.href}>{AGENT_LINK.label}</TextLink>
      </VStack>
      <PanelFrame
        tabs={FRAMEWORKS}
        tabsLabel={AGENT_TITLE}
        value={framework.id}
        onChange={setId}
        label={framework.label}
      >
        {/* The page's HTML holds the others too, as in CodePanel. */}
        {FRAMEWORKS.map(({ id, steps }) => (
          <VStack key={id} hidden={id !== framework.id}>
            {steps.map((step, index) => (
              <Fragment key={step.title}>
                {index > 0 && <Divider />}
                <PanelCode {...step} hasCopyButton />
              </Fragment>
            ))}
          </VStack>
        ))}
      </PanelFrame>
    </>
  );
}

/** What an agent enters, and what it reads. */
export function SessionTurns({ children }: { children: ReactNode }) {
  const [id, setId] = useState(SESSION[0].id);
  return (
    <>
      <VStack gap={6}>
        {children}
        <ChoiceRows
          label={SESSION_TITLE}
          rows={SESSION}
          value={id}
          onChange={setId}
        />
      </VStack>
      <CodePanel
        sample={SESSION.find((one) => one.id === id) ?? SESSION[0]}
        isFirst
      />
    </>
  );
}

/** The same script in each host. */
export function HostTabs({
  download,
  children,
}: {
  download: { href: string; label: string };
  children: ReactNode;
}) {
  const [id, setId] = useState(HOSTS[0].id);
  const host = HOSTS.find((one) => one.id === id) ?? HOSTS[0];
  return (
    <>
      <VStack gap={6}>
        {children}
        <Prose>{host.versions}</Prose>
        <Prose>
          <CodeText>{host.text}</CodeText>
        </Prose>
        {host.usesModule && (
          <TextLink href={download.href}>{download.label}</TextLink>
        )}
      </VStack>
      <CodePanel
        sample={host}
        tabs={{ label: HOSTS_TITLE, samples: HOSTS, onChange: setId }}
        hasCopyButton
      />
    </>
  );
}

/** Each option of a run, with a script that shows it. */
export function NeedControls({
  engine,
  children,
}: {
  engine: PageEngine | null;
  children: ReactNode;
}) {
  const [id, setId] = useState(NEEDS[0].id);
  return (
    <>
      <VStack gap={6}>
        {children}
        <ChoiceRows
          label={NEEDS_TITLE}
          rows={NEEDS}
          value={id}
          onChange={setId}
        />
        <TextLink href={NEEDS_LINK.href}>{NEEDS_LINK.label}</TextLink>
      </VStack>
      <RunPanel
        key={id}
        sample={NEEDS.find((one) => one.id === id) ?? NEEDS[0]}
        host={packageHost(engine)}
      />
    </>
  );
}
