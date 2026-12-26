"use client";

import { VStack } from "@astryxdesign/core/VStack";
import { type ReactNode, useState } from "react";
import { ChoiceRows } from "@/components/choice-rows";
import { CodePanel } from "@/components/code-panel";
import { TextLink } from "@/components/page-section";
import { type PanelHost, RunPanel } from "@/components/run-panel";
import { formatDownload } from "@/lib/format-memory";
import type { RunSample } from "@/lib/run-sample";
import {
  type CommandOption,
  commandLine,
  LIMITS,
  LIMITS_LINK,
  LIMITS_TITLE,
  PROGRAMS,
  sandboxRequest,
} from "@/lib/sandbox";
import type { SandboxEngine } from "@/lib/sandbox-engine";

const engineCode = () => import("@/lib/sandbox-engine");

/** GocciaRunner on the command line, whose sandbox mode the page runs. */
const commandHost = (
  engine: SandboxEngine | null,
): PanelHost<CommandOption> => ({
  call: (sample, option) => `$ ${commandLine(sample, option)}`,
  ...(engine && {
    code: engineCode,
    run: async (sample, option, textOf, signal, onStarted) => {
      const { runSandbox } = await engineCode();
      return runSandbox(
        engine,
        sandboxRequest(sample, option, textOf),
        signal,
        onStarted,
      );
    },
    download: engine.bytes ? formatDownload(engine.bytes) : undefined,
  }),
});

/** A script and the command that runs it. */
export function CommandPanel({
  sample,
  engine,
}: {
  sample: RunSample<CommandOption>;
  engine: SandboxEngine | null;
}) {
  return <RunPanel sample={sample} host={commandHost(engine)} />;
}

/** Each limit of a run, with a script that runs into it. */
export function LimitControls({
  engine,
  children,
}: {
  engine: SandboxEngine | null;
  children: ReactNode;
}) {
  const [id, setId] = useState(LIMITS[0].id);
  const limit = LIMITS.find((one) => one.id === id) ?? LIMITS[0];
  return (
    <>
      <VStack gap={6}>
        {children}
        <ChoiceRows
          label={LIMITS_TITLE}
          rows={LIMITS}
          value={id}
          onChange={setId}
        />
        <TextLink href={LIMITS_LINK.href}>{LIMITS_LINK.label}</TextLink>
      </VStack>
      <CommandPanel key={id} sample={limit} engine={engine} />
    </>
  );
}

/** The same run, started from a program. */
export function ProgramTabs() {
  const [id, setId] = useState(PROGRAMS[0].id);
  return (
    <CodePanel
      sample={PROGRAMS.find((one) => one.id === id) ?? PROGRAMS[0]}
      tabs={{ label: "Language", samples: PROGRAMS, onChange: setId }}
      isFirst
      hasCopyButton
    />
  );
}
