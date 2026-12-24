"use client";

import { Button } from "@astryxdesign/core/Button";
import { Divider } from "@astryxdesign/core/Divider";
import { HStack } from "@astryxdesign/core/HStack";
import { Text } from "@astryxdesign/core/Text";
import { VStack } from "@astryxdesign/core/VStack";
import dynamic from "next/dynamic";
import { type ReactNode, useEffect, useRef, useState } from "react";
import { ChoiceRows } from "@/components/choice-rows";
import {
  CodePanel,
  PanelCode,
  PanelFrame,
  PanelOutput,
} from "@/components/code-panel";
import { TextLink } from "@/components/page-section";
import { formatBytes } from "@/lib/format-memory";
import type { OutputLine } from "@/lib/home";
import {
  commandLine,
  LIMITS,
  LIMITS_LINK,
  LIMITS_TITLE,
  outputLines,
  PROGRAMS,
  type RunOutput,
  type RunSample,
  sandboxRequest,
} from "@/lib/sandbox";
import type { SandboxEngine } from "@/lib/sandbox-engine";

/** Loaded for a visitor who edits. */
const TextArea = dynamic(() =>
  import("@astryxdesign/core/TextArea").then((one) => one.TextArea),
);

/** What the panel shows of the last run asked for here. */
type Run =
  | { state: "none" }
  | { state: "loading" | "running" }
  | { state: "ended"; output: RunOutput; ms: number }
  | { state: "failed"; reason: string };

const NONE: Run = { state: "none" };

const engineCode = () => import("@/lib/sandbox-engine");
/** How long that code may take, a few kilobytes. */
const CODE_LIMIT_MS = 20_000;

/** Waits for that code. A browser that waits for a script cannot be told to
 *  ask for it again. */
async function loadEngineCode() {
  let timer: ReturnType<typeof setTimeout> | undefined;
  const late = new Promise<never>((_, reject) => {
    timer = setTimeout(reject, CODE_LIMIT_MS);
  });
  try {
    return await Promise.race([engineCode(), late]);
  } catch {
    throw new Error(
      "the code of this page did not load; reload the page to run the script",
    );
  } finally {
    clearTimeout(timer);
  }
}

/** A script to run, change and run again. It starts with what the script
 *  printed for us, so the engine is downloaded only for a visitor who runs it.
 *  Without an `engine`, there is nothing to run and the panel only shows. */
export function RunPanel({
  sample,
  engine,
}: {
  sample: RunSample;
  engine: SandboxEngine | null;
}) {
  const { files, options, choice } = sample;
  const [name, setName] = useState(files[0].name);
  const [label, setLabel] = useState(options[0].label);
  const [edits, setEdits] = useState<Record<string, string>>({});
  const [isEditing, setIsEditing] = useState(false);
  const [run, setRun] = useState<Run>(NONE);
  const latestRun = useRef<AbortController>(null);

  const file = files.find((one) => one.name === name) ?? files[0];
  const option = options.find((one) => one.label === label) ?? options[0];
  const textOf = (one: { name: string; text: string }) =>
    edits[one.name] ?? one.text;
  const isEdited = files.some((one) => textOf(one) !== one.text);
  const isBusy = run.state === "loading" || run.state === "running";

  /** Ends the last run: its code or its limit is no longer the one shown. */
  const forgetRun = () => {
    latestRun.current?.abort();
    setRun(NONE);
  };
  useEffect(() => () => latestRun.current?.abort(), []);
  // Before Run is pressed, so that Run waits only for the engine.
  useEffect(() => {
    if (engine) engineCode().catch(() => {});
  }, [engine]);

  const start = async () => {
    if (!engine) return;
    latestRun.current?.abort();
    const controller = new AbortController();
    latestRun.current = controller;
    const show = (next: Run) => {
      if (!controller.signal.aborted) setRun(next);
    };
    show({ state: "loading" });
    try {
      const { runSandbox } = await loadEngineCode();
      let startedAt = performance.now();
      const output = await runSandbox(
        engine,
        sandboxRequest(sample, option, textOf),
        controller.signal,
        () => {
          startedAt = performance.now();
          show({ state: "running" });
        },
      );
      show(
        output
          ? { state: "ended", output, ms: performance.now() - startedAt }
          : NONE,
      );
    } catch (error) {
      show({
        state: "failed",
        reason: error instanceof Error ? error.message : String(error),
      });
    }
  };

  const output = (): readonly OutputLine[] => {
    if (run.state === "failed")
      return [{ text: `Not run: ${run.reason}.`, tone: "failed" }];
    if (run.state === "ended") return outputLines(run.output);
    if (isBusy) return [];
    if (isEdited) return [{ text: "Press Run to see its output." }];
    return outputLines(option.output);
  };

  const status = () => {
    switch (run.state) {
      case "loading":
        return "Loading the engine…";
      case "running":
        return "Running…";
      case "ended":
        return `Ran in this page in ${
          run.ms < 1000
            ? `${Math.max(1, Math.round(run.ms))} ms`
            : `${(run.ms / 1000).toFixed(1)} s`
        }`;
      case "failed":
        return "";
      default:
        return engine?.bytes
          ? `Runs in this page, after a download of ${formatBytes(engine.bytes)}`
          : "Runs in this page";
    }
  };

  const choices = options.length > 1 && (
    <>
      <HStack padding={3} gap={3} wrap="wrap" vAlign="center">
        <Text color="dimmed">{choice}</Text>
        <HStack role="group" aria-label={choice} gap={1} wrap="wrap">
          {options.map((one) => (
            <Button
              key={one.label}
              size="sm"
              label={one.label}
              variant={one === option ? "choice-on" : "choice"}
              aria-pressed={one === option}
              onClick={() => {
                setLabel(one.label);
                forgetRun();
              }}
            />
          ))}
        </HStack>
      </HStack>
      <Divider />
    </>
  );
  const controls = engine && (
    <>
      <HStack padding={3} gap={3} wrap="wrap" vAlign="center">
        <Button
          variant="primary"
          label="Run"
          isLoading={isBusy}
          onClick={start}
        />
        <Button
          variant="secondary"
          label={isEditing ? "Reset" : "Edit"}
          onClick={() => {
            if (isEditing) {
              setEdits({});
              forgetRun();
            }
            setIsEditing(!isEditing);
          }}
        />
        <Text color="dimmed">{status()}</Text>
      </HStack>
      <Divider />
    </>
  );

  return (
    <PanelFrame
      tabs={files.map(({ name }) => ({ id: name, label: name }))}
      tabsLabel="File"
      value={file.name}
      onChange={setName}
      label={file.name}
      footer={
        <>
          <Divider />
          {choices}
          {controls}
          <PanelOutput
            isLive
            lines={[
              { text: `$ ${commandLine(sample, option)}`, tone: "dimmed" },
              ...output(),
            ]}
          />
        </>
      }
    >
      {isEditing ? (
        <TextArea
          label={`Edit ${file.name}`}
          isLabelHidden
          value={textOf(file)}
          onChange={(text) => {
            setEdits({ ...edits, [file.name]: text });
            forgetRun();
          }}
          rows={file.text.trimEnd().split("\n").length + 1}
          hasSpellCheck={false}
          hasAutoCorrect={false}
          autoCapitalize="off"
          hasAutoFocus
          width="100%"
        />
      ) : (
        <PanelCode code={file.text.trimEnd()} language={file.language} />
      )}
    </PanelFrame>
  );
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
      <RunPanel key={id} sample={limit} engine={engine} />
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
