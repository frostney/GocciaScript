"use client";

import { Button } from "@astryxdesign/core/Button";
import { Card } from "@astryxdesign/core/Card";
import { CodeBlock } from "@astryxdesign/core/CodeBlock";
import { Divider } from "@astryxdesign/core/Divider";
import { HStack } from "@astryxdesign/core/HStack";
import { Tab, TabList } from "@astryxdesign/core/TabList";
import { Text } from "@astryxdesign/core/Text";
import { VStack } from "@astryxdesign/core/VStack";
import dynamic from "next/dynamic";
import { type ReactNode, useEffect, useId, useRef, useState } from "react";
import { ChoiceRows } from "@/components/choice-rows";
import { CodePanel, PanelOutput } from "@/components/code-panel";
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
  const id = useId();
  const { files, options, choice } = sample;
  const [name, setName] = useState(files[0].name);
  const [label, setLabel] = useState(options[0].label);
  const [edits, setEdits] = useState<Record<string, string>>({});
  const [isEditing, setIsEditing] = useState(false);
  const [run, setRun] = useState<Run>(NONE);
  const latestRun = useRef(0);

  const file = files.find((one) => one.name === name) ?? files[0];
  const option = options.find((one) => one.label === label) ?? options[0];
  const textOf = (one: { name: string; text: string }) =>
    edits[one.name] ?? one.text;
  const isEdited = files.some((one) => textOf(one) !== one.text);
  const isBusy = run.state === "loading" || run.state === "running";

  /** Forgets the last run: its code or its limit is no longer the one shown. */
  const forgetRun = () => {
    latestRun.current++;
    setRun(NONE);
  };
  useEffect(
    () => () => {
      latestRun.current++;
    },
    [],
  );

  const start = async () => {
    if (!engine) return;
    const ticket = ++latestRun.current;
    const show = (next: Run) => {
      if (ticket === latestRun.current) setRun(next);
    };
    show({ state: "loading" });
    try {
      const { runSandbox } = await import("@/lib/sandbox-engine");
      let startedAt = performance.now();
      const output = await runSandbox(
        engine,
        {
          kind: "sandbox",
          args: [files[0].name, ...option.args],
          files: Object.fromEntries(
            files.map((one) => [one.name, textOf(one)]),
          ),
          allowNet: [...(option.allowNet ?? [])],
        },
        () => {
          startedAt = performance.now();
          show({ state: "running" });
        },
      );
      show({ state: "ended", output, ms: performance.now() - startedAt });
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

  return (
    <Card variant="code" padding={0} width="100%">
      {files.length > 1 && (
        <TabList
          role="tablist"
          aria-label="File"
          value={file.name}
          onChange={setName}
          size="lg"
          hasDivider
        >
          {files.map((one) => (
            <Tab
              key={one.name}
              value={one.name}
              label={one.name}
              panelId={id}
            />
          ))}
        </TabList>
      )}
      <VStack
        id={id}
        role={files.length > 1 ? "tabpanel" : "group"}
        aria-label={file.name}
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
          <CodeBlock
            code={file.text.trimEnd()}
            language={file.language}
            container="section"
            width="100%"
            hasLanguageLabel={false}
            hasCopyButton={false}
          />
        )}
      </VStack>
      <Divider />
      {options.length > 1 && (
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
      )}
      {engine && (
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
      )}
      <PanelOutput
        lines={[
          { text: `$ ${commandLine(sample, option)}`, tone: "dimmed" },
          ...output(),
        ]}
      />
    </Card>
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
