"use client";

import { Button } from "@astryxdesign/core/Button";
import { Divider } from "@astryxdesign/core/Divider";
import { HStack } from "@astryxdesign/core/HStack";
import { Text } from "@astryxdesign/core/Text";
import dynamic from "next/dynamic";
import { useEffect, useRef, useState } from "react";
import { PanelCode, PanelFrame, PanelOutput } from "@/components/code-panel";
import type { OutputLine } from "@/lib/home";
import {
  outputLines,
  type RunOption,
  type RunOutput,
  type RunSample,
  type SandboxFile,
} from "@/lib/run-sample";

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

/** How long the code that runs a panel's scripts may take, a few kilobytes. */
const CODE_LIMIT_MS = 20_000;

/** Waits for that code. A browser that waits for a script cannot be told to
 *  ask for it again. */
async function codeLoaded(code: () => Promise<unknown>) {
  let timer: ReturnType<typeof setTimeout> | undefined;
  const late = new Promise((_, reject) => {
    timer = setTimeout(reject, CODE_LIMIT_MS);
  });
  try {
    await Promise.race([code(), late]);
  } catch {
    throw new Error(
      "the code of this page did not load; reload the page to run the script",
    );
  } finally {
    clearTimeout(timer);
  }
}

/** What runs a panel's scripts, and how the page writes that down. */
export type PanelHost<Option extends RunOption> = {
  /** The call or command the page shows above the output. */
  call: (sample: RunSample<Option>, option: Option) => string;
  /** Loads the code that `run` needs. The panel asks for it as soon as it is
   *  there, so that Run waits only for the engine. */
  code?: () => Promise<unknown>;
  /** Runs the sample's first file, with each file's text as the panel has it.
   *  `onStarted` is called when the engine is loaded. A run that `signal` ends
   *  has no output. Without it there is no engine, and the panel only shows. */
  run?: (
    sample: RunSample<Option>,
    option: Option,
    textOf: (file: SandboxFile) => string,
    signal: AbortSignal,
    onStarted: () => void,
  ) => Promise<RunOutput | null>;
  /** What the first run downloads, such as "2.5 MB". */
  download?: string;
};

/** A script to run, change and run again. It starts with what the script
 *  printed for us, so the engine is downloaded only for a visitor who runs it. */
export function RunPanel<Option extends RunOption>({
  sample,
  host,
}: {
  sample: RunSample<Option>;
  host: PanelHost<Option>;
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
  const { code } = host;
  useEffect(() => {
    code?.().catch(() => {});
  }, [code]);

  const start = async () => {
    if (!host.run) return;
    latestRun.current?.abort();
    const controller = new AbortController();
    latestRun.current = controller;
    const show = (next: Run) => {
      if (!controller.signal.aborted) setRun(next);
    };
    show({ state: "loading" });
    try {
      if (code) await codeLoaded(code);
      if (controller.signal.aborted) return;
      let startedAt = performance.now();
      const output = await host.run(
        sample,
        option,
        textOf,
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
        return host.download
          ? `Runs in this page, after a download of ${host.download}`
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
  const controls = host.run && (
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
        <Text color="dimmed" role="status">
          {status()}
        </Text>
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
              { text: host.call(sample, option), tone: "dimmed" },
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
