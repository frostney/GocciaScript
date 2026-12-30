"use client";

import { Button } from "@astryxdesign/core/Button";
import { Divider } from "@astryxdesign/core/Divider";
import { HStack } from "@astryxdesign/core/HStack";
import { Text } from "@astryxdesign/core/Text";
import { VStack } from "@astryxdesign/core/VStack";
import dynamic from "next/dynamic";
import { useEffect, useRef, useState } from "react";
import {
  type CodeLanguage,
  PanelCode,
  PanelFrame,
  PanelOutput,
} from "@/components/code-panel";
import { InlineText } from "@/components/inline-text";
import { useVisitorOs } from "@/components/visitor-system";
import { codeLoaded } from "@/lib/code-loaded";
import type { Served } from "@/lib/example-connections";
import type { Run, ShownExample } from "@/lib/example-folders";
import type { Files, Printed } from "@/lib/example-run";
import {
  commandOnWindows,
  FIRST_ON_MACHINE,
  outputText,
  runsInPage,
  SECOND_TERMINAL,
} from "@/lib/example-text";
import { ranInPage } from "@/lib/format-duration";
import type { OutputLine } from "@/lib/home";
import type { SandboxEngine } from "@/lib/sandbox-engine";

/** Loaded for a visitor who edits. */
const TextArea = dynamic(() =>
  import("@astryxdesign/core/TextArea").then((one) => one.TextArea),
);
/** Loaded for a visitor who runs an example. */
const windows = () => import("@/components/example-windows");
const SiteWindow = dynamic(() => windows().then((one) => one.SiteWindow));
const ProgramWindows = dynamic(() =>
  windows().then((one) => one.ProgramWindows),
);
const engineCode = () => import("@/lib/example-engine");

/** What colours a file; the others are plain text. */
const LANGUAGE_OF: Record<string, CodeLanguage> = {
  ts: "ts",
  tsx: "ts",
  js: "ts",
  mjs: "ts",
  rule: "ts",
  json: "json",
};

/** What the engine does for the visitor now. */
type Work =
  | { state: "none" | "queued" | "loading" | "running" }
  | { state: "language" }
  | { state: "downloading"; host: string; count: number }
  | { state: "ended"; ms: number }
  | { state: "failed"; reason: string };

/** What the last press of Run has brought. Without it, the page shows what is
 *  recorded. */
type Outcome = {
  /** By the number of the command. */
  printed: Record<number, Printed>;
  /** The files that all commands have left. */
  files?: Files;
  served?: Served;
  /** The last thing a program with a window has drawn. */
  drawing: string | null;
};
const NOTHING: Outcome = { printed: {}, drawing: null };

const drawingOf = ({ messages }: Printed): string | null => {
  const drawing = messages.findLast(
    (one): one is { html: string } =>
      typeof one === "object" && one !== null && "html" in one,
  );
  return drawing?.html ?? null;
};

/** The files of an example to read, change and run in the page, with what its
 *  commands print. It starts with what they printed for us, so the engine is
 *  downloaded only for a visitor who runs it. Without an `engine`, the panel
 *  shows that and says `why`. The page's HTML has every file. */
export function ExampleWorkbench({
  example,
  engine,
  bytes,
  why,
}: {
  example: ShownExample;
  engine: SandboxEngine | null;
  /** What a browser downloads for the first run. */
  bytes?: number;
  why?: string;
}) {
  const { title, files, runs, page = {} } = example;
  const isOnWindows = useVisitorOs() === "windows";
  const [shown, setShown] = useState(files[0].name);
  const [edits, setEdits] = useState<Files>({});
  /** The commands the visitor has changed, by their number. */
  const [commands, setCommands] = useState<Record<number, string>>({});
  const [isEditing, setIsEditing] = useState(false);
  const [work, setWork] = useState<Work>({ state: "none" });
  const [outcome, setOutcome] = useState<Outcome | null>(null);
  const latest = useRef<AbortController>(null);

  const textOf = ({ name, text }: { name: string; text: string }) =>
    edits[name] ?? text;
  const commandOf = ({ command }: Run, index: number) =>
    commands[index] ?? command;
  const isEdited =
    files.some((file) => textOf(file) !== file.text) ||
    runs.some((run, index) => commandOf(run, index) !== run.command);
  const isBusy = !["none", "ended", "failed"].includes(work.state);
  const file = files.find(({ name }) => name === shown) ?? files[0];

  /** Ends the last run: its code is no longer the one shown. */
  const forget = () => {
    latest.current?.abort();
    setWork({ state: "none" });
    setOutcome(null);
  };
  useEffect(() => () => latest.current?.abort(), []);

  const start = async () => {
    if (!engine) return;
    const edited = {
      ...example,
      files: files.map((one) => ({ name: one.name, text: textOf(one) })),
      runs: runs.map((run, index) => ({
        ...run,
        command: commandOf(run, index),
      })),
    };
    latest.current?.abort();
    const controller = new AbortController();
    const { signal } = controller;
    latest.current = controller;
    const show = (next: Work) => {
      if (!signal.aborted) setWork(next);
    };
    const change = (next: (now: Outcome) => Outcome) => {
      if (!signal.aborted) setOutcome((now) => next(now ?? NOTHING));
    };
    const fail = (error: unknown) => {
      const reason = error instanceof Error ? error.message : String(error);
      show({ state: "failed", reason });
      change((now) => ({ ...now, served: undefined }));
    };
    const keep = (index: number, printed: Printed) =>
      change((now) => ({
        ...now,
        printed: { ...now.printed, [index]: printed },
        drawing: drawingOf(printed) ?? now.drawing,
      }));

    show({ state: "loading" });
    setOutcome(NOTHING);
    let startedAt = 0;
    let count = 0;
    const hasEnded = () =>
      show({ state: "ended", ms: performance.now() - startedAt });
    try {
      const { executeOn, filesInPage, runCommands, serve } = await codeLoaded(
        engineCode(),
      );
      const all = await filesInPage(edited, signal);
      const execute = executeOn(engine, signal, {
        onStarted: () => {
          startedAt ||= performance.now();
          show({ state: "running" });
        },
        onTurn: (isMine) => show({ state: isMine ? "loading" : "queued" }),
        onWait: (file) => {
          if (!file) return show({ state: "running" });
          if (!file.url) return show({ state: "language" });
          count++;
          show({
            state: "downloading",
            host: new URL(file.url).host,
            count,
          });
        },
      });
      if (page.instead) {
        let isUp = false;
        const served = serve(
          edited,
          all,
          (request) => {
            startedAt = 0;
            return execute(request);
          },
          (printed) => {
            isUp = printed.exitCode === 0;
            keep(0, printed);
            hasEnded();
          },
          fail,
        );
        await served.replay.send();
        if (isUp) change((now) => ({ ...now, served }));
        return;
      }
      const left = await runCommands(edited, all, execute, keep);
      if (!left) return;
      change((now) => ({ ...now, files: left }));
      hasEnded();
    } catch (error) {
      fail(error);
    }
  };

  const linesOf = (run: Run, index: number): readonly OutputLine[] => {
    const printed = outcome?.printed[index];
    if (printed) return printed.lines;
    if (outcome)
      return isBusy
        ? []
        : [{ text: "This command did not run.", tone: "dimmed" }];
    if (isEdited)
      return [{ text: "Press Run to see what this command prints." }];
    return run.output.map((line) => ({ text: outputText(line) }));
  };

  const status = (): string => {
    switch (work.state) {
      case "queued":
        return "Waiting for another example to finish…";
      case "loading":
        return "Loading the engine…";
      case "language":
        return "Loading the data for languages and dates…";
      case "running":
        return "Running…";
      case "downloading":
        return `Downloading file ${work.count} from ${work.host}…`;
      case "ended":
        return ranInPage(work.ms);
      case "failed":
        return `It did not run: ${work.reason}.`;
      default:
        return runsInPage(runs, bytes);
    }
  };

  const runButton = (
    <Button variant="primary" label="Run" isLoading={isBusy} onClick={start} />
  );

  return (
    <PanelFrame
      tabs={files.map(({ name }) => ({ id: name, label: name }))}
      tabsLabel={`${title}: files`}
      value={shown}
      onChange={setShown}
      label={shown}
      footer={
        <>
          <Divider />
          <HStack padding={3} gap={3} wrap="wrap" vAlign="center">
            {engine && (
              <>
                {runButton}
                <Button
                  variant="secondary"
                  label={isEditing ? "Reset" : "Edit"}
                  onClick={() => {
                    if (isEditing) {
                      setEdits({});
                      setCommands({});
                      forget();
                    }
                    setIsEditing(!isEditing);
                  }}
                />
              </>
            )}
            {/* A server's runs are too many to read out. */}
            <Text
              color={work.state === "failed" ? "failed" : "dimmed"}
              aria-live={outcome?.served ? "off" : "polite"}
            >
              <InlineText>{engine ? status() : (why ?? "")}</InlineText>
            </Text>
          </HStack>
          {engine && page.note && (
            <VStack paddingInline={3} paddingBlockEnd={3}>
              <Text color="dimmed">
                <InlineText>{page.note}</InlineText>
              </Text>
            </VStack>
          )}
          {runs.map((run, index) => (
            <VStack key={run.command}>
              <Divider />
              {isEditing ? (
                <VStack padding={3}>
                  <TextArea
                    label={`Command ${index + 1}`}
                    isLabelHidden
                    value={commandOf(run, index)}
                    onChange={(command) => {
                      setCommands({ ...commands, [index]: command });
                      forget();
                    }}
                    onKeyDown={(event) => {
                      // Enter also ends what an input method composes.
                      if (
                        event.key !== "Enter" ||
                        event.nativeEvent.isComposing
                      )
                        return;
                      event.preventDefault();
                      start();
                    }}
                    rows={3}
                    hasSpellCheck={false}
                    hasAutoCorrect={false}
                    autoCapitalize="off"
                    width="100%"
                  />
                </VStack>
              ) : (
                <PanelCode
                  code={
                    isOnWindows ? commandOnWindows(run.command) : run.command
                  }
                  language="command"
                  hasCopyButton
                />
              )}
              <PanelOutput
                isLive={outcome !== null}
                lines={linesOf(run, index)}
              />
            </VStack>
          ))}
          {outcome?.served && (
            <ProgramWindows
              title={title}
              page={page}
              served={outcome.served}
              drawing={outcome.drawing}
            />
          )}
          {outcome?.files && page.shows && (
            <SiteWindow first={page.shows} files={outcome.files} />
          )}
        </>
      }
    >
      {isEditing && page.instead?.[file.name] && (
        <VStack padding={3}>
          <Text color="dimmed">
            <InlineText>
              {`In your browser, \`${page.instead[file.name]}\` runs in place of this file, so you can't change it here.`}
            </InlineText>
          </Text>
        </VStack>
      )}
      {isEditing && !page.instead?.[file.name] ? (
        <TextArea
          key={file.name}
          label={`Edit ${file.name}`}
          isLabelHidden
          value={textOf(file)}
          onChange={(text) => {
            setEdits({ ...edits, [file.name]: text });
            forget();
          }}
          rows={Math.min(
            EDITOR_ROWS,
            file.text.trimEnd().split("\n").length + 1,
          )}
          hasSpellCheck={false}
          hasAutoCorrect={false}
          autoCapitalize="off"
          hasAutoFocus
          width="100%"
        />
      ) : (
        files.map((one) => (
          <VStack key={one.name} hidden={one.name !== shown}>
            <PanelCode
              code={textOf(one).trimEnd()}
              language={LANGUAGE_OF[one.name.split(".").at(-1) ?? ""] ?? "text"}
              hasCopyButton
              maxHeight="30rem"
            />
          </VStack>
        ))
      )}
    </PanelFrame>
  );
}

/** About as high as the panel of a file to read. */
const EDITOR_ROWS = 22;

/** The commands for the visitor's own machine, in the words of its system. */
export function MachineCommands({ example }: { example: ShownExample }) {
  const { title, get, getOnWindows, runs } = example;
  const isOnWindows = useVisitorOs() === "windows";
  const others = runs.flatMap(({ meanwhile = [] }) => meanwhile);
  return (
    <PanelFrame label={`${title}: on your machine`}>
      <PanelOutput lines={[{ text: FIRST_ON_MACHINE, tone: "dimmed" }]} />
      <Divider />
      <PanelCode
        code={isOnWindows ? getOnWindows : get}
        language="command"
        hasCopyButton
      />
      {others.length > 0 && (
        <>
          <Divider />
          <PanelOutput lines={[{ text: SECOND_TERMINAL, tone: "dimmed" }]} />
          {others.map(({ command, output }) => (
            <VStack key={command}>
              <Divider />
              <PanelCode
                code={isOnWindows ? commandOnWindows(command) : command}
                language="command"
                hasCopyButton
              />
              <PanelOutput
                lines={output.map((line) => ({ text: outputText(line) }))}
              />
            </VStack>
          ))}
        </>
      )}
    </PanelFrame>
  );
}
