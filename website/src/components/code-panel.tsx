"use client";

import { Card } from "@astryxdesign/core/Card";
import { CodeBlock } from "@astryxdesign/core/CodeBlock";
import { Divider } from "@astryxdesign/core/Divider";
import { Tab, TabList } from "@astryxdesign/core/TabList";
import { Text } from "@astryxdesign/core/Text";
import { VStack } from "@astryxdesign/core/VStack";
import { useId } from "react";
import type { CodeSample, OutputLine } from "@/lib/home";
import { pascal } from "@/lib/pascal-language";

/** What colours each language. The panel has no rules of its own for
 *  PowerShell, and a line of it reads well with the shell's. */
const LANGUAGES = {
  bash: "bash",
  powershell: "bash",
  ts: "ts",
  python: "python",
  pascal,
} as const;

/** What a run printed, in a code panel. */
export function PanelOutput({ lines }: { lines: readonly OutputLine[] }) {
  return (
    <VStack padding={4} aria-live="polite">
      {lines.map(({ text, tone }, index) => (
        <Text key={index} type="code" display="block" color={tone ?? "primary"}>
          {text}
        </Text>
      ))}
    </VStack>
  );
}

/** Code on a dark panel, with what it printed under it. With `tabs`, one of
 *  several samples. */
export function CodePanel({
  sample,
  tabs,
  isFirst = false,
  hasCopyButton = false,
}: {
  sample: CodeSample;
  tabs?: {
    label: string;
    samples: readonly CodeSample[];
    onChange: (id: string) => void;
  };
  /** Before the text beside it, in a section wide enough for both. */
  isFirst?: boolean;
  hasCopyButton?: boolean;
}) {
  const id = useId();
  return (
    <Card variant={isFirst ? "code-first" : "code"} padding={0} width="100%">
      {tabs && (
        <TabList
          role="tablist"
          aria-label={tabs.label}
          value={sample.id}
          onChange={tabs.onChange}
          size="lg"
          hasDivider
        >
          {tabs.samples.map((one) => (
            <Tab key={one.id} value={one.id} label={one.label} panelId={id} />
          ))}
        </TabList>
      )}
      <VStack
        id={id}
        role={tabs ? "tabpanel" : "group"}
        aria-label={sample.label}
      >
        <CodeBlock
          code={sample.code}
          language={LANGUAGES[sample.language]}
          container="section"
          width="100%"
          hasLanguageLabel={false}
          hasCopyButton={hasCopyButton}
        />
        {sample.output && (
          <>
            <Divider />
            <PanelOutput lines={sample.output} />
          </>
        )}
      </VStack>
    </Card>
  );
}
