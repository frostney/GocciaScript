"use client";

import { Card } from "@astryxdesign/core/Card";
import { CodeBlock } from "@astryxdesign/core/CodeBlock";
import { Divider } from "@astryxdesign/core/Divider";
import { Tab, TabList } from "@astryxdesign/core/TabList";
import { Text } from "@astryxdesign/core/Text";
import { VStack } from "@astryxdesign/core/VStack";
import { type ReactNode, useId } from "react";
import { command } from "@/lib/command-language";
import type { CodeSample, OutputLine } from "@/lib/home";
import { csharp, nim, pascal } from "@/lib/short-languages";

/** What colours each language. The panel has no rules of its own for
 *  PowerShell, and a line of it reads well with the shell's. */
const LANGUAGES = {
  bash: "bash",
  powershell: "bash",
  ts: "ts",
  javascript: "javascript",
  json: "json",
  text: "text",
  python: "python",
  pascal,
  c: "c",
  rust: "rust",
  csharp,
  nim,
  command,
} as const;
export type CodeLanguage = keyof typeof LANGUAGES;

/** What a run printed, in a code panel. The output of a run the visitor starts
 *  is `isLive`: a screen reader reads it out. */
export function PanelOutput({
  lines,
  isLive = false,
}: {
  lines: readonly OutputLine[];
  isLive?: boolean;
}) {
  return (
    <VStack padding={4} aria-live={isLive ? "polite" : undefined}>
      {lines.map(({ text, tone }, index) => (
        <Text key={index} type="code" display="block" color={tone ?? "primary"}>
          {/* An empty line has a height only with something in it. */}
          {text || "\n"}
        </Text>
      ))}
    </VStack>
  );
}

/** A dark panel for one of its `tabs`, or for one thing without them. The
 *  `footer` is the same for every tab. */
export function PanelFrame({
  tabs = [],
  tabsLabel,
  value,
  onChange,
  label,
  isFirst = false,
  footer,
  children,
}: {
  tabs?: readonly { id: string; label: string }[];
  tabsLabel?: string;
  value?: string;
  onChange?: (id: string) => void;
  /** What it shows, unless its children say so themselves. */
  label?: string;
  /** Before the text beside it, in a section wide enough for both. */
  isFirst?: boolean;
  footer?: ReactNode;
  children: ReactNode;
}) {
  const id = useId();
  const hasTabs = tabs.length > 1;
  return (
    <Card variant={isFirst ? "code-first" : "code"} padding={0} width="100%">
      {hasTabs && (
        <TabList
          role="tablist"
          aria-label={tabsLabel}
          value={value ?? tabs[0].id}
          onChange={(id) => onChange?.(id)}
          size="lg"
          hasDivider
        >
          {tabs.map((one) => (
            <Tab key={one.id} value={one.id} label={one.label} panelId={id} />
          ))}
        </TabList>
      )}
      <VStack
        id={id}
        role={hasTabs ? "tabpanel" : label && "group"}
        aria-label={label}
      >
        {children}
      </VStack>
      {footer}
    </Card>
  );
}

/** The code on a panel, with a `title` where the panel has several. */
export function PanelCode({
  title,
  code,
  language,
  hasCopyButton = false,
  maxHeight,
}: {
  title?: string;
  code: string;
  language: CodeLanguage;
  hasCopyButton?: boolean;
  /** Where the panel starts to scroll. */
  maxHeight?: string;
}) {
  return (
    <CodeBlock
      title={title}
      code={code}
      language={LANGUAGES[language]}
      container="section"
      width="100%"
      hasLanguageLabel={false}
      hasCopyButton={hasCopyButton}
      isWrapped={language === "command"}
      highlightMode={language === "command" ? "spans" : "auto"}
      maxHeight={maxHeight}
    />
  );
}

/** Code on a dark panel, with what it printed under it. With `tabs`, or among
 *  `others` that something else on the page chooses from, one of several
 *  samples: the page's HTML holds the others too, for a search engine or another
 *  program that reads it. */
export function CodePanel({
  sample,
  tabs,
  others = tabs?.samples ?? [sample],
  isFirst,
  hasCopyButton,
}: {
  sample: CodeSample;
  tabs?: {
    label: string;
    samples: readonly CodeSample[];
    onChange: (id: string) => void;
  };
  others?: readonly CodeSample[];
  isFirst?: boolean;
  hasCopyButton?: boolean;
}) {
  return (
    <PanelFrame
      tabs={tabs?.samples}
      tabsLabel={tabs?.label}
      value={sample.id}
      onChange={tabs?.onChange}
      label={tabs && sample.label}
      isFirst={isFirst}
    >
      {/* Tailwind's rule for `hidden` hides the others: Astryx's own loses to
          the display of a VStack. */}
      {others.map(({ id, label, code, language, output }) => (
        <VStack
          key={id}
          hidden={id !== sample.id}
          role={tabs ? undefined : "group"}
          aria-label={tabs ? undefined : label}
        >
          <PanelCode
            code={code}
            language={language}
            hasCopyButton={hasCopyButton}
          />
          {output && (
            <>
              <Divider />
              <PanelOutput lines={output} />
            </>
          )}
        </VStack>
      ))}
    </PanelFrame>
  );
}
