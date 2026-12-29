"use client";

import { VStack } from "@astryxdesign/core/VStack";
import { useState } from "react";
import {
  type CodeLanguage,
  PanelCode,
  PanelFrame,
} from "@/components/code-panel";
import type { SourceFile } from "@/lib/example-folders";

/** What colours a file; the others are plain text. */
const LANGUAGE_OF: Record<string, CodeLanguage> = {
  ts: "ts",
  tsx: "ts",
  js: "ts",
  mjs: "ts",
  rule: "ts",
  json: "json",
};

/** The files of an example, one at a time. The page's HTML has them all. */
export function SnippetFiles({
  title,
  files,
}: {
  title: string;
  files: readonly SourceFile[];
}) {
  const [shown, setShown] = useState(files[0].name);
  return (
    <PanelFrame
      tabs={files.map(({ name }) => ({ id: name, label: name }))}
      tabsLabel={`${title}: files`}
      value={shown}
      onChange={setShown}
      label={shown}
    >
      {files.map(({ name, text }) => (
        <VStack key={name} hidden={name !== shown}>
          <PanelCode
            code={text.trimEnd()}
            language={LANGUAGE_OF[name.split(".").at(-1) ?? ""] ?? "text"}
            hasCopyButton
            maxHeight="38rem"
          />
        </VStack>
      ))}
    </PanelFrame>
  );
}
