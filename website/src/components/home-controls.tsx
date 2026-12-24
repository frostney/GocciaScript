"use client";

import { CodeBlock } from "@astryxdesign/core/CodeBlock";
import { HStack } from "@astryxdesign/core/HStack";
import { SelectableCard } from "@astryxdesign/core/SelectableCard";
import { SelectableCardGroup } from "@astryxdesign/core/SelectableCardGroup";
import { Text } from "@astryxdesign/core/Text";
import { VStack } from "@astryxdesign/core/VStack";
import { useRouter } from "next/navigation";
import { type ReactNode, useEffect, useState } from "react";
import { CodePanel } from "@/components/code-panel";
import { Prose, TextLink } from "@/components/page-section";
import {
  CONTROLS,
  CONTROLS_LINK,
  CONTROLS_TITLE,
  HOSTS,
  INSTALL_TITLE,
  type InstallMethod,
  MOVED_SECTIONS,
} from "@/lib/home";
import { QUICK_INSTALL_COMMANDS } from "@/lib/install-commands";
import { detectOs } from "@/lib/os";

const byId = <Item extends { id: string }>(
  items: readonly Item[],
  id: string,
) => items.find((item) => item.id === id) ?? items[0];

/** False until the page knows, so that the first render is the server's. */
function useIsWindows() {
  const [isWindows, setIsWindows] = useState(false);
  useEffect(
    () => setIsWindows(detectOs(navigator.userAgent) === "windows"),
    [],
  );
  return isWindows;
}

/** The same script, run by three hosts. */
export function HostTabs() {
  const [id, setId] = useState(HOSTS[0].id);
  return (
    <CodePanel
      sample={byId(HOSTS, id)}
      tabs={{ label: "Host", samples: HOSTS, onChange: setId }}
    />
  );
}

/** The one line that installs GocciaScript on the visitor's machine. */
export function InstallCommand() {
  const command = QUICK_INSTALL_COMMANDS[useIsWindows() ? "windows" : "macos"];
  return (
    <CodeBlock
      code={command}
      language="bash"
      hasLanguageLabel={false}
      width="fit-content"
    />
  );
}

/** What a host can set, one at a time, with a script that runs into it. */
export function ReachControls({ children }: { children: ReactNode }) {
  const [id, setId] = useState(CONTROLS[0].id);
  return (
    <>
      <VStack gap={6}>
        {children}
        <SelectableCardGroup
          label={CONTROLS_TITLE}
          isLabelHidden
          orientation="vertical"
          value={id}
          onChange={setId}
        >
          {CONTROLS.map(({ id, label, flag, text }) => (
            <SelectableCard
              key={id}
              value={id}
              label={`${label}: ${text}`}
              variant="row"
              renderIndicator={() => null}
              padding={3}
            >
              <HStack hAlign="between" vAlign="center" gap={2} wrap="wrap">
                <Text weight="semibold">{label}</Text>
                <Text type="code" color="secondary">
                  {flag}
                </Text>
              </HStack>
              <Text color="secondary" display="block">
                {text}
              </Text>
            </SelectableCard>
          ))}
        </SelectableCardGroup>
        <TextLink href={CONTROLS_LINK.href}>{CONTROLS_LINK.label}</TextLink>
      </VStack>
      <CodePanel sample={byId(CONTROLS, id)} />
    </>
  );
}

/** Each way to install, with what it is for. */
export function InstallMethods({
  methods,
  heading,
  children,
}: {
  methods: readonly InstallMethod[];
  heading: ReactNode;
  children: ReactNode;
}) {
  const [chosen, setChosen] = useState<string | null>(null);
  const isWindows = useIsWindows();
  const method = byId(methods, chosen ?? (isWindows ? "windows" : "unix"));
  return (
    <>
      <VStack gap={6}>
        {heading}
        <Prose>{method.text}</Prose>
        {children}
      </VStack>
      <CodePanel
        sample={method}
        tabs={{ label: INSTALL_TITLE, samples: methods, onChange: setChosen }}
        isFirst
        hasCopyButton
      />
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
