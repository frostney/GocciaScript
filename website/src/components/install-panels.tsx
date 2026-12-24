"use client";

import { VStack } from "@astryxdesign/core/VStack";
import {
  createContext,
  type ReactNode,
  use,
  useEffect,
  useMemo,
  useState,
} from "react";
import { CodePanel } from "@/components/code-panel";
import { Prose, TextLink } from "@/components/page-section";
import { useVisitorOs } from "@/components/visitor-system";
import type { InstallWay, System, SystemSample } from "@/lib/installation";

const SystemContext = createContext<{
  system: System;
  choose: (system: System) => void;
}>({ system: "unix", choose: () => {} });

/** The system whose commands every panel in it shows: the visitor's, until they
 *  choose the other one in any panel. */
export function SystemChoice({ children }: { children: ReactNode }) {
  const visitors = useVisitorOs() === "windows" ? "windows" : "unix";
  const [chosen, choose] = useState<System | null>(null);
  const system = chosen ?? visitors;
  const value = useMemo(() => ({ system, choose }), [system]);
  return <SystemContext value={value}>{children}</SystemContext>;
}

/** The tab a link to the page can name: its old `#homebrew` part. */
const LINKED_WAY = "homebrew";

/** Each way to install with one command, with the text for the one on show. */
export function InstallWays({
  ways,
  heading,
  children,
}: {
  ways: readonly InstallWay[];
  heading: ReactNode;
  children: ReactNode;
}) {
  const { system, choose } = use(SystemContext);
  const [id, setId] = useState<string>(system);
  const byId = (id: string) => ways.find((way) => way.id === id);
  const chosen = byId(id);
  // Another panel can have changed the system since.
  const way = (chosen?.system === system && chosen) || byId(system) || ways[0];
  const show = (id: string) => {
    setId(id);
    choose(byId(id)?.system ?? system);
  };
  useEffect(() => {
    const follow = () => {
      if (window.location.hash !== `#${LINKED_WAY}`) return;
      setId(LINKED_WAY);
      choose("unix");
    };
    follow();
    window.addEventListener("hashchange", follow);
    return () => window.removeEventListener("hashchange", follow);
  }, [choose]);
  return (
    <>
      <VStack gap={6}>
        {heading}
        <Prose>{way.text}</Prose>
        <TextLink href={way.link.href}>{way.link.label}</TextLink>
        {children}
      </VStack>
      <VStack id={LINKED_WAY} width="100%">
        <CodePanel
          sample={way}
          tabs={{ label: "Way to install", samples: ways, onChange: show }}
          hasCopyButton
        />
      </VStack>
    </>
  );
}

/** Commands for the visitor's system, with the other system's a tab away. */
export function SystemCommands({
  samples,
}: {
  samples: readonly SystemSample[];
}) {
  const { system, choose } = use(SystemContext);
  return (
    <CodePanel
      sample={samples.find(({ id }) => id === system) ?? samples[0]}
      tabs={{
        label: "System",
        samples,
        onChange: (id) => choose(id as System),
      }}
      isFirst
      hasCopyButton
    />
  );
}
