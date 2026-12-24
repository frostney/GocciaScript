"use client";

import { VStack } from "@astryxdesign/core/VStack";
import {
  createContext,
  type ReactNode,
  use,
  useEffect,
  useEffectEvent,
  useMemo,
  useState,
} from "react";
import { CodePanel } from "@/components/code-panel";
import { Prose, TextLink } from "@/components/page-section";
import { useVisitorOs } from "@/components/visitor-system";
import {
  type InstallWay,
  type SystemSample,
  shownWay,
} from "@/lib/installation";
import { type System, systemOf } from "@/lib/os";

const SystemContext = createContext<{
  system: System;
  /** Changes the system for this visit. */
  show: (system: System) => void;
  /** Changes it for the next visits too. */
  choose: (system: System) => void;
}>({ system: "unix", show: () => {}, choose: () => {} });

/** Where a browser keeps the system the visitor chose. */
const CHOICE_KEY = "goccia.install.os";

/** The system whose commands every panel in it shows: the visitor's, until they
 *  choose the other one in any panel. The choice holds for the next visit. */
export function SystemChoice({ children }: { children: ReactNode }) {
  const visitors = systemOf(useVisitorOs());
  const [chosen, setChosen] = useState<System | null>(null);
  useEffect(() => {
    try {
      const os = localStorage.getItem(CHOICE_KEY);
      // The page once wrote `macos` and `linux`. A `#homebrew` link counts for
      // more: `InstallWays`, a child, has followed it in an effect before this.
      if (os) setChosen((current) => current ?? systemOf(os));
    } catch {
      // Storage is off: the page shows the visitor's own system.
    }
  }, []);
  const system = chosen ?? visitors;
  const value = useMemo(
    () => ({
      system,
      show: setChosen,
      choose: (next: System) => {
        setChosen(next);
        try {
          localStorage.setItem(CHOICE_KEY, next);
        } catch {
          // Storage is off: the choice holds for this visit.
        }
      },
    }),
    [system],
  );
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
  const { system, show, choose } = use(SystemContext);
  const [chosen, setChosen] = useState<string | null>(null);
  const way = shownWay(ways, chosen, system);
  const systemFor = (id: string) =>
    ways.find((way) => way.id === id)?.system ?? system;
  const follow = useEffectEvent(() => {
    if (window.location.hash !== `#${LINKED_WAY}`) return;
    setChosen(LINKED_WAY);
    show(systemFor(LINKED_WAY));
  });
  useEffect(() => {
    follow();
    window.addEventListener("hashchange", follow);
    return () => window.removeEventListener("hashchange", follow);
  }, []);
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
          tabs={{
            label: "Way to install",
            samples: ways,
            onChange: (id) => {
              setChosen(id);
              choose(systemFor(id));
            },
          }}
          hasCopyButton
        />
      </VStack>
    </>
  );
}

/** Commands for the visitor's system, with the other system's a tab away. */
export function SystemCommands({
  samples,
  isFirst,
}: {
  samples: readonly SystemSample[];
  isFirst?: boolean;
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
      isFirst={isFirst}
      hasCopyButton
    />
  );
}
