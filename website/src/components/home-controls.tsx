"use client";

import { VStack } from "@astryxdesign/core/VStack";
import { useRouter } from "next/navigation";
import { type ReactNode, useEffect, useState } from "react";
import { ChoiceRows } from "@/components/choice-rows";
import { CodePanel } from "@/components/code-panel";
import { TextLink } from "@/components/page-section";
import { useVisitorOs } from "@/components/visitor-system";
import {
  CONTROLS,
  CONTROLS_LINK,
  CONTROLS_TITLE,
  type CodeSample,
  HOSTS,
  MOVED_SECTIONS,
} from "@/lib/home";
import { INSTALL_WAYS } from "@/lib/install-commands";
import { systemOf } from "@/lib/os";

const byId = <Item extends { id: string }>(
  items: readonly Item[],
  id: string,
) => items.find((item) => item.id === id) ?? items[0];

/** The run of the example, in each kind of host. */
export function HostTabs() {
  const [id, setId] = useState(HOSTS[0].id);
  return (
    <CodePanel
      sample={byId(HOSTS, id)}
      tabs={{ label: "Host", samples: HOSTS, onChange: setId }}
    />
  );
}

const WAYS = Object.values(INSTALL_WAYS);

/** The command that installs GocciaScript, first the one for the visitor's
 *  machine. */
export function QuickInstall() {
  const [chosen, setChosen] = useState<string | null>(null);
  const system = systemOf(useVisitorOs());
  return (
    <CodePanel
      sample={byId<CodeSample>(WAYS, chosen ?? system)}
      tabs={{ label: "Way to install", samples: WAYS, onChange: setChosen }}
      hasCopyButton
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
        <ChoiceRows
          label={CONTROLS_TITLE}
          rows={CONTROLS}
          value={id}
          onChange={setId}
        />
        <TextLink href={CONTROLS_LINK.href}>{CONTROLS_LINK.label}</TextLink>
      </VStack>
      <CodePanel sample={byId(CONTROLS, id)} />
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
