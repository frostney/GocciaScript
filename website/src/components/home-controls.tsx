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

/** The engine on the command line and as WebAssembly. */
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

/** What a host can set, one at a time, with the code that shows it. */
export function SettingControls({ children }: { children: ReactNode }) {
  const [id, setId] = useState(CONTROLS[0].id);
  const control = byId(CONTROLS, id);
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
      </VStack>
      <VStack gap={5}>
        <CodePanel sample={control} />
        <TextLink href={control.link.href}>{control.link.label}</TextLink>
      </VStack>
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
