"use client";

import { Divider } from "@astryxdesign/core/Divider";
import { VStack } from "@astryxdesign/core/VStack";
import {
  Fragment,
  type ReactNode,
  useState,
  useSyncExternalStore,
} from "react";
import { ChoiceRows } from "@/components/choice-rows";
import { CodePanel, PanelCode, PanelFrame } from "@/components/code-panel";
import { Prose } from "@/components/page-section";
import { type PanelHost, RunPanel } from "@/components/run-panel";
import type { ReleaseInfo } from "@/lib/github";
import type { PackageEngine } from "@/lib/package-engine";
import {
  AGENT_TITLE,
  FIRST_RUN,
  FIRST_RUN_WITHOUT_FUNCTIONS,
  FRAMEWORKS,
  HOSTS,
  HOSTS_TITLE,
  hostText,
  NEEDS,
  NEEDS_MORE,
  NEEDS_TITLE,
  type PackageOption,
  packageCall,
  SESSION,
  SESSION_TITLE,
} from "@/lib/webassembly";
import {
  browserSuspendsWasm,
  SUSPENDING_BROWSERS,
} from "../../../packages/gocciascript/src/wasm-capabilities";

/** What a script on the page runs on, and what a visitor downloads for it. */
export type PageEngine = PackageEngine & { download?: string };

const engineCode = () => import("@/lib/package-engine");

/** The npm package, in this page. */
const packageHost = (engine: PageEngine | null): PanelHost<PackageOption> => ({
  call: packageCall,
  ...(engine && {
    code: engineCode,
    run: async (...args) => {
      const { runPackageSample } = await engineCode();
      return runPackageSample(engine, ...args);
    },
    download: engine.download,
  }),
});

const neverChanges = () => () => {};
/** Whether a script can call functions of the page. The page's HTML, made
 *  without a browser, says yes. */
const useFunctions = () =>
  useSyncExternalStore(neverChanges, browserSuspendsWasm, () => true);

/** A script that calls a function of the page, or one without functions in a
 *  browser that cannot do that. */
export function FirstRun({ engine }: { engine: PageEngine | null }) {
  const sample = useFunctions() ? FIRST_RUN : FIRST_RUN_WITHOUT_FUNCTIONS;
  return (
    <RunPanel key={sample.id} sample={sample} host={packageHost(engine)} />
  );
}

/** What to write for each agent framework, file by file. */
export function FrameworkTabs({ children }: { children: ReactNode }) {
  const [id, setId] = useState(FRAMEWORKS[0].id);
  const framework = FRAMEWORKS.find((one) => one.id === id) ?? FRAMEWORKS[0];
  return (
    <>
      <VStack gap={6}>
        {children}
        {framework.text.map((text) => (
          <Prose key={text}>{text}</Prose>
        ))}
      </VStack>
      <PanelFrame
        tabs={FRAMEWORKS}
        tabsLabel={AGENT_TITLE}
        value={framework.id}
        onChange={setId}
        label={framework.label}
      >
        {/* The page's HTML holds the others too, as in CodePanel. */}
        {FRAMEWORKS.map(({ id, steps }) => (
          <VStack key={id} hidden={id !== framework.id}>
            {steps.map((step, index) => (
              <Fragment key={step.title}>
                {index > 0 && <Divider />}
                <PanelCode {...step} hasCopyButton />
              </Fragment>
            ))}
          </VStack>
        ))}
      </PanelFrame>
    </>
  );
}

/** What an agent enters, and what it reads. */
export function SessionTurns({ children }: { children: ReactNode }) {
  const [id, setId] = useState(SESSION[0].id);
  return (
    <>
      <VStack gap={6}>
        {children}
        <ChoiceRows
          label={SESSION_TITLE}
          rows={SESSION}
          value={id}
          onChange={setId}
        />
      </VStack>
      <CodePanel
        sample={SESSION.find((one) => one.id === id) ?? SESSION[0]}
        isFirst
      />
    </>
  );
}

/** The same script in each host. */
export function HostTabs({
  release,
  children,
}: {
  release: ReleaseInfo | null;
  children: ReactNode;
}) {
  const [id, setId] = useState(HOSTS[0].id);
  const host = HOSTS.find((one) => one.id === id) ?? HOSTS[0];
  return (
    <>
      <VStack gap={6}>
        {children}
        {hostText(host, release).map((text) => (
          <Prose key={text}>{text}</Prose>
        ))}
      </VStack>
      <CodePanel
        sample={host}
        tabs={{ label: HOSTS_TITLE, samples: HOSTS, onChange: setId }}
        hasCopyButton
      />
    </>
  );
}

/** Each option of a run, with a script that shows it. */
export function NeedControls({
  engine,
  children,
}: {
  engine: PageEngine | null;
  children: ReactNode;
}) {
  const [id, setId] = useState(NEEDS[0].id);
  const need = NEEDS.find((one) => one.id === id) ?? NEEDS[0];
  const canCall = useFunctions();
  const cannotRun = need.program && !canCall;
  return (
    <>
      <VStack gap={6}>
        {children}
        <ChoiceRows
          label={NEEDS_TITLE}
          rows={NEEDS}
          value={id}
          onChange={setId}
        />
        <Prose>{NEEDS_MORE}</Prose>
        {cannotRun && (
          <Prose>
            {`This browser can't run the script for this option. Functions need ${SUSPENDING_BROWSERS}.`}
          </Prose>
        )}
      </VStack>
      <RunPanel
        key={id}
        sample={need}
        host={packageHost(cannotRun ? null : engine)}
      />
    </>
  );
}
