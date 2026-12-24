"use client";

import { useEffect, useState } from "react";
import { CommandTabs, OS_TABS } from "@/components/command-tabs";
import { QUICK_INSTALL_COMMANDS } from "@/lib/install-commands";
import { detectOs, type OsKey } from "@/lib/os";

/** OS-tabbed Quick install — the canonical "fastest path to running"
 *  surface of the install page. Auto-detects the user's platform from
 *  `navigator.userAgent` after hydration and pre-selects that tab.
 *  Persisted user choice in `localStorage` (under `goccia.install.os`)
 *  always wins over the auto-detect. */
export function QuickInstall() {
  // Static fallback for SSR — the client useEffect overrides on first
  // render so the tab matches the user's actual OS. We keep the static
  // key stable so the SSR markup is deterministic.
  const [detectedOs, setDetectedOs] = useState<OsKey>("macos");
  useEffect(() => {
    if (typeof navigator === "undefined") return;
    setDetectedOs(detectOs(navigator.userAgent));
  }, []);

  return (
    <CommandTabs
      tabs={OS_TABS}
      storageKey="goccia.install.os"
      initialKey={detectedOs}
      commands={QUICK_INSTALL_COMMANDS}
    />
  );
}
