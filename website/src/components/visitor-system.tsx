"use client";

import { useEffect, useState } from "react";
import { detectOs } from "@/lib/os";

/** The visitor's system. It is macOS until the page knows, so that the first
 *  render is the server's. */
export function useVisitorOs() {
  const [os, setOs] = useState<ReturnType<typeof detectOs>>("macos");
  useEffect(() => setOs(detectOs(navigator.userAgent)), []);
  return os;
}

/** The keys that run a script in an editor, as the visitor's keyboard names
 *  them: `short` for a button and `long` for a sentence. Both key handlers take
 *  either key. */
export function useRunShortcut() {
  return useVisitorOs() === "macos"
    ? { short: "⌘↵", long: "⌘+Enter" }
    : { short: "Ctrl+↵", long: "Ctrl+Enter" };
}
