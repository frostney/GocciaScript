"use client";

import { useEffect } from "react";

/** Offers the site's tools to an agent in the browser (WebMCP). The code is
 *  loaded only where the browser has `navigator.modelContext`. */
export function WebMcpTools() {
  useEffect(() => {
    const modelContext = navigator.modelContext;
    if (!modelContext) return;
    let left = false;
    let unregister: (() => void) | undefined;
    import("@/lib/webmcp")
      .then(({ registerWebMcpTools }) => {
        if (!left) unregister = registerWebMcpTools(modelContext);
      })
      .catch((err) => console.warn("[WebMCP] loading failed:", err));
    return () => {
      left = true;
      unregister?.();
    };
  }, []);

  return null;
}
