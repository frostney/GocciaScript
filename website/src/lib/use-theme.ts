"use client";

import { useSyncExternalStore } from "react";
import { readTheme, subscribeToTheme, type Theme } from "@/lib/theme";

/** The theme on show. The server and the hydration render answer `light`. */
export function useTheme(): Theme {
  return useSyncExternalStore(subscribeToTheme, readTheme, () => "light");
}
