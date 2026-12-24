"use client";

import {
  type ComponentType,
  useEffect,
  useLayoutEffect,
  useState,
  useSyncExternalStore,
} from "react";
import { readTheme, subscribeToTheme, type Theme } from "@/lib/theme";

const serverTheme = (): Theme => "light";

/** The theme on show. The server cannot know the visitor's and answers
 *  `light`. */
export function useSiteTheme(): Theme {
  return useSyncExternalStore(subscribeToTheme, readTheme, serverTheme);
}

/** Whether the reader chose another text size in the settings of iOS. Safari
 *  shows it only in the size of this system font, which is 17px without a
 *  choice, and 13px always on a Mac. */
function hasOwnTextSize(): boolean {
  const probe = document.createElement("span");
  probe.style.font = "-apple-system-body";
  if (probe.style.font === "") return false;
  document.body.append(probe);
  const size = Number.parseFloat(getComputedStyle(probe).fontSize);
  probe.remove();
  return size !== 17 && size !== 13;
}

/** Keeps `data-theme` on `<html>` in step with the visitor's choice and the
 *  system. The theme itself is a stylesheet (`goccia.css`), which `<html>`
 *  names in `data-astryx-theme`. Astryx's `<Theme>` would do the same, but
 *  brings the code that writes a theme's styles in the browser with it, 35 KB
 *  on every page, although this one is built in advance. It also gives text
 *  the size the reader chose on iOS, so it is loaded for those who did. */
export function SiteTheme() {
  const [ReaderTextSize, setReaderTextSize] = useState<ComponentType | null>(
    null,
  );
  useLayoutEffect(() => {
    const show = () => {
      document.documentElement.dataset.theme = readTheme();
    };
    show();
    return subscribeToTheme(show);
  }, []);
  useEffect(() => {
    if (!hasOwnTextSize()) return;
    import("@/components/reader-text-size").then(
      (loaded) => setReaderTextSize(() => loaded.ReaderTextSize),
      () => {}, // The page keeps its own sizes.
    );
  }, []);
  return ReaderTextSize && <ReaderTextSize />;
}
