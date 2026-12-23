"use client";

import { Theme } from "@astryxdesign/core/theme";
import { useLayoutEffect, useState } from "react";
import { readTheme, subscribeToTheme } from "@/lib/theme";
import { gocciaTheme } from "@/themes/goccia/goccia";

/** Gives the page the GocciaScript theme. The server cannot know the visitor's
 *  theme and answers `light`; the layout effect corrects that before the
 *  browser paints. */
export function SiteTheme({ children }: { children: React.ReactNode }) {
  const [mode, setMode] = useState<"light" | "dark">("light");
  useLayoutEffect(() => {
    const update = () => setMode(readTheme());
    update();
    return subscribeToTheme(update);
  }, []);

  return (
    <Theme theme={gocciaTheme} mode={mode}>
      {children}
    </Theme>
  );
}
