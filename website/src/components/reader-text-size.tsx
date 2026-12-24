"use client";

import { Theme } from "@astryxdesign/core/theme";
import { useSiteTheme } from "@/components/site-theme";
import { gocciaTheme } from "@/themes/goccia/goccia";

/** Gives the page's text the size the reader chose in the settings of the phone.
 *  The root `<Theme>` does that for the whole document, also with no children.
 *  `SiteTheme` loads it for those readers only. */
export function ReaderTextSize() {
  return (
    <Theme theme={gocciaTheme} mode={useSiteTheme()}>
      {null}
    </Theme>
  );
}
