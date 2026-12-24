import { Section } from "@astryxdesign/core/Section";
import type { ReactNode } from "react";

/** One part of a page: as wide as the window with 1160px of content, and a
 *  hairline above it. The first part of a page is its `top`. The look is the
 *  theme's `section` variants. */
export function PageSection({
  isTop = false,
  children,
}: {
  isTop?: boolean;
  children: ReactNode;
}) {
  return <Section variant={isTop ? "page-top" : "page"}>{children}</Section>;
}
