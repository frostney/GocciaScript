import { ScrollableArea } from "@astryxdesign/core/ScrollableArea";
import type { ReactNode } from "react";

/** Console-style output wrapper with a zsh/spaceship terminal feel.
 *
 *  Provides a slightly darker background than the surrounding editor
 *  panels so users immediately recognise the area as "console output".
 *  Drop `<AnimatedOutput>` (or any other output content) inside as
 *  `children`. Used across the playground, sandbox, and landing page
 *  hero for a consistent look. Its lines do not wrap. */
export function ConsolePanel({
  label,
  children,
  className,
}: {
  /** What the panel shows, for a screen reader. */
  label: string;
  children: ReactNode;
  className?: string;
}) {
  return (
    <ScrollableArea
      axis="both"
      label={label}
      className={`console-panel ${className ?? ""}`}
    >
      {children}
    </ScrollableArea>
  );
}
