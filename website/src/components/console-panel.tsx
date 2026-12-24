import type { ReactNode } from "react";

/** A panel whose content scrolls. It takes the focus, since the arrow keys are
 *  how someone without a pointer reaches the rest. A group, not a region, so
 *  that the page's landmarks stay its larger parts. */
export function ScrollPanel({
  label,
  className,
  children,
}: {
  /** What the panel shows, for a screen reader. */
  label: string;
  className: string;
  children: ReactNode;
}) {
  return (
    // biome-ignore lint/a11y/useSemanticElements: a fieldset is for form controls.
    <section
      role="group"
      className={className}
      aria-label={label}
      // biome-ignore lint/a11y/noNoninteractiveTabindex: a panel that scrolls has to be reachable with the keyboard.
      tabIndex={0}
    >
      {children}
    </section>
  );
}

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
    <ScrollPanel label={label} className={`console-panel ${className ?? ""}`}>
      {children}
    </ScrollPanel>
  );
}
