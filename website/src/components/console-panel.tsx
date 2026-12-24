import type { ReactNode } from "react";

/** Console-style output wrapper with a zsh/spaceship terminal feel.
 *
 *  Provides a slightly darker background than the surrounding editor
 *  panels so users immediately recognise the area as "console output".
 *  Drop `<AnimatedOutput>` (or any other output content) inside as
 *  `children`. Used across the playground, sandbox, and landing page
 *  hero for a consistent look. It takes the focus, since its lines do not wrap
 *  and the arrow keys are how someone without a pointer scrolls to their end. */
export function ConsolePanel({
  label,
  children,
  className = "",
}: {
  /** What the panel shows, for a screen reader. */
  label: string;
  children: ReactNode;
  className?: string;
}) {
  return (
    <section
      className={`console-panel ${className}`}
      aria-label={label}
      // biome-ignore lint/a11y/noNoninteractiveTabindex: a panel that scrolls has to be reachable with the keyboard.
      tabIndex={0}
    >
      {children}
    </section>
  );
}
