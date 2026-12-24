/** The site's two themes, as `data-theme` on `<html>`: set before the first
 *  paint by the script below, and by Astryx's `<Theme>` from then on. */
export type Theme = "light" | "dark";

/** Holds the visitor's own choice. Without one, the site follows the system. */
export const THEME_STORAGE_KEY = "goccia.theme.v1";
const SYSTEM_DARK = "(prefers-color-scheme: dark)";

/** Runs in `<head>`, so the first paint already has the right theme. It is the
 *  same rule as `readTheme`, which the page's scripts load too late for. */
export const THEME_INIT_SCRIPT = `(function(){var t;try{t=localStorage.getItem(${JSON.stringify(THEME_STORAGE_KEY)})}catch(e){}if(t!=="light"&&t!=="dark")t=matchMedia(${JSON.stringify(SYSTEM_DARK)}).matches?"dark":"light";document.documentElement.dataset.theme=t})()`;

/** The choice made on this page, only while the browser refuses to store it. */
let chosen: Theme | null = null;
const listeners = new Set<() => void>();

/** The visitor's choice or, without one, the system's theme. */
export function readTheme(): Theme {
  if (chosen) return chosen;
  let saved: string | null = null;
  try {
    saved = window.localStorage.getItem(THEME_STORAGE_KEY);
  } catch {}
  if (saved === "light" || saved === "dark") return saved;
  return window.matchMedia(SYSTEM_DARK).matches ? "dark" : "light";
}

/** Calls `onChange` when the theme may have changed, by a choice made here or
 *  in another tab or by the system, until the returned function is called. */
export function subscribeToTheme(onChange: () => void): () => void {
  const media = window.matchMedia(SYSTEM_DARK);
  const onStorage = (event: StorageEvent) => {
    if (event.key !== THEME_STORAGE_KEY) return;
    chosen = null;
    onChange();
  };
  listeners.add(onChange);
  media.addEventListener("change", onChange);
  window.addEventListener("storage", onStorage);
  return () => {
    listeners.delete(onChange);
    media.removeEventListener("change", onChange);
    window.removeEventListener("storage", onStorage);
  };
}

/** Shows `theme` and remembers it as the visitor's choice. */
export function chooseTheme(theme: Theme): void {
  chosen = null;
  try {
    window.localStorage.setItem(THEME_STORAGE_KEY, theme);
  } catch {
    chosen = theme;
  }
  for (const listener of listeners) listener();
}
