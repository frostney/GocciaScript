/** The site's two themes, as `data-theme` on `<html>`. Astryx reads the same
 *  attribute and values, and `globals.css` sets `color-scheme` from it, which
 *  decides every `light-dark()` colour in Astryx's stylesheet. */
export type Theme = "light" | "dark";

/** Holds the visitor's own choice. Without one, the site follows the system. */
export const THEME_STORAGE_KEY = "goccia.theme.v1";
const SYSTEM_DARK = "(prefers-color-scheme: dark)";

/** Runs in `<head>`, so the first paint already has the right theme. It is the
 *  same rule as `resolveTheme`, which the page's scripts load too late for. */
export const THEME_INIT_SCRIPT = `(function(){var t;try{t=localStorage.getItem(${JSON.stringify(THEME_STORAGE_KEY)})}catch(e){}if(t!=="light"&&t!=="dark")t=matchMedia(${JSON.stringify(SYSTEM_DARK)}).matches?"dark":"light";document.documentElement.dataset.theme=t})()`;

/** The choice made on this page, for a browser that refuses to store it. */
let chosen: Theme | null = null;

function resolveTheme(): Theme {
  let saved: string | null = null;
  try {
    saved = window.localStorage.getItem(THEME_STORAGE_KEY);
  } catch {}
  if (saved === "light" || saved === "dark") return saved;
  return chosen ?? (window.matchMedia(SYSTEM_DARK).matches ? "dark" : "light");
}

export function readTheme(): Theme {
  return document.documentElement.dataset.theme === "dark" ? "dark" : "light";
}

/** Calls `onChange` whenever `data-theme` changes, until the returned function
 *  is called. */
export function subscribeToTheme(onChange: () => void): () => void {
  const observer = new MutationObserver(onChange);
  observer.observe(document.documentElement, {
    attributes: true,
    attributeFilter: ["data-theme"],
  });
  return () => observer.disconnect();
}

/** Shows `theme` and remembers it as the visitor's choice. */
export function chooseTheme(theme: Theme): void {
  chosen = theme;
  document.documentElement.dataset.theme = theme;
  try {
    window.localStorage.setItem(THEME_STORAGE_KEY, theme);
  } catch {}
}

/** Follows the choice made in another tab and, while there is none, the
 *  system's theme, until the returned function is called. */
export function followThemeChanges(): () => void {
  const media = window.matchMedia(SYSTEM_DARK);
  const onChange = () => {
    document.documentElement.dataset.theme = resolveTheme();
  };
  const onStorage = (event: StorageEvent) => {
    if (event.key === THEME_STORAGE_KEY) onChange();
  };
  media.addEventListener("change", onChange);
  window.addEventListener("storage", onStorage);
  return () => {
    media.removeEventListener("change", onChange);
    window.removeEventListener("storage", onStorage);
  };
}
