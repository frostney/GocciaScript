import { type KeyboardEvent, useCallback, useRef } from "react";

/** Says whether a key press in a code editor is a Tab that should move the
 *  focus on instead of indenting. Tab indents, so without a way out someone
 *  who uses only the keyboard stays in the editor: Shift+Tab always leaves, and
 *  so does Tab as the next key after Escape. Call it for every key press. */
export function useTabLeaves(): (event: KeyboardEvent) => boolean {
  const escaped = useRef(false);
  return useCallback((event) => {
    const afterEscape = escaped.current;
    escaped.current = event.key === "Escape";
    return event.key === "Tab" && (event.shiftKey || afterEscape);
  }, []);
}
