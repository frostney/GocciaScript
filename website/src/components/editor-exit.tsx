import { Text } from "@astryxdesign/core/Text";
import { type KeyboardEvent, useId, useRef } from "react";

/** The keyboard's way out of a code editor, where Tab indents: Shift+Tab always
 *  leaves, and so does Tab as the next key after Escape. Escape counts also
 *  when it closed a suggestion, so that what the hint says is always true.
 *
 *  Spread `field` on the `textarea`, place `hint` right after it (`globals.css`
 *  shows it while the editor has the focus), and leave the browser to handle
 *  each key press for which `leaves` is true. */
export function useEditorExit() {
  const hintId = useId();
  const escaped = useRef(false);
  return {
    field: {
      "aria-describedby": hintId,
      onBlur: () => {
        escaped.current = false;
      },
    },
    hint: (
      <Text id={hintId} type="supporting" data-editor-hint="">
        Esc, then Tab leaves the editor
      </Text>
    ),
    leaves(event: Pick<KeyboardEvent, "key" | "shiftKey">): boolean {
      const afterEscape = escaped.current;
      escaped.current = event.key === "Escape";
      return event.key === "Tab" && (event.shiftKey || afterEscape);
    },
  };
}
