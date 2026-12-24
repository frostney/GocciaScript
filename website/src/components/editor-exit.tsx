import { Text } from "@astryxdesign/core/Text";
import { type KeyboardEvent, useId, useRef } from "react";

/** The keyboard's way out of a code editor, where Tab indents: Shift+Tab always
 *  leaves, and so does Tab as the next key after Escape. Escape counts also
 *  when it closed a suggestion, so that what the hint says is always true.
 *
 *  `onKeyDown` handles every other key press. Spread `field` on the `textarea`,
 *  with no `onKeyDown` or `onBlur` of its own, and place `hint` right after it
 *  (`globals.css` shows it while the editor has the focus). */
export function useEditorExit(
  onKeyDown: (event: KeyboardEvent<HTMLTextAreaElement>) => void,
) {
  const hintId = useId();
  const escaped = useRef(false);
  return {
    field: {
      "aria-describedby": hintId,
      onBlur: () => {
        escaped.current = false;
      },
      onKeyDown: (event: KeyboardEvent<HTMLTextAreaElement>) => {
        const afterEscape = escaped.current;
        escaped.current = event.key === "Escape";
        const leaves = event.key === "Tab" && (event.shiftKey || afterEscape);
        if (!leaves) onKeyDown(event);
      },
    },
    hint: (
      <Text id={hintId} type="supporting" data-editor-hint="">
        Esc, then Tab leaves the editor
      </Text>
    ),
  };
}
