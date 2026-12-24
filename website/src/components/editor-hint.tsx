import { Text } from "@astryxdesign/core/Text";

/** How to leave a code editor with the keyboard, shown while it has the focus:
 *  place it after the editor's `textarea` (`globals.css`). Name its `id` in the
 *  editor's `aria-describedby`, which reads it aloud. */
export function EditorHint({ id }: { id: string }) {
  return (
    <Text id={id} type="supporting">
      Esc, then Tab leaves the editor
    </Text>
  );
}
