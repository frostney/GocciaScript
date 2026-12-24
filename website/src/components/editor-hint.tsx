/** How to leave a code editor with the keyboard, shown while it has the focus.
 *  Name its `id` in the editor's `aria-describedby`, which reads it aloud. */
export function EditorHint({ id }: { id: string }) {
  return (
    <span id={id} className="editor-hint">
      Esc, then Tab leaves the editor
    </span>
  );
}
