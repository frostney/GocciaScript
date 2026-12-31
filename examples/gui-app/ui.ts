// Components for a window. Every event changes the program's state; then the window is
// described again, and each control whose text is another one gets it.
import { openWindow } from "./window.ts";

const [WIDTH, LINE, GAP] = [420, 30, 12];

// What <Button onClick={press}>Text</Button> calls.
export const createElement = (component, props, ...children) =>
  component({ ...props, children: children.flat() });

const control = (kind: string) => ({ children, value, isLarge = false, onClick, onInput }) =>
  ({ kind, text: value ?? children.join(""), isLarge, onEvent: onClick ?? onInput });
export const Button = control("button");
export const Field = control("field");
export const Label = control("label");
export const Row = ({ children }) => ({ row: children });
export const Window = ({ title, children }) => ({ title, rows: children.map((child) => child.row ?? [child]) });

export const run = (describe) => {
  const { title, rows } = describe();
  const height = GAP + rows.length * (LINE + GAP);
  const window = openWindow(title, WIDTH, height);

  // Each row is as wide as the window, and its controls share it.
  const shown = rows.flatMap((row, line) => {
    const width = (WIDTH - GAP) / row.length - GAP;
    return row.map((control, column) => {
      const place = { x: GAP + column * (width + GAP), y: GAP + line * (LINE + GAP), width, height: LINE };
      const index = rows.slice(0, line).flat().length + column;
      return { ...control, handle: window.add(control, place, (text) => listen(index, text)) };
    });
  });

  const react = (index: number, text?: string) => {
    shown[index].onEvent(text);
    for (const [at, { kind, text, onEvent }] of describe().rows.flat().entries()) {
      if (kind !== "field" && text !== shown[at].text) window.setText(shown[at].handle, text);
      Object.assign(shown[at], { text, onEvent });
    }
  };
  // After an error leaves a callback, C can't call the script again until its own call returns.
  // That call is the window's loop, so the error is written here and the window keeps working.
  const listen = (index: number, text?: string) => {
    try {
      react(index, text);
    } catch (error) {
      console.error(error);
    }
  };
  window.run();
};
