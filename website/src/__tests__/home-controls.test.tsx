import { afterAll, beforeAll, expect, test } from "bun:test";
import { parseHTML } from "linkedom";
import { act } from "react";
import { createRoot } from "react-dom/client";
import { SettingControls } from "@/components/home-controls";
import { CONTROLS, choiceCommand } from "@/lib/home";

const page = parseHTML("<!doctype html><html><body></body></html>");
const GLOBALS = {
  window: page.window,
  document: page.document,
  // What the code panel measures itself with. This page has no layout.
  getComputedStyle: () => ({ writingMode: "horizontal-tb", direction: "ltr" }),
  IS_REACT_ACT_ENVIRONMENT: true,
};
const before = Object.fromEntries(
  Object.keys(GLOBALS).map((name) => [name, Reflect.get(globalThis, name)]),
);
beforeAll(() => {
  Object.assign(globalThis, GLOBALS);
  Object.assign(page.window, {
    requestAnimationFrame: () => 0,
    cancelAnimationFrame: () => {},
  });
});
afterAll(() => {
  for (const [name, value] of Object.entries(before))
    if (value === undefined) Reflect.deleteProperty(globalThis, name);
    else Reflect.set(globalThis, name, value);
});

test("a pressed choice shows its command, its file and its output", async () => {
  const box = page.document.createElement("div");
  page.document.body.append(box);
  const root = createRoot(box as unknown as Element);
  await act(async () => root.render(<SettingControls>{null}</SettingControls>));
  const [control] = CONTROLS;
  try {
    for (const choice of [...control.choices].reverse()) {
      const button = [...box.querySelectorAll("button")].find(
        (one) => one.textContent === choice.label,
      );
      await act(async () => {
        button?.dispatchEvent(
          Object.assign(new page.window.Event("click", { bubbles: true }), {
            button: 0,
          }),
        );
      });
      expect(button?.getAttribute("aria-pressed")).toBe("true");
      expect(box.textContent).toContain(`$ ${choiceCommand(control, choice)}`);
      expect(box.textContent).toContain(choice.output.text);
      for (const { file } of control.choices)
        if (file)
          expect(box.textContent?.includes(file.name)).toBe(
            file === choice.file,
          );
    }
  } finally {
    await act(async () => root.unmount());
    box.remove();
  }
});
