import { afterAll, beforeAll, expect, test } from "bun:test";
import { parseHTML } from "linkedom";
import { act, type ReactNode } from "react";
import { createRoot } from "react-dom/client";
import { ProgramExample, SettingControls } from "@/components/home-controls";
import { CONTROLS, choiceCommand, EXAMPLE, samplesOf } from "@/lib/home";
import { plainText } from "@/lib/inline-text";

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

/** Renders the element, and gives the test its box and a way to press one of
 *  its buttons. */
async function withRendered(
  element: ReactNode,
  use: (
    box: HTMLElement,
    press: (label: string) => Promise<Element | undefined>,
  ) => Promise<void>,
) {
  const box = page.document.createElement("div");
  page.document.body.append(box);
  const root = createRoot(box as unknown as Element);
  await act(async () => root.render(element));
  try {
    await use(box as unknown as HTMLElement, async (label) => {
      const button = [...box.querySelectorAll("button")].find(
        (one) => one.textContent === label,
      );
      await act(async () => {
        button?.dispatchEvent(
          Object.assign(new page.window.Event("click", { bubbles: true }), {
            button: 0,
          }),
        );
      });
      return button as unknown as Element | undefined;
    });
  } finally {
    await act(async () => root.unmount());
    box.remove();
  }
}

test("a pressed choice shows its command, its file and its output", async () => {
  const [control] = CONTROLS;
  await withRendered(
    <SettingControls>{null}</SettingControls>,
    async (box, press) => {
      for (const choice of [...control.choices].reverse()) {
        const button = await press(choice.label);
        expect(button?.getAttribute("aria-pressed")).toBe("true");
        expect(box.textContent).toContain(
          `$ ${choiceCommand(control, choice)}`,
        );
        expect(box.textContent).toContain(choice.output.text);
        for (const { file } of control.choices)
          if (file)
            expect(box.textContent?.includes(file.code)).toBe(
              file === choice.file,
            );
      }
    },
  );
});

/** Without white space, which the panel has as elements at the end of a line and
 *  as a space of no width in an empty one. */
const squeezed = (text: string) => text.replace(/[\s\u200b]/g, "");

test("a pressed language shows its text and all three steps in it, and hides the others", async () => {
  await withRendered(
    <ProgramExample>{null}</ProgramExample>,
    async (box, press) => {
      for (const pressed of [...EXAMPLE.languages].reverse()) {
        const button = await press(pressed.label);
        expect(button?.getAttribute("aria-pressed")).toBe("true");
        for (const [index, { id, text }] of EXAMPLE.languages.entries()) {
          const isHidden = id !== pressed.id;
          const about = [...box.querySelectorAll("div")].find(
            (one) => one.textContent === plainText(text),
          );
          expect(about?.hasAttribute("hidden")).toBe(isHidden);
          for (const step of EXAMPLE.steps) {
            const { label, code, output = [] } = samplesOf(step)[index];
            const sample = box.querySelector(`[aria-label="${label}"]`);
            expect(squeezed(sample?.textContent ?? "")).toBe(
              squeezed(code + output.map((line) => line.text).join("")),
            );
            expect(sample?.hasAttribute("hidden")).toBe(isHidden);
          }
        }
      }
    },
  );
});
