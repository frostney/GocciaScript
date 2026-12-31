import { afterAll, beforeAll, expect, test } from "bun:test";
import { parseHTML } from "linkedom";
import { act } from "react";
import { createRoot } from "react-dom/client";
import { ProgramWindows, SiteWindow } from "@/components/example-windows";
import type { HttpAnswer, Served } from "@/lib/example-connections";

const page = parseHTML("<!doctype html><html><body></body></html>");
const GLOBALS = {
  window: page.window,
  document: page.document,
  DOMParser: page.DOMParser,
  IS_REACT_ACT_ENVIRONMENT: true,
};
const before = Object.fromEntries(
  Object.keys(GLOBALS).map((name) => [name, Reflect.get(globalThis, name)]),
);
beforeAll(() => {
  Object.assign(globalThis, GLOBALS);
});
afterAll(() => {
  for (const [name, value] of Object.entries(before))
    if (value === undefined) Reflect.deleteProperty(globalThis, name);
    else Reflect.set(globalThis, name, value);
});

// Chrome often never draws a sandboxed frame whose document changes soon after
// it was made, so a visitor of the chat saw two empty windows.
test("a visitor's window has a frame only once there is a page for it", async () => {
  const answers: ((answer: HttpAnswer) => void)[] = [];
  const connections = {
    request: () =>
      new Promise<HttpAnswer>((resolve) => {
        answers.push(resolve);
      }),
  };
  const box = page.document.createElement("div");
  page.document.body.append(box);
  const root = createRoot(box as unknown as Element);
  const answer = (body: string) =>
    act(async () => {
      answers.at(-1)?.({ head: "HTTP/1.1 200", type: "text/html", body });
    });
  const press = () =>
    act(async () => {
      box
        .querySelector("button")
        ?.dispatchEvent(new page.window.Event("click", { bubbles: true }));
    });
  await act(async () =>
    root.render(
      <ProgramWindows
        title="Chat"
        page={{ visitors: ["Ada"] }}
        served={{ connections } as unknown as Served}
        drawing={null}
      />,
    ),
  );
  expect(box.querySelectorAll("iframe").length).toBe(0);
  await answer("<body>One</body>");
  const first = box.querySelector("iframe");
  expect(first?.getAttribute("srcDoc")).toContain("<body>One</body>");

  await press();
  expect(box.querySelectorAll("iframe").length).toBe(0);
  await press();
  expect(box.querySelectorAll("iframe").length).toBe(0);
  await answer("<body>Two</body>");
  const second = box.querySelector("iframe");
  expect(second?.getAttribute("srcDoc")).toContain("<body>Two</body>");
  expect(second === first).toBe(false);
  await act(async () => root.unmount());
});

test("a site that a program writes again gets a new frame", async () => {
  const box = page.document.createElement("div");
  page.document.body.append(box);
  const root = createRoot(box as unknown as Element);
  const show = async (text: string) => {
    const files = { "index.html": `<html><body>${text}</body></html>` };
    await act(async () =>
      root.render(<SiteWindow first="index.html" files={files} />),
    );
    return box.querySelector("iframe");
  };
  const first = await show("One");
  expect((await show("One")) === first).toBe(true);
  const second = await show("Two");
  expect(second?.getAttribute("srcDoc")).toContain("Two");
  expect(second === first).toBe(false);
  await act(async () => root.unmount());
});
