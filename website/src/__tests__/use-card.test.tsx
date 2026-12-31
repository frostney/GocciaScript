import { afterAll, beforeAll, expect, test } from "bun:test";
import { parseHTML } from "linkedom";
import { act } from "react";
import { createRoot, type Root } from "react-dom/client";
import { renderToStaticMarkup } from "react-dom/server";
import { playsOnHover, UseCard } from "@/components/use-card";
import { USES } from "@/lib/home";
import { linksIn } from "@/lib/inline-text";

const page = parseHTML("<!doctype html><html><body></body></html>");
const GLOBALS = {
  window: page.window,
  document: page.document,
  // Overlay takes the corners of what it lies on.
  getComputedStyle: () => ({ borderRadius: "0px" }),
  IS_REACT_ACT_ENVIRONMENT: true,
};
const before = Object.fromEntries(
  Object.keys(GLOBALS).map((name) => [name, Reflect.get(globalThis, name)]),
);

/** How the next clip starts, and whether the visitor wants less motion. */
let play = () => Promise.resolve();
let wantsLessMotion = false;

beforeAll(() => {
  Object.assign(globalThis, GLOBALS);
  Object.assign(page.window, {
    matchMedia: (query: string) =>
      Object.assign(new EventTarget(), {
        matches: query.includes("reduced-motion") && wantsLessMotion,
      }),
  });
  Object.assign(page.window.HTMLElement.prototype, { play: () => play() });
});
afterAll(() => {
  for (const [name, value] of Object.entries(before))
    if (value === undefined) Reflect.deleteProperty(globalThis, name);
    else Reflect.set(globalThis, name, value);
});

/** A card on a page, and what a visitor does to it. */
async function withCard(
  visit: (card: {
    mouse: (type: "over" | "out") => Promise<void>;
    press: () => Promise<void>;
    fail: () => Promise<void>;
    starts: () => Promise<void>;
    shows: () => { video: string | null; button: string };
    layers: () => string[];
  }) => Promise<void>,
) {
  const box = page.document.createElement("div");
  page.document.body.append(box);
  const root: Root = createRoot(box as unknown as Element);
  const send = (target: string, type: string, more: object) =>
    act(async () => {
      const event = new page.window.Event(type, { bubbles: true });
      box.querySelector(target)?.dispatchEvent(Object.assign(event, more));
    });
  try {
    await act(async () => root.render(<UseCard {...USES[0]} />));
    await visit({
      // React makes pointerenter and pointerleave from these two.
      mouse: (type) =>
        send("article", `pointer${type}`, {
          pointerType: "mouse",
          relatedTarget: null,
        }),
      press: () => send("button", "click", { button: 0 }),
      fail: () => send("video", "error", {}),
      starts: () => send("video", "playing", {}),
      layers: () =>
        [...box.querySelectorAll("img, video")].map((layer) =>
          [layer.localName, layer.getAttribute("data-clip")].join(" ").trim(),
        ),
      shows: () => ({
        video: box.querySelector("video")?.getAttribute("src") ?? null,
        button: String(
          box.querySelector("button")?.getAttribute("aria-label"),
        ).slice(0, 4),
      }),
    });
  } finally {
    await act(async () => root.unmount());
    box.remove();
  }
}
const AT_REST = { video: null, button: "Play" };
const video = `/home/${USES[0].id}.mp4`;

test("a card at rest has its picture and a button, and loads no video", () => {
  for (const use of USES) {
    const markup = renderToStaticMarkup(<UseCard {...use} />);
    expect(markup).toContain(`src="/home/${use.id}.webp"`);
    expect(markup).toContain(`aria-label="Play the clip: `);
    expect(markup).not.toMatch(/<video|\.mp4/);
    for (const href of linksIn(use.text))
      expect(markup).toContain(`href="${href}"`);
  }
});

test("the clip plays while the mouse is over the card", () =>
  withCard(async ({ mouse, shows }) => {
    await mouse("over");
    expect(shows()).toEqual({ video, button: "Play" });
    await mouse("out");
    expect(shows()).toEqual(AT_REST);
  }));

test("the picture stays under the clip, which is seen once it plays", () =>
  withCard(async ({ mouse, starts, layers }) => {
    await mouse("over");
    expect(layers()).toEqual(["img", "video loading"]);
    await starts();
    expect(layers()).toEqual(["img", "video playing"]);
    await mouse("out");
    expect(layers()).toEqual(["img"]);
  }));

test("the button plays the clip until it is pressed again", () =>
  withCard(async ({ mouse, press, shows }) => {
    await mouse("over");
    await press();
    await mouse("out");
    expect(shows()).toEqual({ video, button: "Stop" });
    // Also with the mouse still over the card.
    await mouse("over");
    await press();
    expect(shows()).toEqual(AT_REST);
    await press();
    expect(shows()).toEqual({ video, button: "Stop" });
  }));

test("with less motion only the button plays the clip", () =>
  withCard(async ({ mouse, press, shows }) => {
    wantsLessMotion = true;
    try {
      await mouse("over");
      expect(shows()).toEqual(AT_REST);
      await press();
      await mouse("out");
      expect(shows()).toEqual({ video, button: "Stop" });
    } finally {
      wantsLessMotion = false;
    }
  }));

test("a clip that cannot play goes back to its picture, and can be tried again", () =>
  withCard(async ({ press, fail, shows }) => {
    await press();
    await fail();
    expect(shows()).toEqual(AT_REST);
    play = () => Promise.reject(new Error("refused"));
    await press();
    expect(shows()).toEqual(AT_REST);
    play = () => Promise.resolve();
    await press();
    expect(shows()).toEqual({ video, button: "Stop" });
  }));

test("a tap and a pen are no hover", () => {
  expect(playsOnHover("mouse", false)).toBe(true);
  expect(playsOnHover("mouse", true)).toBe(false);
  expect(playsOnHover("touch", false)).toBe(false);
  expect(playsOnHover("pen", false)).toBe(false);
});
