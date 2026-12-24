import { afterAll, beforeAll, beforeEach, expect, mock, test } from "bun:test";

// biome-ignore lint/suspicious/noExplicitAny: whatever PostHog is given
type Sent = any[];

/** A page that is still loading: `goIdle` lets it load PostHog. */
let goIdle = () => {};
let listeners: Record<string, (event: object) => void> = {};
let sent: Sent = [];
let starts = true;
const page = { href: "https://site.test/docs", pathname: "/docs" };

const client = {
  init: () => {
    if (!starts) throw new Error("blocked");
    sent.push(["init"]);
  },
  capture: (event: string, properties: object, options: object) =>
    sent.push([event, properties, options]),
  captureException: (error: unknown, properties: object) =>
    sent.push(["$exception", error, properties]),
};

const saved = {
  window: Object.getOwnPropertyDescriptor(globalThis, "window"),
  key: process.env.NEXT_PUBLIC_POSTHOG_KEY,
};

beforeAll(() => {
  process.env.NEXT_PUBLIC_POSTHOG_KEY = "phc_test";
  Object.defineProperty(globalThis, "window", {
    configurable: true,
    value: {
      location: page,
      addEventListener: (type: string, listener: () => void) => {
        listeners[type] = listener;
      },
      removeEventListener: (type: string) => {
        delete listeners[type];
      },
      requestIdleCallback: (resolve: () => void) => {
        goIdle = resolve;
      },
    },
  });
  mock.module("posthog-js", () => ({ default: client }));
});

afterAll(() => {
  if (saved.window) Object.defineProperty(globalThis, "window", saved.window);
  else Reflect.deleteProperty(globalThis, "window");
  if (saved.key === undefined) delete process.env.NEXT_PUBLIC_POSTHOG_KEY;
  else process.env.NEXT_PUBLIC_POSTHOG_KEY = saved.key;
});

let copy = 0;
/** The module as a new page load has it, without a client yet. */
let captureClientEvent: typeof import("@/components/analytics").captureClientEvent;
beforeEach(async () => {
  copy += 1;
  ({ captureClientEvent } = await import(`@/components/analytics?${copy}`));
  sent = [];
  listeners = {};
  starts = true;
  Object.assign(page, { href: "https://site.test/docs", pathname: "/docs" });
});

test("events before PostHog is there say when and where they happened", async () => {
  const before = Date.now();
  captureClientEvent("$pageview", { $current_url: page.href });
  captureClientEvent("run", { mode: "bytecode" });
  listeners.error({ error: "early" });
  const after = Date.now();
  Object.assign(page, { href: "https://site.test/", pathname: "/" });
  await Bun.sleep(5);
  expect(sent).toEqual([]);
  goIdle();
  await Bun.sleep(5);

  expect(sent.map(([name]) => name)).toEqual([
    "init",
    "$pageview",
    "run",
    "$exception",
  ]);
  expect(sent[1][1]).toEqual({
    $pathname: "/docs",
    $current_url: "https://site.test/docs",
  });
  expect(sent[2][1]).toEqual({
    $pathname: "/docs",
    $current_url: "https://site.test/docs",
    mode: "bytecode",
  });
  for (const [, , { timestamp }] of sent.slice(1, 3)) {
    expect(timestamp.getTime()).toBeGreaterThanOrEqual(before);
    expect(timestamp.getTime()).toBeLessThanOrEqual(after);
  }
  expect(sent[3].slice(1)).toEqual([
    "early",
    { $current_url: "https://site.test/docs" },
  ]);
  // PostHog has its own listeners from here on.
  expect(listeners).toEqual({});
});

test("a page that fails in a loop reports ten errors", async () => {
  captureClientEvent("$pageview", {});
  for (let i = 0; i < 50; i++) listeners.unhandledrejection({ reason: i });
  goIdle();
  await Bun.sleep(5);
  expect(sent.slice(2).map(([, error]) => error)).toEqual([
    0, 1, 2, 3, 4, 5, 6, 7, 8, 9,
  ]);
});

test("a PostHog that does not start is no error of the page", async () => {
  starts = false;
  captureClientEvent("$pageview", {});
  goIdle();
  await Bun.sleep(5);
  expect(sent).toEqual([]);
  expect(listeners).toEqual({});
});
