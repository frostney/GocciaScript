/** The download of the module, from a server that breaks it. The stall limit
 *  runs on fake timers, so only the time a test lets pass counts against it:
 *  how fast the machine connects and answers decides nothing. */

import { afterAll, afterEach, beforeEach, expect, jest, test } from "bun:test";
import { loadModule, ModuleNotLoaded } from "../src/load-module";
import { WASM_EXNREF_PROBE } from "../src/wasm-capabilities";

const [start, end] = [
  WASM_EXNREF_PROBE.slice(0, 20),
  WASM_EXNREF_PROBE.slice(20),
];
const stallMs = 100;
/** Lets the slow download send its next byte. */
let sendNext = () => {};

const body = (pull: (stream: ReadableStreamDefaultController) => unknown) =>
  new Response(new ReadableStream({ start: pull }), {
    headers: { "content-type": "application/wasm" },
  });
const answers: Record<string, () => Response | Promise<Response>> = {
  "/silent": () => new Promise(() => {}),
  "/stops": () => body((stream) => stream.enqueue(start)),
  "/slow": () =>
    body(async (stream) => {
      for (const byte of WASM_EXNREF_PROBE) {
        stream.enqueue(new Uint8Array([byte]));
        await new Promise<void>((send) => {
          sendNext = send;
        });
      }
      stream.close();
    }),
  "/whole": () =>
    body((stream) => {
      stream.enqueue(start);
      stream.enqueue(end);
      stream.close();
    }),
  "/not-wasm": () =>
    new Response("<!doctype html>", {
      headers: { "content-type": "application/wasm" },
    }),
};
const server = Bun.serve({
  port: 0,
  fetch: (request) =>
    answers[new URL(request.url).pathname]?.() ??
    new Response("no", { status: 404 }),
});
afterAll(() => server.stop(true));
beforeEach(() => jest.useFakeTimers());
afterEach(() => jest.useRealTimers());

const load = (path: string, onProgress?: () => void) =>
  loadModule(new URL(path, server.url).href, { stallMs, onProgress });

test("the module loads, and the caller hears that it arrives", async () => {
  let pieces = 0;
  const module = await load("/whole", () => pieces++);
  expect(module).toBeInstanceOf(WebAssembly.Module);
  expect(pieces).toBeGreaterThan(0);
});

test.each([
  // what arrives before the download stops: nothing, or the answer and a
  // piece of the module
  ["/silent", 0],
  ["/stops", 2],
])("%s: a download that brings nothing more ends", async (path, arrivals) => {
  let arrived = 0;
  const { promise: allArrived, resolve } = Promise.withResolvers<void>();
  const loading = load(path, () => ++arrived === arrivals && resolve());
  if (arrivals > 0) await allArrived;
  jest.advanceTimersByTime(stallMs);
  const error = await loading.catch((error) => error);
  expect(error).toBeInstanceOf(ModuleNotLoaded);
  expect(error.message).toBe(
    "the download stopped, with nothing received for 0.1 s",
  );
});

test("a download that takes longer than the limit goes on while it brings something", async () => {
  // each byte comes just inside the limit after the one before it
  let waited = 0;
  const module = await load("/slow", () => {
    jest.advanceTimersByTime(stallMs - 1);
    waited += stallMs - 1;
    sendNext();
  });
  expect(module).toBeInstanceOf(WebAssembly.Module);
  expect(waited).toBeGreaterThan(2 * stallMs);
});

test("a download that fails says so in the same words everywhere", async () => {
  const error = await loadModule("http://127.0.0.1:1/none.wasm").catch(
    (error) => error,
  );
  expect(error).toBeInstanceOf(ModuleNotLoaded);
  expect(error.message).toBe("the download failed");
});

test("a 404 that the browser kept is asked for again", async () => {
  let gone = true;
  answers["/back"] = () => {
    if (!gone) return answers["/whole"]();
    gone = false;
    return new Response("no", { status: 404 });
  };
  expect(await load("/back")).toBeInstanceOf(WebAssembly.Module);
});

test("the status tells a module that is gone from one that is broken", async () => {
  expect((await load("/gone").catch((error) => error)).status).toBe(404);
  const broken = await load("/not-wasm").catch((error) => error);
  expect(broken.status).toBeUndefined();
  expect(broken.message).toContain("the download is not a whole module: ");
});
