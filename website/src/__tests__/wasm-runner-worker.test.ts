import { afterEach, expect, test } from "bun:test";
import type {
  WasmWorkerRequest,
  WasmWorkerResponse,
} from "@/lib/wasm-worker-protocol";

// What the worker tells the page while it loads a module. The page ends a
// worker that is silent for `SILENCE_LIMIT_MS`.

const real = {
  fetch: globalThis.fetch,
  postMessage: globalThis.postMessage,
  onmessage: globalThis.onmessage,
};
afterEach(() => {
  Object.assign(globalThis, real);
});

test("each piece of a download is told to the page, under the waiting run's id", async () => {
  const told: WasmWorkerResponse[] = [];
  let send: ReadableStreamDefaultController<Uint8Array> | undefined;
  Object.assign(globalThis, {
    postMessage: (message: WasmWorkerResponse) => told.push(message),
    fetch: async () =>
      new Response(
        new ReadableStream({
          start(controller) {
            send = controller;
          },
        }),
      ),
  });
  await import("@/workers/wasm-runner.worker");
  const run: WasmWorkerRequest = {
    type: "run",
    id: 7,
    moduleUrl: "/slow.wasm",
    request: { kind: "sandbox", args: [], files: {}, allowNet: [] },
  };
  const ended = globalThis.onmessage?.call(
    globalThis as never,
    new MessageEvent("message", { data: run }),
  ) as unknown as Promise<void>;
  const loading = { type: "loading" as const, id: 7 };

  await Bun.sleep(5);
  // The run is taken, and the server has answered.
  expect(told).toEqual([loading, loading]);
  for (const piece of [1, 2, 3]) {
    send?.enqueue(new Uint8Array([piece]));
    await Bun.sleep(5);
    expect(told).toEqual(Array(2 + piece).fill(loading));
  }
  send?.close();
  await ended;
  expect(told.at(-1)).toMatchObject({ type: "failed", id: 7 });
});
