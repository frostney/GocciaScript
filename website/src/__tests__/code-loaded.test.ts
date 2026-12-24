import { afterEach, beforeEach, expect, jest, test } from "bun:test";
import { codeLoaded } from "@/lib/code-loaded";

const RELOAD =
  "the code of this page did not load; reload the page to run the script";

beforeEach(() => {
  jest.useFakeTimers();
});
afterEach(() => {
  jest.useRealTimers();
});

test("code that arrives is handed on, and leaves no timer", async () => {
  expect(await codeLoaded(Promise.resolve("code"))).toBe("code");
  expect(jest.getTimerCount()).toBe(0);
});

test("code that stops arriving asks for a reload", async () => {
  const loaded = codeLoaded(new Promise(() => {}));
  jest.advanceTimersByTime(20_000);
  await expect(loaded).rejects.toThrow(RELOAD);
});

test("code that fails asks for a reload", async () => {
  await expect(
    codeLoaded(Promise.reject(new Error("Load failed"))),
  ).rejects.toThrow(RELOAD);
});
