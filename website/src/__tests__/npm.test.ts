import { afterEach, beforeEach, describe, expect, spyOn, test } from "bun:test";
import { fetchNpmVersion } from "@/lib/npm";

describe("the version of the npm package", () => {
  let fetching: ReturnType<typeof spyOn<typeof globalThis, "fetch">>;
  beforeEach(() => {
    fetching = spyOn(globalThis, "fetch");
  });
  afterEach(() => fetching.mockRestore());
  const answer = (body: BodyInit, status = 200) =>
    fetching.mockResolvedValue(new Response(body, { status }));

  test("does not hold a page up when npm hangs", async () => {
    answer('{ "version": "0.22.0" }');
    await fetchNpmVersion();
    expect(fetching.mock.calls[0][1]?.signal).toBeInstanceOf(AbortSignal);
  });

  test("is the newest one", async () => {
    answer('{ "version": "0.22.0" }');
    expect(await fetchNpmVersion()).toBe("0.22.0");
  });

  test("is left out when npm does not say", async () => {
    answer('{ "version": "0.22.0" }', 404);
    expect(await fetchNpmVersion()).toBeNull();
    answer('{ "version": 22 }');
    expect(await fetchNpmVersion()).toBeNull();
    answer("<html>");
    expect(await fetchNpmVersion()).toBeNull();
    fetching.mockRejectedValue(new Error("no network"));
    expect(await fetchNpmVersion()).toBeNull();
  });
});
