/*---
description: fetch's redirect option accepts the RequestRedirect values and refuses others
features: [fetch]
---*/

describe("fetch redirect option", () => {
  const unreachable = "http://0.0.0.0:1/";

  test.each(["follow", "error", "manual"])("accepts %s", (mode) => {
    const p = fetch(unreachable, { redirect: mode });
    p.catch(() => {});
    expect(typeof p.then).toBe("function");
  });

  test("undefined selects the default", () => {
    const p = fetch(unreachable, { redirect: undefined });
    p.catch(() => {});
    expect(typeof p.then).toBe("function");
  });

  test("converts the value to a string first", () => {
    const p = fetch(unreachable, { redirect: { toString: () => "manual" } });
    p.catch(() => {});
    expect(typeof p.then).toBe("function");
  });

  test.each(["", "Follow", "MANUAL", "deny", "null"])(
    "rejects with TypeError for %s",
    async (mode) => {
      await expect(fetch(unreachable, { redirect: mode })).rejects.toThrow(/is not a valid redirect mode/);
    },
  );

  test("rejects with TypeError for null, which converts to \"null\"", async () => {
    await expect(fetch(unreachable, { redirect: null })).rejects.toThrow(/'null' is not a valid redirect mode/);
  });

  test("names the refused value", async () => {
    let message = "";
    try {
      await fetch(unreachable, { redirect: "deny" });
    } catch (error) {
      message = error.message;
    }
    expect(message).toContain("'deny'");
  });

  test("an invalid value rejects without throwing", async () => {
    let promise;
    expect(() => {
      promise = fetch(unreachable, { redirect: "deny" });
    }).not.toThrow();
    await expect(promise).rejects.toThrow(/is not a valid redirect mode/);
  });
});
