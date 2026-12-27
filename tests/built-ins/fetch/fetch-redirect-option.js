/*---
description: fetch's redirect option accepts the RequestRedirect values and refuses others
features: [fetch]
---*/

// a rejection with the error the check itself raises: its constructor and its message, on the same promise
const rejectsWith = async (promise, ErrorType, message) => {
  await expect(promise).rejects.toThrow(ErrorType);
  await expect(promise).rejects.toThrow(message);
};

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
      await rejectsWith(fetch(unreachable, { redirect: mode }), TypeError, /is not a valid enum value of type RequestRedirect/);
    },
  );

  test("rejects with TypeError for null, which converts to \"null\"", async () => {
    await rejectsWith(fetch(unreachable, { redirect: null }), TypeError, /'null' is not a valid enum value of type RequestRedirect/);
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
    await rejectsWith(promise, TypeError, /is not a valid enum value of type RequestRedirect/);
  });
});
