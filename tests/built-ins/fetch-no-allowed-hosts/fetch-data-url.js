/*---
description: fetch answers a data: URL through WHATWG Fetch's data: URL processor, without the net capability
features: [fetch]
---*/

describe("fetch of a data: URL", () => {
  test("resolves with the decoded body and the default MIME type", async () => {
    const r = await fetch("data:,Hello%2C%20World%21");
    expect(r.status).toBe(200);
    expect(r.statusText).toBe("OK");
    expect(r.type).toBe("basic");
    expect(r.url).toBe("data:,Hello%2C%20World%21");
    expect(r.headers.get("content-type")).toBe("text/plain;charset=US-ASCII");
    expect(await r.text()).toBe("Hello, World!");
  });

  test("decodes base64 and keeps the parsed MIME type", async () => {
    const r = await fetch("data:Text/HTML ; Charset=\"utf-8\" ; base64,PGI+aGk8L2I+");
    expect(r.headers.get("content-type")).toBe("text/html;charset=utf-8");
    expect(await r.text()).toBe("<b>hi</b>");
  });

  test("percent-decodes to bytes", async () => {
    const r = await fetch("data:application/octet-stream,%00%FFa");
    expect([...(await r.bytes())]).toEqual([0, 255, 97]);
  });

  test("leaves out the fragment", async () => {
    const r = await fetch("data:,a#b");
    expect(r.url).toBe("data:,a");
    expect(await r.text()).toBe("a");
  });

  test("a HEAD request has no body", async () => {
    const r = await fetch("data:,a", { method: "HEAD" });
    expect(await r.text()).toBe("");
  });

  test("rejects a URL without a comma", async () => {
    await expect(fetch("data:text/plain")).rejects.toThrow(TypeError);
  });

  test("rejects invalid base64", async () => {
    await expect(fetch("data:;base64,a")).rejects.toThrow(TypeError);
  });

  test("rejects with the reason of a signal aborted after the call", async () => {
    const controller = new AbortController();
    const reason = new Error("stop");
    const pending = fetch("data:,a", { signal: controller.signal });
    controller.abort(reason);
    await expect(pending).rejects.toBe(reason);
  });

  test("resolves while the signal stays live, and a later abort changes nothing", async () => {
    const controller = new AbortController();
    const first = await fetch("data:,a", { signal: controller.signal });
    const second = await fetch("data:,b", { signal: controller.signal });
    controller.abort(new Error("late"));
    expect(await first.text()).toBe("a");
    expect(await second.text()).toBe("b");
  });

  test("keeps a quoted parameter and matches the base64 suffix in any case", async () => {
    const r = await fetch("data:Text/Plain;A=\"b c\";BASE64,YQ==");
    expect(r.headers.get("content-type")).toBe("text/plain;a=\"b c\"");
    expect(await r.text()).toBe("a");
  });

  test("rejects with the reason of an aborted signal", async () => {
    const reason = new Error("stop");
    await expect(fetch("data:,a", { signal: AbortSignal.abort(reason) })).rejects.toBe(reason);
  });
});
