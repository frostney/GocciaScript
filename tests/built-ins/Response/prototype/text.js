/*---
description: Response.prototype.text
features: [fetch, Goccia.gc]
---*/

describe("Response.prototype.text", () => {
  test("returns a promise", () => {
    const r = new Response();
    const p = r.text();
    expect(p).toHaveProperty("then");
  });

  test("resolves to empty string for empty body", async () => {
    const r = new Response();
    const text = await r.text();
    expect(text).toBe("");
  });

  test("sets bodyUsed to true after consumption", async () => {
    const r = new Response();
    expect(r.bodyUsed).toBe(false);
    await r.text();
    expect(r.bodyUsed).toBe(true);
  });

  test("rejects with TypeError on second consumption", async () => {
    const r = new Response();
    await r.text();
    let caught;
    await r.text().catch((e) => {
      caught = e;
    });
    expect(caught instanceof TypeError).toBe(true);
  });
});

const LIMIT = Goccia.gc.maxBytes;
// the whole body becomes a string while it is read: a smaller body leaves room for both
const BODY = Math.floor(LIMIT * 0.12);

describe("Response.prototype.text under a memory limit", () => {
  test("a live response holds nothing once its text is dropped", async () => {
    const response = new Response(new Uint8Array(BODY).fill(97));
    expect((await response.text()).length).toBe(BODY);
    Goccia.gc();
    // kept bytes (0.12) and this (0.88) would not fit
    expect(new ArrayBuffer(Math.floor(LIMIT * 0.88)).byteLength).toBe(Math.floor(LIMIT * 0.88));
    expect(response.bodyUsed).toBe(true);
  });
});
