/*---
description: Response.prototype.json
features: [fetch, Goccia.gc]
---*/

describe("Response.prototype.json", () => {
  test("returns a promise", () => {
    const r = new Response();
    const p = r.json();
    expect(p).toHaveProperty("then");
    // An empty body is not valid JSON; the rejection is not what is under test.
    p.catch(() => {});
  });

  test("sets bodyUsed to true after consumption", async () => {
    const r = new Response();
    expect(r.bodyUsed).toBe(false);
    // Empty body will fail JSON parse, but bodyUsed should still be set
    try { await r.json(); } catch {}
    expect(r.bodyUsed).toBe(true);
  });

  test("rejects with TypeError on second consumption", async () => {
    const r = new Response();
    try { await r.json(); } catch {}
    let caught;
    await r.json().catch((e) => {
      caught = e;
    });
    expect(caught instanceof TypeError).toBe(true);
  });
});

const LIMIT = Goccia.gc.maxBytes;
const BODY = Math.floor(LIMIT * 0.12);

describe("Response.prototype.json under a memory limit", () => {
  test("a live response holds nothing once a padded scalar is parsed", async () => {
    // spaces then 1: JSON whitespace around a number, parsed to a value of no size
    const response = new Response(new Uint8Array(BODY).fill(32).fill(49, BODY - 1));
    expect(await response.json()).toBe(1);
    Goccia.gc();
    // kept bytes (0.12) and this (0.88) would not fit
    expect(new ArrayBuffer(Math.floor(LIMIT * 0.88)).byteLength).toBe(Math.floor(LIMIT * 0.88));
    expect(response.bodyUsed).toBe(true);
  });
});
