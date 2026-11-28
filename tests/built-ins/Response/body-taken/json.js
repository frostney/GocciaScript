/*---
description: >
  Response.prototype.json lets go of the body's bytes: a response that is still
  alive no longer holds them once its value is parsed.
features: [fetch, Goccia.gc]
---*/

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
