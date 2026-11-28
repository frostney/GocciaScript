/*---
description: >
  Response.prototype.blob lets go of the body's bytes: once the Blob is
  dropped, a response that is still alive no longer holds them.
features: [fetch, Goccia.gc]
---*/

const LIMIT = Goccia.gc.maxBytes;
const BODY = Math.floor(LIMIT * 0.12);

describe("Response.prototype.blob under a memory limit", () => {
  test("a live response holds nothing once its Blob is dropped", async () => {
    const response = new Response(new Uint8Array(BODY).fill(97));
    expect((await response.blob()).size).toBe(BODY);
    Goccia.gc();
    // kept bytes (0.12) and this (0.88) would not fit
    expect(new ArrayBuffer(Math.floor(LIMIT * 0.88)).byteLength).toBe(Math.floor(LIMIT * 0.88));
    expect(response.bodyUsed).toBe(true);
  });
});
