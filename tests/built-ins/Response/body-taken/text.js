/*---
description: >
  Response.prototype.text lets go of the body's bytes: once the text is
  dropped, a response that is still alive no longer holds them.
features: [fetch, Goccia.gc]
---*/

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
