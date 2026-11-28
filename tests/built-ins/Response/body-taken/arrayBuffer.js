/*---
description: >
  Response.prototype.arrayBuffer hands the body's bytes over without a copy: a
  body and an allocation that fill most of the memory limit fit while it is
  read, where two copies of the body would not.
features: [fetch, Goccia.gc]
---*/

const LIMIT = Goccia.gc.maxBytes;
const BODY = Math.floor(LIMIT * 0.3);

describe("Response.prototype.arrayBuffer under a memory limit", () => {
  test("reads the body while 55% of the limit is held, which a second copy would not leave room for", async () => {
    const response = new Response(new Uint8Array(BODY).fill(97));
    Goccia.gc();
    // one body (0.3) and this (0.55) fit; two bodies (0.6) and this do not
    const held = new ArrayBuffer(Math.floor(LIMIT * 0.55));
    const buffer = await response.arrayBuffer();
    expect(held.byteLength).toBe(Math.floor(LIMIT * 0.55));
    expect(buffer).toBeInstanceOf(ArrayBuffer);
    expect(buffer.byteLength).toBe(BODY);
    expect(new Uint8Array(buffer)[BODY - 1]).toBe(97);
    expect(response.bodyUsed).toBe(true);
  });

  test("a second read still rejects after the bytes were taken", async () => {
    const response = new Response(new Uint8Array(16));
    await response.arrayBuffer();
    let caught;
    await response.arrayBuffer().catch((error) => {
      caught = error;
    });
    expect(caught).toBeInstanceOf(TypeError);
  });
});
