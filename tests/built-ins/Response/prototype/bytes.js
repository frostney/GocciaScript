/*---
description: >
  Response.prototype.bytes hands the body's bytes over without a copy: a body
  and an allocation that fill most of the memory limit fit while it is read,
  where two copies of the body would not.
features: [fetch, Goccia.gc]
---*/

const LIMIT = Goccia.gc.maxBytes;
const BODY = Math.floor(LIMIT * 0.3);

describe("Response.prototype.bytes under a memory limit", () => {
  test("reads the body while 55% of the limit is held, which a second copy would not leave room for", async () => {
    const response = new Response(new Uint8Array(BODY).fill(97));
    Goccia.gc();
    const held = new ArrayBuffer(Math.floor(LIMIT * 0.55));
    const bytes = await response.bytes();
    expect(held.byteLength).toBe(Math.floor(LIMIT * 0.55));
    expect(bytes).toBeInstanceOf(Uint8Array);
    expect(bytes.length).toBe(BODY);
    expect(bytes[0]).toBe(97);
    expect(response.bodyUsed).toBe(true);
  });
});
