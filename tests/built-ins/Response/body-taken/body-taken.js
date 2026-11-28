/*---
description: >
  Reading a Response body takes its bytes: arrayBuffer() and bytes() hand them
  over without a copy, and every reader lets the response go of them, so a
  response and what was read from it hold the body once.
features: [fetch, Goccia.gc]
---*/

const LIMIT = Goccia.gc.maxBytes;
const BODY = Math.floor(LIMIT * 0.3);
// text() decodes the whole body into a string: a smaller body leaves room for both while it decodes
const TEXT_BODY = Math.floor(LIMIT * 0.12);

// a body of the given bytes of "a" (the input array is garbage once the response has copied it)
const respond = (bytes = BODY) => new Response(new Uint8Array(bytes).fill(97));

// whether an allocation of the given share of the limit fits now, after a collection
const room = (share) => {
  Goccia.gc();
  try {
    new ArrayBuffer(Math.floor(LIMIT * share));
    return "ok";
  } catch (error) {
    return error.name;
  }
};

describe("a Response body read under a memory limit", () => {
  test("arrayBuffer() hands the bytes over: the response and the buffer hold them once", async () => {
    const response = respond();
    const buffer = await response.arrayBuffer();
    // the body held twice (0.6) and this (0.55) would not fit; once (0.3) it does
    expect(room(0.55)).toBe("ok");
    expect(buffer.byteLength).toBe(BODY);
    expect(new Uint8Array(buffer)[BODY - 1]).toBe(97);
    expect(response.bodyUsed).toBe(true);
  });

  test("bytes() hands the bytes over too", async () => {
    const response = respond();
    const bytes = await response.bytes();
    expect(room(0.55)).toBe("ok");
    expect(bytes).toBeInstanceOf(Uint8Array);
    expect(bytes.length).toBe(BODY);
    expect(bytes[0]).toBe(97);
    expect(response.bodyUsed).toBe(true);
  });

  test("text() and blob() let go of the bytes once read", async () => {
    const forText = respond(TEXT_BODY);
    expect((await forText.text()).length).toBe(TEXT_BODY);
    // the response kept alive, its text dropped: the kept bytes (0.12) and this (0.88) would not fit
    expect(room(0.88)).toBe("ok");
    expect(forText.bodyUsed).toBe(true);
    const forBlob = respond(TEXT_BODY);
    expect((await forBlob.blob()).size).toBe(TEXT_BODY);
    expect(room(0.88)).toBe("ok");
    expect(forBlob.bodyUsed).toBe(true);
  });

  test("a second read still rejects after the bytes were taken", async () => {
    const response = respond();
    await response.arrayBuffer();
    let caught;
    await response.arrayBuffer().catch((error) => {
      caught = error;
    });
    expect(caught).toBeInstanceOf(TypeError);
  });

  test("a clone read first leaves the original its own bytes", async () => {
    const response = respond();
    const copy = response.clone();
    const first = new Uint8Array(await copy.arrayBuffer());
    first[0] = 98;
    const second = new Uint8Array(await response.arrayBuffer());
    expect(second[0]).toBe(97);
    expect(second.length).toBe(BODY);
  });
});
