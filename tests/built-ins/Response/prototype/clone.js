/*---
description: >
  Response.prototype.clone gives the clone its own bytes: reading the clone
  first hands over only its copy, and the original keeps its own.
features: [fetch]
---*/

describe("Response.prototype.clone with bodies that are taken when read", () => {
  test("a clone read first leaves the original its own bytes", async () => {
    const response = new Response(new Uint8Array(64).fill(97));
    const copy = response.clone();
    const first = new Uint8Array(await copy.arrayBuffer());
    first[0] = 98;
    const second = new Uint8Array(await response.arrayBuffer());
    expect(second[0]).toBe(97);
    expect(second.length).toBe(64);
  });
});

describe("Response.prototype.clone type", () => {
  test("a clone keeps the type default", () => {
    expect(new Response().clone().type).toBe("default");
  });
});
