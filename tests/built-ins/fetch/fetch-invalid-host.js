/*---
description: fetch answers an .invalid host as never resolving, without a DNS lookup (RFC 6761 section 6.4)
features: [fetch]
---*/

describe("fetch of an .invalid host", () => {
  // never.invalid is in this directory's allow-net list, so the net check
  // passes and the request reaches name resolution. The message is the one the
  // HTTP client raises before it calls the platform resolver, not the
  // resolver's own (issue #2357).
  test("rejects its promise with the client's own resolution failure", async () => {
    const request = fetch("http://never.invalid/");
    let caught;
    try {
      await request;
    } catch (e) {
      caught = e;
    }
    expect(caught instanceof TypeError).toBe(true);
    expect(caught.message).toBe(
      "Failed to resolve host: never.invalid (an .invalid name never resolves)",
    );
  });

  test("a refused .invalid host still rejects with PermissionDenied", async () => {
    await expect(fetch("http://other.invalid/")).rejects.toThrow(PermissionDenied);
  });
});
