/*---
description: fetch answers an .invalid host as never resolving, without a DNS lookup (RFC 6761 section 6.4)
features: [fetch]
---*/

describe("fetch of an .invalid host", () => {
  // never.invalid is in this directory's allow-net list, so the net check
  // passes and the request reaches name resolution. The client's own message,
  // not the platform resolver's, shows that no DNS query was made: a resolver
  // that sends one waits as long as its DNS servers take (issue #2357).
  test("rejects at once with the client's own resolution failure", async () => {
    let caught;
    try {
      await fetch("http://never.invalid/");
    } catch (e) {
      caught = e;
    }
    expect(caught instanceof TypeError).toBe(true);
    expect(caught.message).toBe(
      "Failed to resolve host: never.invalid (an .invalid name never resolves)",
    );
  });

  test("a refused .invalid host still throws PermissionDenied synchronously", () => {
    expect(() => fetch("http://other.invalid/")).toThrow(PermissionDenied);
  });
});
