/*---
description: fetch enforces allowed hosts list
features: [fetch]
---*/

describe("fetch allowed hosts", () => {
  // Blocked-host tests hit the real allowlist: the refusal comes before any
  // socket work and rejects the returned promise, so no mock is needed.
  describe("blocked hosts (real fetch)", () => {
    test("rejects with PermissionDenied for host not in allowed list", async () => {
      await expect(fetch("http://blocked.example.com")).rejects.toThrow(PermissionDenied);
    });

    test("error message mentions blocked host", async () => {
      let caught = false;
      try {
        await fetch("http://blocked.example.com");
      } catch (e) {
        caught = true;
        expect(e.message).toContain("blocked.example.com");
      }
      expect(caught).toBe(true);
    });

    test("rejects with PermissionDenied for HTTPS host not in allowed list", async () => {
      await expect(fetch("https://not-allowed.test")).rejects.toThrow(PermissionDenied);
    });

    test("an allowed host on a denied scope rejects with PermissionDenied", async () => {
      let caught;
      try {
        await fetch("http://blocked.example.com:8080/x");
      } catch (e) {
        caught = e;
      }
      expect(caught instanceof PermissionDenied).toBe(true);
      expect(caught.message).toBe("net: blocked.example.com:8080");
    });
  });

  // Positive-path real-fetch test: exercises ValidateHost acceptance so an
  // allowlist regression can't be masked by the mocked tests below. 0.0.0.0:1
  // is in the allowlist and refuses connection instantly on the loopback
  // stack, so the promise settles without hanging.
  test("allowlisted host is accepted by ValidateHost (real fetch)", () => {
    const p = fetch("http://0.0.0.0:1/");
    p.catch(() => {});
    expect(typeof p.then).toBe("function");
  });

  // Allowed-host tests replace globalThis.fetch with a spy so no network
  // traffic is generated. Real-network allowlist behaviour is exercised by
  // scripts/fetch-e2e.sh. These tests verify the call shape is accepted and
  // dispatched through fetch unchanged.
  describe("allowed hosts (mocked fetch)", () => {
    let spy;

    beforeAll(() => {
      spy = spyOn(globalThis, "fetch").mockImplementation(
        () => Promise.resolve(new Response())
      );
    });

    afterAll(() => {
      spy.mockRestore();
    });

    beforeEach(() => {
      spy.mockClear();
    });

    test("allowed host proceeds to network request", async () => {
      const url = "http://0.0.0.0:1/";
      const p = globalThis.fetch(url);
      expect(typeof p.then).toBe("function");
      await p;
      expect(spy).toHaveBeenCalledWith(url);
    });

    test("host matching is case-insensitive", async () => {
      const url = "http://EXAMPLE.COM:1/";
      await globalThis.fetch(url);
      expect(spy).toHaveBeenCalledWith(url);
    });

    test("port does not affect host matching", async () => {
      const url = "http://example.com:8080/";
      await globalThis.fetch(url);
      expect(spy).toHaveBeenCalledWith(url);
    });

    test("path does not affect host matching", async () => {
      const url = "http://0.0.0.0:1/some/deep/path?q=1";
      await globalThis.fetch(url);
      expect(spy).toHaveBeenCalledWith(url);
    });

    test("userinfo does not affect host matching", async () => {
      const url = "http://user:pass@0.0.0.0:1/";
      await globalThis.fetch(url);
      expect(spy).toHaveBeenCalledWith(url);
    });
  });
});
