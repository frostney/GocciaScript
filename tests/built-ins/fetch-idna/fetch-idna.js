/*---
description: fetch gives a non-ASCII host its UTS #46 ToASCII form before the net checks, and net scopes written in Unicode match either spelling
features: [fetch]
---*/

// This directory's goccia.json writes some scopes in Unicode and some in their ASCII form. A host the net capability
// allows is an .invalid name, which the client answers as never resolving without a DNS lookup, so an allowed request
// rejects with a TypeError naming the ASCII host and a refused one with PermissionDenied.
const outcome = async (url) => {
  try {
    await fetch(url);
    return "resolved";
  } catch (e) {
    if (e instanceof PermissionDenied) return `denied ${e.scope}`;
    return `${e.name}: ${e.message}`;
  }
};

const unresolved = (host) => `TypeError: Failed to resolve host: ${host} (an .invalid name never resolves)`;

describe("fetch of a non-ASCII host", () => {
  test("the request is made to the host's ASCII form", async () => {
    expect(await outcome("http://bücher.invalid/a")).toBe(unresolved("xn--bcher-kva.invalid"));
    expect(new URL("http://bücher.invalid/").host).toBe("xn--bcher-kva.invalid");
  });

  test("a percent-encoded name is decoded first", async () => {
    expect(await outcome("http://b%C3%BCcher.invalid/")).toBe(unresolved("xn--bcher-kva.invalid"));
  });

  test("a scope written in Unicode allows the ASCII spelling", async () => {
    expect(await outcome("http://xn--bcher-kva.invalid/")).toBe(unresolved("xn--bcher-kva.invalid"));
  });

  test("a scope written in ASCII allows the Unicode spelling", async () => {
    expect(await outcome("http://café.invalid/")).toBe(unresolved("xn--caf-dma.invalid"));
  });

  test("a wildcard scope matches either spelling of a subdomain", async () => {
    expect(await outcome("http://a.straße.invalid/")).toBe(unresolved("a.xn--strae-oqa.invalid"));
    expect(await outcome("http://a.xn--strae-oqa.invalid/")).toBe(unresolved("a.xn--strae-oqa.invalid"));
    expect(await outcome("http://b.köln.invalid/")).toBe(unresolved("b.xn--kln-sna.invalid"));
  });

  test("a wildcard scope does not match its own name", async () => {
    expect(await outcome("http://straße.invalid/")).toBe("denied xn--strae-oqa.invalid");
  });

  test("a deny written in Unicode refuses the ASCII spelling", async () => {
    expect(await outcome("http://xn--zrich-kva.blocked.invalid/")).toBe("denied xn--zrich-kva.blocked.invalid");
    expect(await outcome("http://zürich.blocked.invalid/")).toBe("denied xn--zrich-kva.blocked.invalid");
  });

  test("a deny written in ASCII refuses the Unicode spelling", async () => {
    expect(await outcome("http://genève.blocked.invalid/")).toBe("denied xn--genve-6ra.blocked.invalid");
  });

  test("a wildcard deny written in Unicode refuses either spelling", async () => {
    expect(await outcome("http://x.köln.blocked.invalid/")).toBe("denied x.xn--kln-sna.blocked.invalid");
    expect(await outcome("http://x.xn--kln-sna.blocked.invalid/")).toBe("denied x.xn--kln-sna.blocked.invalid");
    expect(await outcome("http://other.blocked.invalid/")).toBe(unresolved("other.blocked.invalid"));
  });

  test("a host ToASCII refuses stays refused", async () => {
    // a label that starts with a combining mark: new URL() refuses it, so fetch rejects the URL before the net
    // capability or the client sees it, though the net allow covers the name
    expect(() => new URL("http://̀x.blocked.invalid/")).toThrow(TypeError);
    expect(await outcome("http://̀x.blocked.invalid/")).toBe(
      "TypeError: Invalid fetch URL: 'http://̀x.blocked.invalid/' is not a valid URL without credentials",
    );
  });
});
