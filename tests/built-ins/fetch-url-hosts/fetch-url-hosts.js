/*---
description: fetch reads its URL with the parser new URL() uses, so it refuses the same URLs, whatever the net capability allows, and judges the host that parser gives
features: [fetch, URL]
---*/

// This directory's goccia.json allows *.hosts.invalid. The client answers an .invalid name as never resolving without a
// DNS lookup, so an allowed request rejects with a TypeError naming its host, one the capability refuses with
// PermissionDenied, and a URL that is none with a TypeError that says so.
const outcome = async (url, init) => {
  try {
    await fetch(url, init);
    return "resolved";
  } catch (e) {
    if (e instanceof PermissionDenied) return `denied ${e.scope}`;
    return `${e.name}: ${e.message}`;
  }
};
const requested = (host) => `TypeError: Failed to resolve host: ${host} (an .invalid name never resolves)`;
const refused = (url) => `TypeError: Invalid fetch URL: '${url}' is not a valid URL`;
const byte = (code) => "%" + code.toString(16).toUpperCase().padStart(2, "0");

describe("fetch of a URL new URL() refuses", () => {
  test("a host that percent-decodes to a forbidden code point is refused, though the grant covers it", async () => {
    // URL Standard, 3.1: the C0 controls, space, # / : < > ? @ [ \ ] ^ | % and U+007F
    const forbidden = [..." #/:<>?@[\\]^|%\u007F"].map((c) => c.charCodeAt(0));
    forbidden.push(...Array.from({ length: 0x20 }, (_, code) => code));
    for (const code of forbidden) {
      for (const url of [`http://a${byte(code)}b.hosts.invalid/`, `http://a${byte(code)}.hosts.invalid/x`]) {
        expect(() => new URL(url)).toThrow(TypeError);
        expect(await outcome(url)).toBe(refused(url));
      }
    }
  });

  test("so is one the capability would refuse: the URL is read first", async () => {
    for (const url of ["http://example.com%00.other.invalid/", "http://a%2Fb.other.invalid/", "http://1.2.3.4.5/",
      "http://[::1%25lo]/", "http://\u0300x.other.invalid/", "http://a b.other.invalid/", "http://a:65536/", "http://:80/"]) {
      expect(() => new URL(url)).toThrow(TypeError);
      expect(await outcome(url)).toBe(refused(url));
    }
  });

  test("a URL with a username or password is refused, and one with no host or port 0", async () => {
    expect(await outcome("http://u:p@a.hosts.invalid/")).toBe("TypeError: Invalid fetch URL: userinfo is not allowed");
    expect(await outcome("http://u@other.invalid/")).toBe("TypeError: Invalid fetch URL: userinfo is not allowed");
    expect(await outcome("http://a.hosts.invalid:0/")).toBe("TypeError: Invalid fetch URL: port 0 cannot be requested");
    expect(await outcome("about:blank")).toBe("TypeError: Invalid fetch URL: 'about:blank' has no host");
  });

  test("the URL's error comes before the checks of the options only where new Request(url, options) has it first", async () => {
    // Fetch Standard, the Request constructor: the URL parses and has no credentials, then window must be null
    const init = { window: 1 };
    expect(await outcome("http://a%00.hosts.invalid/", init)).toBe(refused("http://a%00.hosts.invalid/"));
    expect(await outcome("ftp://u:p@a.hosts.invalid/", init)).toBe("TypeError: Invalid fetch URL: userinfo is not allowed");
    for (const url of ["http://a.hosts.invalid:0/", "about:blank", "ftp://a.hosts.invalid/", "http://other.invalid/"]) {
      expect(await outcome(url, init)).toBe("TypeError: Failed to execute 'fetch': RequestInit's window member must be null.");
    }
  });
});

describe("the error of a URL that is none", () => {
  test("repeats the URL without its tabs, line breaks and other control characters", async () => {
    expect(await outcome("http://a\n%00\tb.hosts.invalid/\u0001\u0085\u2028x")).toBe(
      "TypeError: Invalid fetch URL: 'http://a\\u000A%00\\u0009b.hosts.invalid/\\u0001\\u0085\\u2028x' is not a valid URL",
    );
    expect(await outcome("about:bl\nank")).toBe("TypeError: Invalid fetch URL: 'about:bl\\u000Aank' has no host");
  });
});

describe("fetch of a URL new URL() accepts", () => {
  test("the capability judges, and the request goes to, the host the parser gives", async () => {
    for (const [url, host] of [
      ["http://EX%41mple.hosts.invalid/", "example.hosts.invalid"],
      ["http://a%2Ehosts%2Einvalid/", "a.hosts.invalid"],
      ["http://b\u00FCcher\uFF0Ehosts.invalid/", "xn--bcher-kva.hosts.invalid"],
      ["http://hosts.invalid\\@a.hosts.invalid/", null],
      ["http://a.hosts.invalid\\@other.invalid/", "a.hosts.invalid"],
      ["http:a.hosts.invalid", "a.hosts.invalid"],
    ]) {
      if (host === null) {
        expect(await outcome(url)).toBe(`denied ${new URL(url).host}`);
        continue;
      }
      expect(new URL(url).host).toBe(host);
      expect(await outcome(url)).toBe(requested(host));
    }
  });

  test("a refusal names an address as the parser writes it", async () => {
    for (const [url, host] of [
      ["http://0x7f.1/", "127.0.0.1"],
      ["http://2130706433/", "127.0.0.1"],
      ["http://017700000001/", "127.0.0.1"],
      ["http://%31%32%37.0.0.1/", "127.0.0.1"],
      ["http://\uFF11\uFF12\uFF17.0.0.1/", "127.0.0.1"],
      ["http://[0:0::1]/", "[::1]"],
      ["http://[::ffff:127.0.0.1]/", "[::ffff:7f00:1]"],
      ["ftp://0x7f.1/", "127.0.0.1"],
    ]) {
      expect(new URL(url).hostname).toBe(host);
      expect(await outcome(url)).toBe(`denied ${host}`);
    }
  });

  test("tabs, line breaks and surrounding spaces are no part of the URL", async () => {
    const url = " \thttp://a.ho\nsts.inv\ralid/p\tath\r\n ";
    expect(new URL(url).href).toBe("http://a.hosts.invalid/path");
    expect(await outcome(url)).toBe(requested("a.hosts.invalid"));
  });
});
