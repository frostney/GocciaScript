/*---
description: URL constructor with absolute and relative URLs
features: [URL]
---*/

describe("URL constructor", () => {
  test("basic absolute URL normalizes href", () => {
    const url = new URL("https://example.com");
    expect(url.href).toBe("https://example.com/");
  });

  test("URL with all components", () => {
    const url = new URL("https://user:pass@example.com:8080/path?q=1#hash");
    expect(url.protocol).toBe("https:");
    expect(url.username).toBe("user");
    expect(url.password).toBe("pass");
    expect(url.hostname).toBe("example.com");
    expect(url.port).toBe("8080");
    expect(url.pathname).toBe("/path");
    expect(url.search).toBe("?q=1");
    expect(url.hash).toBe("#hash");
  });

  test("relative URL with string base", () => {
    const url = new URL("/path", "https://example.com");
    expect(url.href).toBe("https://example.com/path");
  });

  test("relative URL with base URL object", () => {
    const base = new URL("https://example.com/foo/baz");
    const url = new URL("../bar", base);
    expect(url.href).toBe("https://example.com/bar");
  });

  test("relative path resolves against base", () => {
    const url = new URL("page.html", "https://example.com/dir/");
    expect(url.href).toBe("https://example.com/dir/page.html");
  });

  test("throws TypeError for invalid URL without base", () => {
    expect(() => new URL("not-a-url")).toThrow(TypeError);
  });

  test("throws TypeError for invalid base", () => {
    expect(() => new URL("/path", "not-valid")).toThrow(TypeError);
  });

  test("throws TypeError with no arguments", () => {
    expect(() => new URL()).toThrow(TypeError);
  });

  test("URL preserves trailing slash", () => {
    const url = new URL("https://example.com/path/");
    expect(url.pathname).toBe("/path/");
  });

  test("URL without path gets slash added", () => {
    const url = new URL("https://example.com");
    expect(url.pathname).toBe("/");
  });

  test("non-ASCII path, query and fragment are percent-encoded as UTF-8", () => {
    const url = new URL("http://h/café/../x?q=é#é");
    expect(url.href).toBe("http://h/x?q=%C3%A9#%C3%A9");
    expect(new URL("http://h/café").pathname).toBe("/caf%C3%A9");
  });

  test("a code point past U+00FF encodes as its UTF-8 bytes instead of failing", () => {
    expect(new URL("http://h/Ā").pathname).toBe("/%C4%80");
    expect(new URL("http://h/€?€#€").href).toBe(
      "http://h/%E2%82%AC?%E2%82%AC#%E2%82%AC",
    );
  });

  test("a surrogate pair is one code point and a lone surrogate is U+FFFD", () => {
    expect(new URL("http://h/\u{1F600}?\u{1F600}#\u{1F600}").href).toBe(
      "http://h/%F0%9F%98%80?%F0%9F%98%80#%F0%9F%98%80",
    );
    expect(new URL("http://h/\ud800").pathname).toBe("/%EF%BF%BD");
    expect(new URL("http://h/a\udc00b?\ud800#\ud800\ud800").href).toBe(
      "http://h/a%EF%BF%BDb?%EF%BF%BD#%EF%BF%BD%EF%BF%BD",
    );
  });

  test("a code point whose low byte is a delimiter is not a delimiter", () => {
    // U+012F, U+013F, U+0123 and U+015C have the low bytes of / ? # and \.
    const url = new URL("http://h/aįbĿcģdŜe");
    expect(url.pathname).toBe("/a%C4%AFb%C4%BFc%C4%A3d%C5%9Ce");
    expect(url.search).toBe("");
    expect(url.hash).toBe("");
  });

  test("userinfo is percent-encoded as UTF-8", () => {
    const url = new URL("http://üser:päss\u{1F600}@h/");
    expect(url.username).toBe("%C3%BCser");
    expect(url.password).toBe("p%C3%A4ss%F0%9F%98%80");
    expect(url.href).toBe("http://%C3%BCser:p%C3%A4ss%F0%9F%98%80@h/");
  });

  test("an opaque path and a non-special query are percent-encoded as UTF-8", () => {
    expect(new URL("foo:é?é#é").href).toBe("foo:%C3%A9?%C3%A9#%C3%A9");
    expect(new URL("foo://h/é?é").href).toBe("foo://h/%C3%A9?%C3%A9");
  });

  test("a non-special host is percent-encoded as UTF-8", () => {
    expect(new URL("foo://café/x").href).toBe("foo://caf%C3%A9/x");
  });

  test("a relative reference with non-ASCII resolves against its base", () => {
    expect(new URL("../é?é#é", "http://h/a/b/c").href).toBe(
      "http://h/a/%C3%A9?%C3%A9#%C3%A9",
    );
  });

  test("already-encoded input is not encoded twice", () => {
    expect(new URL("http://h/%C3%A9?%C3%A9#%C3%A9").href).toBe("http://h/%C3%A9?%C3%A9#%C3%A9");
  });

  test("the query's searchParams read it back as UTF-8", () => {
    expect(new URL("http://h/?q=é€").searchParams.get("q")).toBe("é€");
  });

  test("a relative reference that starts with a drive letter replaces a file: base's path", () => {
    expect(new URL("C|/foo/bar", "file:///tmp/mock/path").href).toBe("file:///C:/foo/bar");
    expect(new URL("file:c:\\foo\\bar.html", "file:///tmp/mock/path").href).toBe(
      "file:///c:/foo/bar.html",
    );
    expect(new URL("C|", "file://host/dir/file").href).toBe("file://host/C:");
    expect(new URL("file:C:/", "file://host/").href).toBe("file://host/C:/");
  });

  test("an absolute path with its own drive letter does not keep the base's", () => {
    expect(new URL("/c:/foo/bar", "file:///c:/baz/qux").href).toBe("file:///c:/foo/bar");
    expect(new URL("/c|/foo/bar", "file:///c:/baz/qux").href).toBe("file:///c:/foo/bar");
    expect(new URL("/foo/bar", "file:///c:/baz/qux").href).toBe("file:///c:/foo/bar");
  });

  test("an opaque path keeps spaces and percent-encodes only C0 controls and non-ASCII", () => {
    expect(new URL("javascript:alert(\t 1 \n\r)").href).toBe("javascript:alert( 1 )");
    expect(new URL("lolscheme:x x#x x").href).toBe("lolscheme:x x#x%20x");
    expect(new URL('javascript:alert(" \u0001 \u03b2 ")').href).toBe(
      'javascript:alert(" %01 %CE%B2 ")',
    );
    expect(new URL("non-special:a<b>`{}^\"").href).toBe('non-special:a<b>`{}^"');
  });

  test("an opaque path's space before a query or fragment is percent-encoded", () => {
    expect(new URL("non-special:opaque  ?hi").href).toBe("non-special:opaque %20?hi");
    expect(new URL("non-special:opaque  #hi").href).toBe("non-special:opaque %20#hi");
    expect(new URL("non-special:opaque  x?hi").href).toBe("non-special:opaque  x?hi");
  });

  test("a path percent-encodes ^", () => {
    expect(new URL("http://h/a^b").pathname).toBe("/a%5Eb");
    expect(new URL("foo://h/a^b").pathname).toBe("/a%5Eb");
  });

  test("U+0000 is a code point of the input, not its end", () => {
    expect(new URL("https://x/\u0000y").href).toBe("https://x/%00y");
    expect(new URL("https://x/?\u0000y").href).toBe("https://x/?%00y");
    expect(new URL("https://x/#\u0000y").href).toBe("https://x/#%00y");
    expect(new URL("foo:\u0000y").href).toBe("foo:%00y");
    expect(new URL("http://u\u0000v@h/").username).toBe("u%00v");
  });

  test("U+0000 in a host is a forbidden host code point", () => {
    expect(() => new URL("http://a\u0000b/")).toThrow(TypeError);
    expect(() => new URL("foo://a\u0000b/")).toThrow(TypeError);
    expect(() => new URL("http://[::\u0000]/")).toThrow(TypeError);
    expect(() => new URL("foo://[::\u0000]/")).toThrow(TypeError);
    expect(() => new URL("file://[::\u0000]/")).toThrow(TypeError);
  });

  test("a U+0000 at either end is removed with the other C0 controls", () => {
    expect(new URL("https://x/a\u0000").href).toBe("https://x/a");
    expect(new URL("http://x\u0000").href).toBe("http://x/");
    expect(new URL("\u0000http://x/").href).toBe("http://x/");
  });

  test("leading and trailing C0 controls and spaces are removed", () => {
    expect(new URL("\u0000\u001b\u0004\u0012 http://example.com/\u001f \r ").href).toBe(
      "http://example.com/",
    );
    expect(new URL("\u000c http://h/\u0001").href).toBe("http://h/");
  });

  test("U+007F DELETE and controls past U+0020 are not removed from the ends", () => {
    expect(() => new URL("\u007fhttp://h/")).toThrow(TypeError);
    expect(new URL("http://h/\u007f").pathname).toBe("/%7F");
    expect(new URL("http://h/\u0085").pathname).toBe("/%C2%85");
  });

  test("removing tabs and newlines does not join two unpaired surrogates", () => {
    expect(new URL("http://h/\ud83d\t\ude00").pathname).toBe("/%EF%BF%BD%EF%BF%BD");
    expect(new URL("http://h/?\ud83d\n\ude00").search).toBe("?%EF%BF%BD%EF%BF%BD");
  });

  test("a long path percent-encodes each non-ASCII character", () => {
    const url = new URL(`http://example.com/${"\u20ac".repeat(2000)}`);
    expect(url.pathname).toBe(`/${"%E2%82%AC".repeat(2000)}`);
  });

  test("a long query percent-encodes each non-ASCII character", () => {
    const url = new URL(`http://example.com/?${"\u20ac".repeat(2000)}`);
    expect(url.search).toBe(`?${"%E2%82%AC".repeat(2000)}`);
  });

  test("a long fragment percent-encodes each non-ASCII character", () => {
    const url = new URL(`http://example.com/#${"\u20ac".repeat(2000)}`);
    expect(url.hash).toBe(`#${"%E2%82%AC".repeat(2000)}`);
  });

  test("a long opaque path percent-encodes each non-ASCII character", () => {
    const url = new URL(`data:text/plain,${"\u20ac".repeat(2000)}`);
    expect(url.pathname).toBe(`text/plain,${"%E2%82%AC".repeat(2000)}`);
  });

  test("long userinfo with several @ signs keeps the last as the separator and percent-encodes the others", () => {
    const user = "\u20ac".repeat(500);
    const encoded = "%E2%82%AC".repeat(500);
    const withMultipleAt = new URL(`http://${user}@mid:${user}@example.com/`);
    expect(withMultipleAt.username).toBe(`${encoded}%40mid`);
    expect(withMultipleAt.password).toBe(encoded);
  });

  test("a thousand tabs and newlines in a path are all removed", () => {
    const withTabs = new URL(`http://example.com/${"\ta\nb\r".repeat(1000)}`);
    expect(withTabs.pathname).toBe(`/${"ab".repeat(1000)}`);
  });

  test("a thousand path segments serialize in order", () => {
    const manySegments = new URL(`http://example.com${"/a".repeat(1000)}`);
    expect(manySegments.pathname).toBe("/a".repeat(1000));
  });
});

describe("URL's operations, as Web IDL defines them", () => {
  test("Object.keys lists the prototype's members in the order they are defined", () => {
    expect(Object.keys(URL.prototype)).toEqual(["href", "origin", "protocol", "username", "password", "host", "hostname", "port", "pathname", "search", "searchParams", "hash", "toString", "toJSON"]);
  });

  test("Object.keys lists the static operations in the order they are defined", () => {
    expect(Object.keys(URL)).toEqual(["canParse", "parse"]);
  });

  test("constructor and its symbol-keyed members stay not enumerable", () => {
    expect(URL.prototype.propertyIsEnumerable("constructor")).toBe(false);
    expect(URL.prototype.propertyIsEnumerable(Symbol.toStringTag)).toBe(false);
  });
});

describe("URL constructor's argument conversion (Web IDL USVString)", () => {
  test("a Symbol url or base is a TypeError, a wrapped Symbol too", () => {
    expect(() => new URL(Symbol("x"), "https://example.com/")).toThrow(TypeError);
    expect(() => new URL(Object(Symbol("x")), "https://example.com/")).toThrow(TypeError);
    expect(() => new URL("a", Symbol("b"))).toThrow(TypeError);
    expect(() => new URL("a", Symbol("b"))).toThrow("Cannot convert a Symbol value to a string");
    expect(() => new URL(Symbol("x"), "https://example.com/")).toThrow("Cannot convert a Symbol value to a string");
    expect(() => new URL("https://example.com/", Object(Symbol("b")))).toThrow(TypeError);
  });

  test("url converts before base, once each, through toString", () => {
    const log = [];
    const arg = (name, s) => ({ toString() { log.push(name); return s; }, valueOf() { log.push(name + ".valueOf"); return "x"; } });
    expect(new URL(arg("url", "p"), arg("base", "https://example.com/a/")).href).toBe("https://example.com/a/p");
    expect(log).toEqual(["url", "base"]);
  });

  test("an error from url's conversion wins over base's, and base is not converted", () => {
    const log = [];
    expect(() => new URL({ toString() { throw new RangeError("url"); } }, { toString() { log.push("base"); return "x"; } })).toThrow(RangeError);
    expect(log).toEqual([]);
  });

  test("other values convert as ToString does", () => {
    expect(new URL(null, "https://example.com/").href).toBe("https://example.com/null");
    expect(new URL(12n, "https://example.com/").href).toBe("https://example.com/12");
    expect(new URL("\uD800", "https://example.com/").href).toBe("https://example.com/%EF%BF%BD");
  });
});
