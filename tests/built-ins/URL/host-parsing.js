/*---
description: The URL constructor parses hosts as the WHATWG URL Standard's host parser (§3.5) does
features: [URL]
---*/

const throwsTypeError = (input) => {
  expect(() => new URL(input)).toThrow(TypeError);
};

describe("URL constructor host parsing", () => {
  describe("IPv4", () => {
    test("a dotted-decimal address is kept", () => {
      expect(new URL("http://192.168.0.1/").host).toBe("192.168.0.1");
    });

    test("hexadecimal, octal and shortened forms become dotted decimal", () => {
      expect(new URL("http://0x7f.1/").host).toBe("127.0.0.1");
      expect(new URL("http://2130706433/").host).toBe("127.0.0.1");
      expect(new URL("http://0300.0250.0.01/").host).toBe("192.168.0.1");
      expect(new URL("http://192.0x00A80001/").host).toBe("192.168.0.1");
      expect(new URL("http://192.168.257/").host).toBe("192.168.1.1");
      expect(new URL("http://256/").host).toBe("0.0.1.0");
      expect(new URL("http://0xffffffff/").host).toBe("255.255.255.255");
    });

    test("a trailing dot and empty hexadecimal and octal parts are read", () => {
      expect(new URL("http://1.2.3.4./").host).toBe("1.2.3.4");
      expect(new URL("https://0x.0x.0/").host).toBe("0.0.0.0");
      expect(new URL("https://00.00.00.00/").host).toBe("0.0.0.0");
    });

    test("leading zeros of any length are an octal prefix", () => {
      expect(
        new URL("https://0000000000000000000000000000000000000000177.0.0.1/").host,
      ).toBe("127.0.0.1");
    });

    test("percent-encoded digits are decoded before the address is read", () => {
      expect(new URL("http://%30%78%63%30%2e%30%32%35%30.01/").host).toBe(
        "192.168.0.1",
      );
    });

    test("a host whose last label is a number must be a whole address", () => {
      throwsTypeError("http://1.2.3.4.5/");
      throwsTypeError("http://foo.1.2.3.4/");
      throwsTypeError("http://foo.09/");
      throwsTypeError("http://foo.0x4/");
      throwsTypeError("http://foo.0x/");
      throwsTypeError("http://1.2.3.08/");
    });

    test("a part past its range is refused", () => {
      throwsTypeError("http://256.256.256.256/");
      throwsTypeError("http://192.168.0.257/");
      throwsTypeError("http://4294967296/");
      throwsTypeError("http://0x100000000/");
      throwsTypeError("http://0xffffffff1/");
      throwsTypeError("http://18446744073709551616/");
      throwsTypeError("http://0999999999999999999/");
    });

    test("a name that does not end in a number stays a domain", () => {
      expect(new URL("http://1.2.3.4x/").host).toBe("1.2.3.4x");
      expect(new URL("http://0x7f.example/").host).toBe("0x7f.example");
    });

    test("a non-special host is never read as an address", () => {
      expect(new URL("foo://0x7f.1/").host).toBe("0x7f.1");
    });

    test("a file host is read as an address too", () => {
      expect(new URL("file://0x7f.1/p").host).toBe("127.0.0.1");
    });
  });

  describe("IPv6", () => {
    test("the longest run of zero pieces is compressed", () => {
      expect(new URL("http://[0:0:0:0:0:0:0:1]/").host).toBe("[::1]");
      expect(new URL("http://[1:0::]/").host).toBe("[1::]");
      expect(new URL("http://[1:0:0:2:0:0:0:3]/").host).toBe("[1:0:0:2::3]");
      expect(new URL("http://[0:f:0:0:f:f:0:0]/").host).toBe("[0:f::f:f:0:0]");
    });

    test("a single zero piece is not compressed", () => {
      expect(new URL("http://[1:0:2:3:4:5:6:7]/").host).toBe("[1:0:2:3:4:5:6:7]");
    });

    test("pieces are lowercase without leading zeros", () => {
      expect(new URL("http://[2001:0DB8:0000::00FF]/").host).toBe("[2001:db8::ff]");
    });

    test("an embedded IPv4 address becomes two pieces", () => {
      expect(new URL("http://[::127.0.0.1]/").host).toBe("[::7f00:1]");
      expect(new URL("http://[0:0:0:0:0:0:13.1.68.3]/").host).toBe("[::d01:4403]");
      expect(new URL("http://[::ffff:192.168.0.1]/").host).toBe("[::ffff:c0a8:1]");
    });

    test("the port follows the brackets", () => {
      const url = new URL("http://[::1]:8080/");
      expect(url.host).toBe("[::1]:8080");
      expect(url.hostname).toBe("[::1]");
      expect(url.port).toBe("8080");
    });

    test("a non-special host is compressed as well", () => {
      expect(new URL("foo://[1:2:0:0:5:0:0:0]/").host).toBe("[1:2:0:0:5::]");
    });

    test("malformed addresses are refused", () => {
      throwsTypeError("http://[]/");
      throwsTypeError("http://[:]/");
      throwsTypeError("http://[::1/");
      throwsTypeError("http://[1:2:3:4:5:6:7:8:9]/");
      throwsTypeError("http://[0::0::0]/");
      throwsTypeError("http://[0:0:]/");
      throwsTypeError("http://[12345::]/");
      throwsTypeError("http://[google.com]/");
      throwsTypeError("http://[::%31]/");
      throwsTypeError("http://[[::]]/");
      throwsTypeError("foo://[g::]/");
    });

    test("a malformed embedded IPv4 address is refused", () => {
      throwsTypeError("http://[::1.2.3.]/");
      throwsTypeError("http://[::1.2.]/");
      throwsTypeError("http://[::.1.2]/");
      throwsTypeError("http://[::1.2.3.4x]/");
      throwsTypeError("http://[::127.0.0.0.1]/");
      throwsTypeError("http://[::1.2.3.256]/");
      throwsTypeError("http://[::01.2.3.4]/");
      throwsTypeError("http://[0:1:2:3:4:5:6:7.0.0.0.1]/");
    });
  });

  describe("domains", () => {
    test("a domain is percent-decoded and lowercased", () => {
      expect(new URL("http://EX%41MPLE.test/").host).toBe("example.test");
    });

    test("a forbidden domain code point is refused, after percent-decoding too", () => {
      throwsTypeError("http://a%2541/x");
      throwsTypeError("http://EX%2541MPLE.test/");
      throwsTypeError("http://a%252e/");
      throwsTypeError("http://ex%25ample/");
      throwsTypeError("http://a%20b/");
      throwsTypeError("http://a%23b/");
      throwsTypeError("http://a%2fb/");
      throwsTypeError("http://a%3ab/");
      throwsTypeError("http://a%3cb/");
      throwsTypeError("http://a%3eb/");
      throwsTypeError("http://a%3fb/");
      throwsTypeError("http://a%40b/");
      throwsTypeError("http://a%5bb/");
      throwsTypeError("http://a%5cb/");
      throwsTypeError("http://a%5db/");
      throwsTypeError("http://a%5eb/");
      throwsTypeError("http://a%7cb/");
      throwsTypeError("http://ho%01st/");
      throwsTypeError("http://ho%1Fst/");
      throwsTypeError("http://ho%7Fst/");
    });

    test("a forbidden domain code point given directly is refused", () => {
      throwsTypeError("http://a%b/");
      throwsTypeError("http://a^b/");
      throwsTypeError("http://a|b/");
      throwsTypeError("http://a<b/");
      throwsTypeError("http://a\u007fb/");
    });

    test("an opaque host keeps % and percent-encodes C0 controls", () => {
      expect(new URL("foo://a%41/x").host).toBe("a%41");
      expect(new URL("foo://a\u007fb/").host).toBe("a%7Fb");
    });
  });

  describe("IDNA (UTS #46 ToASCII)", () => {
    test("a non-ASCII domain becomes its Punycode form", () => {
      expect(new URL("http://café/").host).toBe("xn--caf-dma");
      expect(new URL("https://faß.ExAmPlE/").host).toBe("xn--fa-hia.example");
      expect(new URL("http://你好你好/").host).toBe("xn--6qqa088eba");
      expect(new URL("http://\u2603.example/").href).toBe("http://xn--n3h.example/");
    });

    test("a percent-encoded domain is decoded before it is mapped", () => {
      expect(new URL("https://%e2%98%83/").host).toBe("xn--n3h");
    });

    test("mapping lowercases, folds width and turns ideographic dots into dots", () => {
      expect(new URL("http://\uff27\uff4f.com/").host).toBe("go.com");
      expect(new URL("http://www.foo\u3002bar.com/").host).toBe("www.foo.bar.com");
      expect(
        new URL("http://\uff10\uff38\uff43\uff10\uff0e\uff10\uff12\uff15\uff10\uff0e\uff10\uff11/").host,
      ).toBe("192.168.0.1");
    });

    test("ignored code points are removed", () => {
      expect(new URL("https://a\u00adb/").host).toBe("ab");
      expect(new URL("https://a%C2%ADb/").host).toBe("ab");
      expect(new URL("http://GOO\u200b\u2060\ufeffgoo.com/").host).toBe("googoo.com");
    });

    test("an ASCII domain is lowercased whatever its labels hold", () => {
      expect(new URL("http://xn--a/").host).toBe("xn--a");
      expect(new URL("http://-x.XN--zca/").host).toBe("-x.xn--zca");
    });

    test("a domain mixing Punycode and Unicode labels validates the Punycode", () => {
      expect(new URL("http://xn--zca.\u00df/").host).toBe("xn--zca.xn--zca");
      throwsTypeError("http://xn--a.\u00df/");
      throwsTypeError("http://xn---9ca.\u00e9/");
    });

    test("a domain that IDNA refuses is refused", () => {
      throwsTypeError("https://\ufffd/");
      throwsTypeError("https://%EF%BF%BD/");
      throwsTypeError("https://example.com%80/");
      throwsTypeError("http://\ufdd0zyx.com/");
      throwsTypeError("https://\u00ad/");
      throwsTypeError("http://GOO\u00a0\u3000goo.com/");
      throwsTypeError("http://a\u200cb/");
      throwsTypeError("http://\u064aa/");
    });

    test("a mapping that yields a forbidden domain code point is refused", () => {
      throwsTypeError("http://\uff05\uff14\uff11.com/");
      throwsTypeError("http://example.com\uff0ffoo/");
      throwsTypeError("http://www.lookout.net\uff1a80/");
    });

    test("a file host goes through IDNA too", () => {
      expect(new URL("file://a\u00adb/p").host).toBe("ab");
      throwsTypeError("file://\u00ad/p");
    });

    test("a non-special host is not mapped", () => {
      expect(new URL("foo://caf\u00e9/").host).toBe("caf%C3%A9");
    });
  });

  describe("an empty host", () => {
    test("before a port is refused, whatever the scheme", () => {
      throwsTypeError("http://:80/");
      throwsTypeError("foo://:80/");
      throwsTypeError("foo://:/");
      throwsTypeError("foo://user@:80/");
    });

    test("is a non-special URL's empty host", () => {
      expect(new URL("foo:///x").host).toBe("");
    });
  });
});
