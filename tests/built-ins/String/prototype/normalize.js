describe("String.prototype.normalize", () => {
  test("returns string for NFC form", () => {
    expect("hello".normalize("NFC")).toBe("hello");
  });

  test("defaults to NFC when no argument", () => {
    expect("hello".normalize()).toBe("hello");
  });

  test("accepts all valid forms", () => {
    expect("abc".normalize("NFC")).toBe("abc");
    expect("abc".normalize("NFD")).toBe("abc");
    expect("abc".normalize("NFKC")).toBe("abc");
    expect("abc".normalize("NFKD")).toBe("abc");
  });

  test("normalizes canonical forms", () => {
    expect("e\u0301".normalize("NFC")).toBe("\u00E9");
    expect("\u00E9".normalize("NFD")).toBe("e\u0301");
  });

  test("normalizes compatibility forms", () => {
    expect("\uFB01".normalize("NFKD")).toBe("fi");
    expect("\u212B".normalize("NFKC")).toBe("\u00C5");
  });

  test("recursively decomposes and canonically orders combining marks", () => {
    expect("\u01FA".normalize("NFD")).toBe("A\u030A\u0301");
    expect("q\u0307\u0323".normalize("NFD")).toBe("q\u0323\u0307");
  });

  test("normalizes Hangul algorithmically", () => {
    expect("\uAC01".normalize("NFD")).toBe("\u1100\u1161\u11A8");
    expect("\u1100\u1161\u11A8".normalize("NFC")).toBe("\uAC01");
  });

  test("preserves unpaired UTF-16 surrogates", () => {
    expect("\uD800a\uDC00".normalize("NFKC")).toBe("\uD800a\uDC00");
  });

  test("throws RangeError for invalid form", () => {
    expect(() => "abc".normalize("INVALID")).toThrow(RangeError);
  });

  test("undefined argument defaults to NFC", () => {
    expect("hello".normalize(undefined)).toBe("hello");
  });

  test("composes and orders marks at the end of a long string", () => {
    for (const prefixLen of [4094, 4095, 4096, 4097]) {
      const prefix = "e".repeat(prefixLen);
      expect((prefix + "e\u0301x").normalize("NFC")).toBe(prefix + "\u00E9x");
      expect((prefix + "\u1100\u1161\u11A8x").normalize("NFC")).toBe(prefix + "\uAC01x");
      expect((prefix + "\uAC00\u11A8x").normalize("NFC")).toBe(prefix + "\uAC01x");
      expect((prefix + "\u09C7\u09BEx").normalize("NFC")).toBe(prefix + "\u09CBx");
      expect((prefix + "q\u0307\u0323x").normalize("NFD")).toBe(prefix + "q\u0323\u0307x");
    }
  });

  test("keeps the order of equal combining classes in a long run of marks", () => {
    const input = "a" + "\u0301\u0316".repeat(5000) + "b";
    const expectedNFD = "a" + "\u0316".repeat(5000) + "\u0301".repeat(5000) + "b";
    expect(input.normalize("NFD")).toBe(expectedNFD);
    expect(input.normalize("NFC")).toBe(
      "\u00E1" + "\u0316".repeat(5000) + "\u0301".repeat(4999) + "b"
    );
  });

  test("uses the decompositions and combining classes Unicode 18.0.0 adds", () => {
    // U+209D LATIN SUBSCRIPT SMALL LETTER W is new in 18.0.0, <sub> 0077
    expect("\u209D".normalize("NFKD")).toBe("w");
    expect("\u209D".normalize("NFKC")).toBe("w");
    expect("\u209D".normalize("NFC")).toBe("\u209D");
    // U+1ADE is new in 18.0.0 with combining class 230, so it sorts after U+0316 (220)
    expect("a\u1ADE\u0316".normalize("NFD")).toBe("a\u0316\u1ADE");
  });
});
