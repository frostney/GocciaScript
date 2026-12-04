// The Encoding Standard's legacy multi-byte decoders (gb18030 and GBK, Big5, EUC-JP, ISO-2022-JP, Shift_JIS,
// EUC-KR). The code points are those the standard's indexes give the bytes.

const bytes = (...b) => new Uint8Array(b);
const decode = (label, b, options) => new TextDecoder(label, options).decode(b);

describe("TextDecoder with a legacy multi-byte encoding", () => {
  test("every label names its encoding, lowercased", () => {
    const names = {
      gbk: "gbk", "x-gbk": "gbk", gb2312: "gbk", chinese: "gbk",
      gb18030: "gb18030",
      big5: "big5", "big5-hkscs": "big5", "x-x-big5": "big5",
      "euc-jp": "euc-jp", cseucpkdfmtjapanese: "euc-jp",
      "iso-2022-jp": "iso-2022-jp", csiso2022jp: "iso-2022-jp",
      shift_jis: "shift_jis", sjis: "shift_jis", "windows-31j": "shift_jis", ms932: "shift_jis",
      "euc-kr": "euc-kr", korean: "euc-kr", "windows-949": "euc-kr",
    };
    for (const [label, name] of Object.entries(names)) {
      expect(new TextDecoder(label).encoding).toBe(name);
      expect(new TextDecoder(` ${label.toUpperCase()}\n`).encoding).toBe(name);
    }
  });

  test("the replacement encoding's labels are still refused", () => {
    expect(() => new TextDecoder("iso-2022-kr")).toThrow(RangeError);
    expect(() => new TextDecoder("hz-gb-2312")).toThrow(RangeError);
  });

  test("ASCII bytes decode to themselves, byte 0 included, and no byte order mark is stripped", () => {
    for (const label of ["gbk", "gb18030", "big5", "euc-jp", "shift_jis", "euc-kr"]) {
      expect(decode(label, bytes(0, 0x41, 0x7f))).toBe("\0A\x7f");
    }
    expect(decode("iso-2022-jp", bytes(0, 0x41))).toBe("\0A");
    expect(decode("gb18030", bytes(0xef, 0xbb, 0xbf))).not.toBe("");
  });
});

describe("gb18030 and GBK", () => {
  test("decode two-byte sequences from index gb18030", () => {
    expect(decode("gb18030", bytes(0x81, 0x40))).toBe("丂");
    expect(decode("gbk", bytes(0x81, 0x41))).toBe("丄");
    // 0xA3 0xA0 is U+3000, as deployed content has it
    expect(decode("gbk", bytes(0xa3, 0xa0))).toBe("　");
    expect(decode("gb18030", bytes(0x80))).toBe("€");
  });

  test("decode four-byte sequences from index gb18030 ranges", () => {
    expect(decode("gb18030", bytes(0x81, 0x30, 0x81, 0x30))).toBe("\u0080");
    expect(decode("gb18030", bytes(0x81, 0x35, 0xf4, 0x37))).toBe("");
    expect(decode("gb18030", bytes(0x84, 0x31, 0xa4, 0x39))).toBe("￿");
    expect(decode("gbk", bytes(0x90, 0x30, 0x81, 0x30))).toBe("\u{10000}");
    expect(decode("gb18030", bytes(0xe3, 0x32, 0x9a, 0x35))).toBe("\u{10FFFF}");
  });

  test("a four-byte pointer outside the ranges is an error", () => {
    expect(decode("gb18030", bytes(0x84, 0x31, 0xa5, 0x30))).toBe("�");
    expect(decode("gb18030", bytes(0xe3, 0x32, 0x9a, 0x36))).toBe("�");
  });

  test("an error restores the bytes the standard restores", () => {
    // a second byte that is not a digit: the ASCII byte is decoded again
    expect(decode("gb18030", bytes(0x81, 0x7f, 0x41))).toBe("�\x7fA");
    // a third byte out of range: the second byte and it are decoded again
    expect(decode("gb18030", bytes(0x81, 0x30, 0x41))).toBe("�0A");
    // a fourth byte that is not a digit: the second, third and fourth are decoded again
    expect(decode("gb18030", bytes(0x81, 0x30, 0x81, 0x41))).toBe("�0丄");
    expect(decode("gb18030", bytes(0xff))).toBe("�");
  });

  test("an incomplete sequence at the end is one error", () => {
    expect(decode("gb18030", bytes(0x41, 0x81))).toBe("A�");
    expect(decode("gb18030", bytes(0x81, 0x30, 0x81))).toBe("�");
  });
});

describe("Big5", () => {
  test("decodes from index Big5, plane 2 included", () => {
    expect(decode("big5", bytes(0x87, 0x40))).toBe("䏰");
    expect(decode("big5", bytes(0x87, 0x45))).toBe("\u{27267}");
    expect(decode("big5", bytes(0xa4, 0x40))).toBe("一");
  });

  test("four pointers decode to two code points", () => {
    expect(decode("big5", bytes(0x88, 0x62, 0x88, 0x64))).toBe("Ê̄Ê̌");
    expect(decode("big5", bytes(0x88, 0xa3, 0x88, 0xa5))).toBe("ê̄ê̌");
  });

  test("a pointer with no code point is an error, and an ASCII trail byte is decoded again", () => {
    expect(decode("big5", bytes(0x81, 0x40))).toBe("�@");
    expect(decode("big5", bytes(0x81, 0xa1))).toBe("�");
    expect(decode("big5", bytes(0x80))).toBe("�");
  });
});

describe("EUC-JP", () => {
  test("decodes JIS X 0208, half-width katakana and JIS X 0212", () => {
    expect(decode("euc-jp", bytes(0xa4, 0xa2))).toBe("あ");
    expect(decode("euc-jp", bytes(0x8e, 0xa1))).toBe("｡");
    expect(decode("euc-jp", bytes(0x8f, 0xa2, 0xaf))).toBe("˘");
  });

  test("an error after 0x8F leaves JIS X 0208 for the next sequence", () => {
    expect(decode("euc-jp", bytes(0x8f, 0xa2, 0x41, 0xa4, 0xa2))).toBe("�Aあ");
  });

  test("a 0x8E lead followed by a byte outside A1-DF is an error", () => {
    expect(decode("euc-jp", bytes(0x8e, 0xe0))).toBe("�");
    expect(decode("euc-jp", bytes(0x8e, 0x41))).toBe("�A");
  });
});

describe("ISO-2022-JP", () => {
  const ESC = 0x1b;

  test("switches between ASCII, JIS X 0208, Roman and katakana", () => {
    expect(decode("iso-2022-jp", bytes(ESC, 0x24, 0x42, 0x24, 0x22, ESC, 0x28, 0x42, 0x41))).toBe("あA");
    expect(decode("iso-2022-jp", bytes(ESC, 0x24, 0x40, 0x24, 0x22))).toBe("あ");
    expect(decode("iso-2022-jp", bytes(ESC, 0x28, 0x4a, 0x5c, 0x7e, 0x41))).toBe("¥‾A");
    expect(decode("iso-2022-jp", bytes(ESC, 0x28, 0x49, 0x21, 0x5f))).toBe("｡ﾟ");
  });

  test("an escape straight after another is an error", () => {
    expect(decode("iso-2022-jp", bytes(ESC, 0x28, 0x42, ESC, 0x28, 0x42, 0x41))).toBe("�A");
  });

  test("an unknown escape is an error and its bytes decode again", () => {
    expect(decode("iso-2022-jp", bytes(ESC, 0x41))).toBe("�A");
    expect(decode("iso-2022-jp", bytes(ESC, 0x28, 0x41))).toBe("�(A");
    expect(decode("iso-2022-jp", bytes(ESC))).toBe("�");
    expect(decode("iso-2022-jp", bytes(ESC, 0x24))).toBe("�$");
  });

  test("SO, SI and bytes above 0x7F are errors", () => {
    expect(decode("iso-2022-jp", bytes(0x0e, 0x0f, 0x80))).toBe("���");
  });

  test("an input that ends in the middle of a JIS X 0208 character is an error", () => {
    expect(decode("iso-2022-jp", bytes(ESC, 0x24, 0x42, 0x24))).toBe("�");
  });
});

describe("Shift_JIS", () => {
  test("decodes JIS X 0208, half-width katakana, 0x80 and the EUDC range", () => {
    expect(decode("shift_jis", bytes(0x82, 0xa0))).toBe("あ");
    expect(decode("shift_jis", bytes(0xa1, 0xdf))).toBe("｡ﾟ");
    expect(decode("shift_jis", bytes(0x80))).toBe("\u0080");
    expect(decode("shift_jis", bytes(0xf0, 0x40))).toBe("");
  });

  test("a byte that cannot lead is an error", () => {
    expect(decode("shift_jis", bytes(0xa0, 0xfd, 0xff))).toBe("���");
    expect(decode("shift_jis", bytes(0x82, 0x20))).toBe("� ");
  });
});

describe("EUC-KR", () => {
  test("decodes from index EUC-KR", () => {
    expect(decode("euc-kr", bytes(0xb0, 0xa1))).toBe("가");
  });

  test("a trail byte below 0x41 is an error and decodes again", () => {
    expect(decode("euc-kr", bytes(0xb0, 0x30))).toBe("�0");
    expect(decode("euc-kr", bytes(0x80, 0xff))).toBe("��");
  });
});

describe("TextDecoder streaming with a legacy multi-byte encoding", () => {
  const cases = [
    ["gb18030", [0x81, 0x30, 0x81, 0x30], "\u0080"],
    ["gbk", [0x81, 0x40], "丂"],
    ["big5", [0x88, 0x62], "Ê̄"],
    ["euc-jp", [0x8f, 0xa2, 0xaf], "˘"],
    ["iso-2022-jp", [0x1b, 0x24, 0x42, 0x24, 0x22], "あ"],
    ["shift_jis", [0x82, 0xa0], "あ"],
    ["euc-kr", [0xb0, 0xa1], "가"],
  ];

  test("a sequence split across calls decodes as one, wherever it is split", () => {
    for (const [label, seq, text] of cases) {
      for (const at of Array.from({ length: seq.length - 1 }, (_, k) => k + 1)) {
        const d = new TextDecoder(label);
        const first = d.decode(new Uint8Array(seq.slice(0, at)), { stream: true });
        const rest = d.decode(new Uint8Array(seq.slice(at)));
        expect(first + rest).toBe(text);
      }
    }
  });

  test("byte by byte, the decoder keeps its state", () => {
    for (const [label, seq, text] of cases) {
      const d = new TextDecoder(label);
      let out = "";
      for (const b of seq) out += d.decode(new Uint8Array([b]), { stream: true });
      out += d.decode();
      expect(out).toBe(text);
    }
  });

  test("a gb18030 error in a later call restores bytes an earlier call read", () => {
    const d = new TextDecoder("gb18030");
    expect(d.decode(bytes(0x81, 0x30, 0x81), { stream: true })).toBe("");
    expect(d.decode(bytes(0x41))).toBe("�0丄");
  });

  test("ISO-2022-JP keeps its mode across calls until the stream ends", () => {
    const d = new TextDecoder("iso-2022-jp");
    expect(d.decode(bytes(0x1b, 0x24, 0x42), { stream: true })).toBe("");
    expect(d.decode(bytes(0x24, 0x22), { stream: true })).toBe("あ");
    expect(d.decode(bytes(0x24, 0x22))).toBe("あ");
    // the stream ended: the next decode starts in ASCII
    expect(d.decode(bytes(0x24, 0x22))).toBe("$\"");
  });

  test("a stream that ends in the middle of a sequence is one error", () => {
    const d = new TextDecoder("shift_jis");
    expect(d.decode(bytes(0x82), { stream: true })).toBe("");
    expect(d.decode()).toBe("�");
    expect(d.decode(bytes(0x41))).toBe("A");
  });
});

describe("fatal TextDecoder with a legacy multi-byte encoding", () => {
  test("throws a TypeError at an error, and decodes well-formed input", () => {
    for (const [label, bad] of [
      ["gb18030", [0x81, 0x30, 0x41]], ["gbk", [0xff]], ["big5", [0x81, 0x40]], ["euc-jp", [0x8e, 0x41]],
      ["iso-2022-jp", [0x0e]], ["shift_jis", [0x82]], ["euc-kr", [0xb0, 0x30]],
    ]) {
      const d = new TextDecoder(label, { fatal: true });
      expect(() => d.decode(new Uint8Array(bad))).toThrow(TypeError);
      expect(d.decode(bytes(0x41))).toBe("A");
    }
  });

  test("a fatal error resets a streaming decoder", () => {
    const d = new TextDecoder("iso-2022-jp", { fatal: true });
    expect(d.decode(bytes(0x1b, 0x24, 0x42), { stream: true })).toBe("");
    expect(() => d.decode(bytes(0x0e), { stream: true })).toThrow(TypeError);
    expect(d.decode(bytes(0x24, 0x22))).toBe("$\"");
  });

  test("decodes a SharedArrayBuffer's bytes", () => {
    const sab = new SharedArrayBuffer(2);
    new Uint8Array(sab).set([0xb0, 0xa1]);
    expect(new TextDecoder("euc-kr", { fatal: true }).decode(sab)).toBe("가");
  });
});
