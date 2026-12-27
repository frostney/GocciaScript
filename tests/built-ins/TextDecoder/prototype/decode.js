describe("TextDecoder.prototype.decode", () => {
  test("is an enumerable, writable, configurable method", () => {
    const desc = Object.getOwnPropertyDescriptor(TextDecoder.prototype, "decode");
    expect(typeof desc.value).toBe("function");
    expect(desc.enumerable).toBe(true);
    expect(desc.writable).toBe(true);
    expect(desc.configurable).toBe(true);
    expect(desc.value.name).toBe("decode");
    expect(desc.value.length).toBe(0);
  });

  test("is not an own property of an instance", () => {
    expect(Object.hasOwn(new TextDecoder(), "decode")).toBe(false);
  });

  const dec = new TextDecoder();

  test("returns empty string when called with no arguments", () => {
    expect(dec.decode()).toBe("");
  });

  test("returns empty string for undefined input", () => {
    expect(dec.decode(undefined)).toBe("");
  });

  test("decodes an empty Uint8Array to an empty string", () => {
    expect(dec.decode(new Uint8Array(0))).toBe("");
  });

  test("decodes ASCII bytes from a Uint8Array", () => {
    const bytes = new Uint8Array([72, 101, 108, 108, 111]); // Hello
    expect(dec.decode(bytes)).toBe("Hello");
  });

  test("decodes a 2-byte UTF-8 sequence (é, U+00E9)", () => {
    const bytes = new Uint8Array([0xC3, 0xA9]);
    expect(dec.decode(bytes)).toBe("\u00E9");
  });

  test("decodes a 3-byte UTF-8 sequence (中, U+4E2D)", () => {
    const bytes = new Uint8Array([0xE4, 0xB8, 0xAD]);
    expect(dec.decode(bytes)).toBe("\u4E2D");
  });

  test("decodes a 4-byte UTF-8 sequence (😀, U+1F600)", () => {
    const bytes = new Uint8Array([0xF0, 0x9F, 0x98, 0x80]);
    expect(dec.decode(bytes)).toBe("\uD83D\uDE00");
  });

  test("decodes a mixed ASCII and multibyte string", () => {
    const bytes = new Uint8Array([97, 0xC3, 0xA9, 98]); // a + é + b
    expect(dec.decode(bytes)).toBe("a\u00E9b");
  });

  test("decodes an ArrayBuffer directly", () => {
    const buf = new ArrayBuffer(5);
    const view = new Uint8Array(buf);
    view[0] = 72; view[1] = 101; view[2] = 108; view[3] = 108; view[4] = 111;
    expect(dec.decode(buf)).toBe("Hello");
  });

  test("strips UTF-8 BOM (EF BB BF) by default", () => {
    const bytes = new Uint8Array([0xEF, 0xBB, 0xBF, 72, 105]); // BOM + Hi
    expect(dec.decode(bytes)).toBe("Hi");
  });

  test("preserves BOM when ignoreBOM is true", () => {
    const decIgnore = new TextDecoder("utf-8", { ignoreBOM: true });
    const bytes = new Uint8Array([0xEF, 0xBB, 0xBF, 72, 105]); // BOM + Hi
    // BOM decoded as U+FEFF
    expect(decIgnore.decode(bytes)).toBe("\uFEFFHi");
  });

  test("decodes a null byte (U+0000)", () => {
    const bytes = new Uint8Array([0x00]);
    expect(dec.decode(bytes)).toBe("\u0000");
  });

  test("non-fatal mode replaces 0xFF with U+FFFD", () => {
    // Per WHATWG Encoding §4.1: ill-formed bytes become U+FFFD.
    expect(dec.decode(new Uint8Array([0xFF]))).toBe("\uFFFD");
  });

  test("non-fatal mode replaces truncated 2-byte sequence with U+FFFD", () => {
    expect(dec.decode(new Uint8Array([0xC3]))).toBe("\uFFFD");
  });

  test("non-fatal mode replaces surrogate bytes (ED A0 80) with three U+FFFDs", () => {
    // ED is rejected at its second byte (A0 > 9F for the ED leading byte);
    // then A0 and 80 are orphaned continuation bytes → three replacements.
    // Matches WHATWG spec and browser behaviour.
    expect(dec.decode(new Uint8Array([0xED, 0xA0, 0x80]))).toBe("\uFFFD\uFFFD\uFFFD");
  });

  test("non-fatal mode preserves valid sequences between invalid bytes", () => {
    // 'H' (0x48) + invalid 0xFF + 'i' (0x69) → H + U+FFFD + i
    expect(dec.decode(new Uint8Array([0x48, 0xFF, 0x69]))).toBe("H\uFFFDi");
  });

  test("fatal mode throws TypeError for invalid UTF-8 byte sequence", () => {
    const fatalDec = new TextDecoder("utf-8", { fatal: true });
    const bad = new Uint8Array([0xFF]); // invalid leading byte
    expect(() => fatalDec.decode(bad)).toThrow(TypeError);
  });

  test("fatal mode throws TypeError for truncated multi-byte sequence", () => {
    const fatalDec = new TextDecoder("utf-8", { fatal: true });
    const bad = new Uint8Array([0xC3]); // 2-byte start with no continuation
    expect(() => fatalDec.decode(bad)).toThrow(TypeError);
  });

  test("fatal mode rejects overlong 3-byte sequence (E0 80 80)", () => {
    // E0 must be followed by A0-BF; 80 is overlong.
    const fatalDec = new TextDecoder("utf-8", { fatal: true });
    expect(() => fatalDec.decode(new Uint8Array([0xE0, 0x80, 0x80]))).toThrow(TypeError);
  });

  test("fatal mode rejects UTF-16 surrogate pair (ED A0 80 = U+D800)", () => {
    const fatalDec = new TextDecoder("utf-8", { fatal: true });
    expect(() => fatalDec.decode(new Uint8Array([0xED, 0xA0, 0x80]))).toThrow(TypeError);
  });

  test("fatal mode rejects overlong 4-byte sequence (F0 80 80 80)", () => {
    // F0 must be followed by 90-BF; 80 is overlong.
    const fatalDec = new TextDecoder("utf-8", { fatal: true });
    expect(() => fatalDec.decode(new Uint8Array([0xF0, 0x80, 0x80, 0x80]))).toThrow(TypeError);
  });

  test("fatal mode rejects code point above U+10FFFF (F4 90 80 80)", () => {
    // F4 must be followed by 80-8F; 90 exceeds U+10FFFF.
    const fatalDec = new TextDecoder("utf-8", { fatal: true });
    expect(() => fatalDec.decode(new Uint8Array([0xF4, 0x90, 0x80, 0x80]))).toThrow(TypeError);
  });

  test("fatal mode accepts valid UTF-8 without throwing", () => {
    const fatalDec = new TextDecoder("utf-8", { fatal: true });
    const bytes = new Uint8Array([72, 101, 108, 108, 111]);
    expect(fatalDec.decode(bytes)).toBe("Hello");
  });

  test("throws TypeError for non-buffer-source input", () => {
    expect(() => dec.decode("not a buffer")).toThrow(TypeError);
  });

  test("decodes a typed array backed by an offset into a shared buffer", () => {
    const buf = new ArrayBuffer(6);
    const view = new Uint8Array(buf);
    view[0] = 0; view[1] = 72; view[2] = 105; // 0, H, i
    const slice = new Uint8Array(buf, 1, 2); // H, i
    expect(dec.decode(slice)).toBe("Hi");
  });

  test("decodes Int8Array containing ASCII bytes", () => {
    const bytes = new Int8Array([72, 101, 108, 108, 111]); // Hello
    expect(dec.decode(bytes)).toBe("Hello");
  });

  // Web IDL §3.2.26: decode's input is an AllowSharedBufferSource without
  // [AllowResizable], so a resizable ArrayBuffer, a growable
  // SharedArrayBuffer and every view of one are a TypeError, whatever has
  // happened to the buffer since it was created.
  const hiBang = (buffer) => {
    new Uint8Array(buffer).set([104, 105, 33, 33]);
    return buffer;
  };
  const resizable = () => hiBang(new ArrayBuffer(4, { maxByteLength: 16 }));
  const growable = () => hiBang(new SharedArrayBuffer(4, { maxByteLength: 16 }));

  test("throws TypeError for a Uint8Array over a resizable ArrayBuffer", () => {
    expect(() => dec.decode(new Uint8Array(resizable()))).toThrow(TypeError);
  });

  test("throws TypeError for a fixed-length view of a resizable ArrayBuffer", () => {
    expect(() => dec.decode(new Uint8Array(resizable(), 0, 2))).toThrow(TypeError);
  });

  test("throws TypeError for a resizable ArrayBuffer itself", () => {
    expect(() => dec.decode(resizable())).toThrow(TypeError);
  });

  test("throws TypeError for a DataView over a resizable ArrayBuffer", () => {
    expect(() => dec.decode(new DataView(resizable()))).toThrow(TypeError);
  });

  test("throws TypeError for a Uint16Array over a resizable ArrayBuffer", () => {
    expect(() => dec.decode(new Uint16Array(resizable()))).toThrow(TypeError);
  });

  test("throws TypeError for a view after its resizable buffer grew", () => {
    const rab = resizable();
    const view = new Uint8Array(rab);
    rab.resize(16);
    expect(() => dec.decode(view)).toThrow(TypeError);
  });

  test("throws TypeError for a view after its resizable buffer shrank", () => {
    const rab = resizable();
    const view = new Uint8Array(rab);
    rab.resize(2);
    expect(() => dec.decode(view)).toThrow(TypeError);
  });

  test("throws TypeError for a view out of bounds of its shrunk resizable buffer", () => {
    const rab = resizable();
    const view = new Uint8Array(rab, 2, 2);
    rab.resize(1);
    expect(() => dec.decode(view)).toThrow(TypeError);
  });

  test("throws TypeError for a view of a detached resizable buffer", () => {
    const rab = resizable();
    const view = new Uint8Array(rab);
    rab.transfer();
    expect(() => dec.decode(view)).toThrow(TypeError);
  });

  test("throws TypeError for a detached resizable buffer itself", () => {
    const rab = resizable();
    rab.transfer();
    expect(() => dec.decode(rab)).toThrow(TypeError);
  });

  test("throws TypeError for a Uint8Array over a growable SharedArrayBuffer", () => {
    expect(() => dec.decode(new Uint8Array(growable()))).toThrow(TypeError);
  });

  test("throws TypeError for a fixed-length view of a growable SharedArrayBuffer", () => {
    expect(() => dec.decode(new Uint8Array(growable(), 0, 2))).toThrow(TypeError);
  });

  test("throws TypeError for a growable SharedArrayBuffer itself", () => {
    expect(() => dec.decode(growable())).toThrow(TypeError);
  });

  test("throws TypeError for a DataView over a growable SharedArrayBuffer", () => {
    expect(() => dec.decode(new DataView(growable()))).toThrow(TypeError);
  });

  test("throws TypeError for a view after its growable buffer grew", () => {
    const gsab = growable();
    const view = new Uint8Array(gsab);
    gsab.grow(8);
    expect(() => dec.decode(view)).toThrow(TypeError);
  });

  test("decodes a resizable buffer's bytes once copied to a fixed-length buffer", () => {
    expect(dec.decode(resizable().slice(0))).toBe("hi!!");
    expect(dec.decode(resizable().transferToFixedLength())).toBe("hi!!");
  });

  // The same conversion accepts every fixed-length member of the union.
  test("decodes a Uint8Array over a fixed-length ArrayBuffer", () => {
    expect(dec.decode(new Uint8Array(hiBang(new ArrayBuffer(4))))).toBe("hi!!");
  });

  test("decodes a fixed-length SharedArrayBuffer", () => {
    expect(dec.decode(hiBang(new SharedArrayBuffer(4)))).toBe("hi!!");
  });

  test("decodes a Uint8Array over a fixed-length SharedArrayBuffer", () => {
    expect(dec.decode(new Uint8Array(hiBang(new SharedArrayBuffer(4))))).toBe("hi!!");
  });

  test("decodes a DataView over a fixed-length ArrayBuffer", () => {
    expect(dec.decode(new DataView(hiBang(new ArrayBuffer(4))))).toBe("hi!!");
  });

  test("decodes the range a DataView covers", () => {
    expect(dec.decode(new DataView(hiBang(new ArrayBuffer(4)), 1, 2))).toBe("i!");
  });

  test("decodes a DataView over a fixed-length SharedArrayBuffer", () => {
    expect(dec.decode(new DataView(hiBang(new SharedArrayBuffer(4)), 0, 2))).toBe("hi");
  });

  test("decodes a view of a detached fixed-length buffer as an empty string", () => {
    const buffer = hiBang(new ArrayBuffer(4));
    const view = new Uint8Array(buffer);
    const dataView = new DataView(buffer);
    buffer.transfer();
    expect(dec.decode(view)).toBe("");
    expect(dec.decode(dataView)).toBe("");
    expect(dec.decode(buffer)).toBe("");
  });

  test("throws TypeError for null and plain objects", () => {
    expect(() => dec.decode(null)).toThrow(TypeError);
    expect(() => dec.decode({ byteLength: 4 })).toThrow(TypeError);
    expect(() => dec.decode([104, 105])).toThrow(TypeError);
  });

  test("a primitive options value other than undefined or null is a TypeError, after the input converts", () => {
    // TextDecodeOptions is a dictionary: undefined and null are none, any other non-object a TypeError
    expect(dec.decode(new Uint8Array([0x41]), undefined)).toBe("A");
    expect(dec.decode(new Uint8Array([0x41]), null)).toBe("A");
    for (const options of [5, "x", true, 1n, Symbol()])
      expect(() => dec.decode(new Uint8Array([0x41]), options)).toThrow(TypeError);
    // the input is converted first, so a wrong input's error wins
    expect(() => dec.decode(5, 5)).toThrow("(ArrayBuffer or ArrayBufferView)");
    expect(() => dec.decode(new Uint8Array([0x41]), 5)).toThrow("TextDecodeOptions");
    // a function is an object: its stream member is read
    expect(dec.decode(new Uint8Array([0x41]), () => {})).toBe("A");
  });
});

describe("TextDecoder.prototype.decode with stream", () => {
  test("keeps a sequence split across three calls and finishes it in the third", () => {
    const d = new TextDecoder();
    expect(d.decode(new Uint8Array([0xF0, 0x9F]), { stream: true })).toBe("");
    expect(d.decode(new Uint8Array([0x98]), { stream: true })).toBe("");
    expect(d.decode(new Uint8Array([0x80, 0x41]), { stream: true })).toBe("\u{1F600}A");
    expect(d.decode()).toBe("");
  });

  test("finishes a kept sequence in a call without stream", () => {
    const d = new TextDecoder();
    expect(d.decode(new Uint8Array([0x41, 0xE4]), { stream: true })).toBe("A");
    expect(d.decode(new Uint8Array([0xB8, 0xAD]))).toBe("\u4E2D");
  });

  test("replaces a kept sequence the next bytes do not continue", () => {
    const d = new TextDecoder();
    expect(d.decode(new Uint8Array([0xE4, 0xB8]), { stream: true })).toBe("");
    expect(d.decode(new Uint8Array([0x41]))).toBe("\uFFFDA");
  });

  test("replaces a kept sequence when the stream ends", () => {
    const d = new TextDecoder();
    expect(d.decode(new Uint8Array([0xF0, 0x9F]), { stream: true })).toBe("");
    expect(d.decode()).toBe("\uFFFD");
    // the decoder starts afresh after the end
    expect(d.decode(new Uint8Array([0x41]))).toBe("A");
  });

  test("fatal mode throws for a kept sequence the next bytes do not continue", () => {
    const d = new TextDecoder("utf-8", { fatal: true });
    expect(d.decode(new Uint8Array([0xE4, 0xB8]), { stream: true })).toBe("");
    expect(() => d.decode(new Uint8Array([0x41]))).toThrow(TypeError);
    // nothing is kept after the error
    expect(d.decode(new Uint8Array([0x41]))).toBe("A");
  });

  test("decodes the bytes as they are after the options' stream getter ran", () => {
    // Web IDL converts the options before decode copies its input
    const shared = new Uint8Array(new SharedArrayBuffer(1));
    shared[0] = 0x41;
    expect(new TextDecoder().decode(shared, { get stream() { shared[0] = 0x42; return false; } })).toBe("B");
    const plain = new Uint8Array([0x41]);
    expect(new TextDecoder().decode(plain, { get stream() { plain[0] = 0x43; return false; } })).toBe("C");
  });

  test("strips a BOM split across calls only at the start of the stream", () => {
    const d = new TextDecoder();
    expect(d.decode(new Uint8Array([0xEF, 0xBB]), { stream: true })).toBe("");
    expect(d.decode(new Uint8Array([0xBF, 0x41]), { stream: true })).toBe("A");
    expect(d.decode(new Uint8Array([0xEF, 0xBB, 0xBF]), { stream: true })).toBe("\uFEFF");
    expect(d.decode()).toBe("");
  });
});

// bytes 0x80-0xFF of each single-byte encoding, from the standard's indexes ("\uFFFD" where an index has no code point)
const HIGH_HALVES = {
  "ibm866":
    "\u0410\u0411\u0412\u0413\u0414\u0415\u0416\u0417\u0418\u0419\u041A\u041B\u041C\u041D\u041E\u041F" +
    "\u0420\u0421\u0422\u0423\u0424\u0425\u0426\u0427\u0428\u0429\u042A\u042B\u042C\u042D\u042E\u042F" +
    "\u0430\u0431\u0432\u0433\u0434\u0435\u0436\u0437\u0438\u0439\u043A\u043B\u043C\u043D\u043E\u043F" +
    "\u2591\u2592\u2593\u2502\u2524\u2561\u2562\u2556\u2555\u2563\u2551\u2557\u255D\u255C\u255B\u2510" +
    "\u2514\u2534\u252C\u251C\u2500\u253C\u255E\u255F\u255A\u2554\u2569\u2566\u2560\u2550\u256C\u2567" +
    "\u2568\u2564\u2565\u2559\u2558\u2552\u2553\u256B\u256A\u2518\u250C\u2588\u2584\u258C\u2590\u2580" +
    "\u0440\u0441\u0442\u0443\u0444\u0445\u0446\u0447\u0448\u0449\u044A\u044B\u044C\u044D\u044E\u044F" +
    "\u0401\u0451\u0404\u0454\u0407\u0457\u040E\u045E\u00B0\u2219\u00B7\u221A\u2116\u00A4\u25A0\u00A0",
  "iso-8859-2":
    "\u0080\u0081\u0082\u0083\u0084\u0085\u0086\u0087\u0088\u0089\u008A\u008B\u008C\u008D\u008E\u008F" +
    "\u0090\u0091\u0092\u0093\u0094\u0095\u0096\u0097\u0098\u0099\u009A\u009B\u009C\u009D\u009E\u009F" +
    "\u00A0\u0104\u02D8\u0141\u00A4\u013D\u015A\u00A7\u00A8\u0160\u015E\u0164\u0179\u00AD\u017D\u017B" +
    "\u00B0\u0105\u02DB\u0142\u00B4\u013E\u015B\u02C7\u00B8\u0161\u015F\u0165\u017A\u02DD\u017E\u017C" +
    "\u0154\u00C1\u00C2\u0102\u00C4\u0139\u0106\u00C7\u010C\u00C9\u0118\u00CB\u011A\u00CD\u00CE\u010E" +
    "\u0110\u0143\u0147\u00D3\u00D4\u0150\u00D6\u00D7\u0158\u016E\u00DA\u0170\u00DC\u00DD\u0162\u00DF" +
    "\u0155\u00E1\u00E2\u0103\u00E4\u013A\u0107\u00E7\u010D\u00E9\u0119\u00EB\u011B\u00ED\u00EE\u010F" +
    "\u0111\u0144\u0148\u00F3\u00F4\u0151\u00F6\u00F7\u0159\u016F\u00FA\u0171\u00FC\u00FD\u0163\u02D9",
  "iso-8859-3":
    "\u0080\u0081\u0082\u0083\u0084\u0085\u0086\u0087\u0088\u0089\u008A\u008B\u008C\u008D\u008E\u008F" +
    "\u0090\u0091\u0092\u0093\u0094\u0095\u0096\u0097\u0098\u0099\u009A\u009B\u009C\u009D\u009E\u009F" +
    "\u00A0\u0126\u02D8\u00A3\u00A4\uFFFD\u0124\u00A7\u00A8\u0130\u015E\u011E\u0134\u00AD\uFFFD\u017B" +
    "\u00B0\u0127\u00B2\u00B3\u00B4\u00B5\u0125\u00B7\u00B8\u0131\u015F\u011F\u0135\u00BD\uFFFD\u017C" +
    "\u00C0\u00C1\u00C2\uFFFD\u00C4\u010A\u0108\u00C7\u00C8\u00C9\u00CA\u00CB\u00CC\u00CD\u00CE\u00CF" +
    "\uFFFD\u00D1\u00D2\u00D3\u00D4\u0120\u00D6\u00D7\u011C\u00D9\u00DA\u00DB\u00DC\u016C\u015C\u00DF" +
    "\u00E0\u00E1\u00E2\uFFFD\u00E4\u010B\u0109\u00E7\u00E8\u00E9\u00EA\u00EB\u00EC\u00ED\u00EE\u00EF" +
    "\uFFFD\u00F1\u00F2\u00F3\u00F4\u0121\u00F6\u00F7\u011D\u00F9\u00FA\u00FB\u00FC\u016D\u015D\u02D9",
  "iso-8859-4":
    "\u0080\u0081\u0082\u0083\u0084\u0085\u0086\u0087\u0088\u0089\u008A\u008B\u008C\u008D\u008E\u008F" +
    "\u0090\u0091\u0092\u0093\u0094\u0095\u0096\u0097\u0098\u0099\u009A\u009B\u009C\u009D\u009E\u009F" +
    "\u00A0\u0104\u0138\u0156\u00A4\u0128\u013B\u00A7\u00A8\u0160\u0112\u0122\u0166\u00AD\u017D\u00AF" +
    "\u00B0\u0105\u02DB\u0157\u00B4\u0129\u013C\u02C7\u00B8\u0161\u0113\u0123\u0167\u014A\u017E\u014B" +
    "\u0100\u00C1\u00C2\u00C3\u00C4\u00C5\u00C6\u012E\u010C\u00C9\u0118\u00CB\u0116\u00CD\u00CE\u012A" +
    "\u0110\u0145\u014C\u0136\u00D4\u00D5\u00D6\u00D7\u00D8\u0172\u00DA\u00DB\u00DC\u0168\u016A\u00DF" +
    "\u0101\u00E1\u00E2\u00E3\u00E4\u00E5\u00E6\u012F\u010D\u00E9\u0119\u00EB\u0117\u00ED\u00EE\u012B" +
    "\u0111\u0146\u014D\u0137\u00F4\u00F5\u00F6\u00F7\u00F8\u0173\u00FA\u00FB\u00FC\u0169\u016B\u02D9",
  "iso-8859-5":
    "\u0080\u0081\u0082\u0083\u0084\u0085\u0086\u0087\u0088\u0089\u008A\u008B\u008C\u008D\u008E\u008F" +
    "\u0090\u0091\u0092\u0093\u0094\u0095\u0096\u0097\u0098\u0099\u009A\u009B\u009C\u009D\u009E\u009F" +
    "\u00A0\u0401\u0402\u0403\u0404\u0405\u0406\u0407\u0408\u0409\u040A\u040B\u040C\u00AD\u040E\u040F" +
    "\u0410\u0411\u0412\u0413\u0414\u0415\u0416\u0417\u0418\u0419\u041A\u041B\u041C\u041D\u041E\u041F" +
    "\u0420\u0421\u0422\u0423\u0424\u0425\u0426\u0427\u0428\u0429\u042A\u042B\u042C\u042D\u042E\u042F" +
    "\u0430\u0431\u0432\u0433\u0434\u0435\u0436\u0437\u0438\u0439\u043A\u043B\u043C\u043D\u043E\u043F" +
    "\u0440\u0441\u0442\u0443\u0444\u0445\u0446\u0447\u0448\u0449\u044A\u044B\u044C\u044D\u044E\u044F" +
    "\u2116\u0451\u0452\u0453\u0454\u0455\u0456\u0457\u0458\u0459\u045A\u045B\u045C\u00A7\u045E\u045F",
  "iso-8859-6":
    "\u0080\u0081\u0082\u0083\u0084\u0085\u0086\u0087\u0088\u0089\u008A\u008B\u008C\u008D\u008E\u008F" +
    "\u0090\u0091\u0092\u0093\u0094\u0095\u0096\u0097\u0098\u0099\u009A\u009B\u009C\u009D\u009E\u009F" +
    "\u00A0\uFFFD\uFFFD\uFFFD\u00A4\uFFFD\uFFFD\uFFFD\uFFFD\uFFFD\uFFFD\uFFFD\u060C\u00AD\uFFFD\uFFFD" +
    "\uFFFD\uFFFD\uFFFD\uFFFD\uFFFD\uFFFD\uFFFD\uFFFD\uFFFD\uFFFD\uFFFD\u061B\uFFFD\uFFFD\uFFFD\u061F" +
    "\uFFFD\u0621\u0622\u0623\u0624\u0625\u0626\u0627\u0628\u0629\u062A\u062B\u062C\u062D\u062E\u062F" +
    "\u0630\u0631\u0632\u0633\u0634\u0635\u0636\u0637\u0638\u0639\u063A\uFFFD\uFFFD\uFFFD\uFFFD\uFFFD" +
    "\u0640\u0641\u0642\u0643\u0644\u0645\u0646\u0647\u0648\u0649\u064A\u064B\u064C\u064D\u064E\u064F" +
    "\u0650\u0651\u0652\uFFFD\uFFFD\uFFFD\uFFFD\uFFFD\uFFFD\uFFFD\uFFFD\uFFFD\uFFFD\uFFFD\uFFFD\uFFFD",
  "iso-8859-7":
    "\u0080\u0081\u0082\u0083\u0084\u0085\u0086\u0087\u0088\u0089\u008A\u008B\u008C\u008D\u008E\u008F" +
    "\u0090\u0091\u0092\u0093\u0094\u0095\u0096\u0097\u0098\u0099\u009A\u009B\u009C\u009D\u009E\u009F" +
    "\u00A0\u2018\u2019\u00A3\u20AC\u20AF\u00A6\u00A7\u00A8\u00A9\u037A\u00AB\u00AC\u00AD\uFFFD\u2015" +
    "\u00B0\u00B1\u00B2\u00B3\u0384\u0385\u0386\u00B7\u0388\u0389\u038A\u00BB\u038C\u00BD\u038E\u038F" +
    "\u0390\u0391\u0392\u0393\u0394\u0395\u0396\u0397\u0398\u0399\u039A\u039B\u039C\u039D\u039E\u039F" +
    "\u03A0\u03A1\uFFFD\u03A3\u03A4\u03A5\u03A6\u03A7\u03A8\u03A9\u03AA\u03AB\u03AC\u03AD\u03AE\u03AF" +
    "\u03B0\u03B1\u03B2\u03B3\u03B4\u03B5\u03B6\u03B7\u03B8\u03B9\u03BA\u03BB\u03BC\u03BD\u03BE\u03BF" +
    "\u03C0\u03C1\u03C2\u03C3\u03C4\u03C5\u03C6\u03C7\u03C8\u03C9\u03CA\u03CB\u03CC\u03CD\u03CE\uFFFD",
  "iso-8859-8":
    "\u0080\u0081\u0082\u0083\u0084\u0085\u0086\u0087\u0088\u0089\u008A\u008B\u008C\u008D\u008E\u008F" +
    "\u0090\u0091\u0092\u0093\u0094\u0095\u0096\u0097\u0098\u0099\u009A\u009B\u009C\u009D\u009E\u009F" +
    "\u00A0\uFFFD\u00A2\u00A3\u00A4\u00A5\u00A6\u00A7\u00A8\u00A9\u00D7\u00AB\u00AC\u00AD\u00AE\u00AF" +
    "\u00B0\u00B1\u00B2\u00B3\u00B4\u00B5\u00B6\u00B7\u00B8\u00B9\u00F7\u00BB\u00BC\u00BD\u00BE\uFFFD" +
    "\uFFFD\uFFFD\uFFFD\uFFFD\uFFFD\uFFFD\uFFFD\uFFFD\uFFFD\uFFFD\uFFFD\uFFFD\uFFFD\uFFFD\uFFFD\uFFFD" +
    "\uFFFD\uFFFD\uFFFD\uFFFD\uFFFD\uFFFD\uFFFD\uFFFD\uFFFD\uFFFD\uFFFD\uFFFD\uFFFD\uFFFD\uFFFD\u2017" +
    "\u05D0\u05D1\u05D2\u05D3\u05D4\u05D5\u05D6\u05D7\u05D8\u05D9\u05DA\u05DB\u05DC\u05DD\u05DE\u05DF" +
    "\u05E0\u05E1\u05E2\u05E3\u05E4\u05E5\u05E6\u05E7\u05E8\u05E9\u05EA\uFFFD\uFFFD\u200E\u200F\uFFFD",
  "iso-8859-8-i":
    "\u0080\u0081\u0082\u0083\u0084\u0085\u0086\u0087\u0088\u0089\u008A\u008B\u008C\u008D\u008E\u008F" +
    "\u0090\u0091\u0092\u0093\u0094\u0095\u0096\u0097\u0098\u0099\u009A\u009B\u009C\u009D\u009E\u009F" +
    "\u00A0\uFFFD\u00A2\u00A3\u00A4\u00A5\u00A6\u00A7\u00A8\u00A9\u00D7\u00AB\u00AC\u00AD\u00AE\u00AF" +
    "\u00B0\u00B1\u00B2\u00B3\u00B4\u00B5\u00B6\u00B7\u00B8\u00B9\u00F7\u00BB\u00BC\u00BD\u00BE\uFFFD" +
    "\uFFFD\uFFFD\uFFFD\uFFFD\uFFFD\uFFFD\uFFFD\uFFFD\uFFFD\uFFFD\uFFFD\uFFFD\uFFFD\uFFFD\uFFFD\uFFFD" +
    "\uFFFD\uFFFD\uFFFD\uFFFD\uFFFD\uFFFD\uFFFD\uFFFD\uFFFD\uFFFD\uFFFD\uFFFD\uFFFD\uFFFD\uFFFD\u2017" +
    "\u05D0\u05D1\u05D2\u05D3\u05D4\u05D5\u05D6\u05D7\u05D8\u05D9\u05DA\u05DB\u05DC\u05DD\u05DE\u05DF" +
    "\u05E0\u05E1\u05E2\u05E3\u05E4\u05E5\u05E6\u05E7\u05E8\u05E9\u05EA\uFFFD\uFFFD\u200E\u200F\uFFFD",
  "iso-8859-10":
    "\u0080\u0081\u0082\u0083\u0084\u0085\u0086\u0087\u0088\u0089\u008A\u008B\u008C\u008D\u008E\u008F" +
    "\u0090\u0091\u0092\u0093\u0094\u0095\u0096\u0097\u0098\u0099\u009A\u009B\u009C\u009D\u009E\u009F" +
    "\u00A0\u0104\u0112\u0122\u012A\u0128\u0136\u00A7\u013B\u0110\u0160\u0166\u017D\u00AD\u016A\u014A" +
    "\u00B0\u0105\u0113\u0123\u012B\u0129\u0137\u00B7\u013C\u0111\u0161\u0167\u017E\u2015\u016B\u014B" +
    "\u0100\u00C1\u00C2\u00C3\u00C4\u00C5\u00C6\u012E\u010C\u00C9\u0118\u00CB\u0116\u00CD\u00CE\u00CF" +
    "\u00D0\u0145\u014C\u00D3\u00D4\u00D5\u00D6\u0168\u00D8\u0172\u00DA\u00DB\u00DC\u00DD\u00DE\u00DF" +
    "\u0101\u00E1\u00E2\u00E3\u00E4\u00E5\u00E6\u012F\u010D\u00E9\u0119\u00EB\u0117\u00ED\u00EE\u00EF" +
    "\u00F0\u0146\u014D\u00F3\u00F4\u00F5\u00F6\u0169\u00F8\u0173\u00FA\u00FB\u00FC\u00FD\u00FE\u0138",
  "iso-8859-13":
    "\u0080\u0081\u0082\u0083\u0084\u0085\u0086\u0087\u0088\u0089\u008A\u008B\u008C\u008D\u008E\u008F" +
    "\u0090\u0091\u0092\u0093\u0094\u0095\u0096\u0097\u0098\u0099\u009A\u009B\u009C\u009D\u009E\u009F" +
    "\u00A0\u201D\u00A2\u00A3\u00A4\u201E\u00A6\u00A7\u00D8\u00A9\u0156\u00AB\u00AC\u00AD\u00AE\u00C6" +
    "\u00B0\u00B1\u00B2\u00B3\u201C\u00B5\u00B6\u00B7\u00F8\u00B9\u0157\u00BB\u00BC\u00BD\u00BE\u00E6" +
    "\u0104\u012E\u0100\u0106\u00C4\u00C5\u0118\u0112\u010C\u00C9\u0179\u0116\u0122\u0136\u012A\u013B" +
    "\u0160\u0143\u0145\u00D3\u014C\u00D5\u00D6\u00D7\u0172\u0141\u015A\u016A\u00DC\u017B\u017D\u00DF" +
    "\u0105\u012F\u0101\u0107\u00E4\u00E5\u0119\u0113\u010D\u00E9\u017A\u0117\u0123\u0137\u012B\u013C" +
    "\u0161\u0144\u0146\u00F3\u014D\u00F5\u00F6\u00F7\u0173\u0142\u015B\u016B\u00FC\u017C\u017E\u2019",
  "iso-8859-14":
    "\u0080\u0081\u0082\u0083\u0084\u0085\u0086\u0087\u0088\u0089\u008A\u008B\u008C\u008D\u008E\u008F" +
    "\u0090\u0091\u0092\u0093\u0094\u0095\u0096\u0097\u0098\u0099\u009A\u009B\u009C\u009D\u009E\u009F" +
    "\u00A0\u1E02\u1E03\u00A3\u010A\u010B\u1E0A\u00A7\u1E80\u00A9\u1E82\u1E0B\u1EF2\u00AD\u00AE\u0178" +
    "\u1E1E\u1E1F\u0120\u0121\u1E40\u1E41\u00B6\u1E56\u1E81\u1E57\u1E83\u1E60\u1EF3\u1E84\u1E85\u1E61" +
    "\u00C0\u00C1\u00C2\u00C3\u00C4\u00C5\u00C6\u00C7\u00C8\u00C9\u00CA\u00CB\u00CC\u00CD\u00CE\u00CF" +
    "\u0174\u00D1\u00D2\u00D3\u00D4\u00D5\u00D6\u1E6A\u00D8\u00D9\u00DA\u00DB\u00DC\u00DD\u0176\u00DF" +
    "\u00E0\u00E1\u00E2\u00E3\u00E4\u00E5\u00E6\u00E7\u00E8\u00E9\u00EA\u00EB\u00EC\u00ED\u00EE\u00EF" +
    "\u0175\u00F1\u00F2\u00F3\u00F4\u00F5\u00F6\u1E6B\u00F8\u00F9\u00FA\u00FB\u00FC\u00FD\u0177\u00FF",
  "iso-8859-15":
    "\u0080\u0081\u0082\u0083\u0084\u0085\u0086\u0087\u0088\u0089\u008A\u008B\u008C\u008D\u008E\u008F" +
    "\u0090\u0091\u0092\u0093\u0094\u0095\u0096\u0097\u0098\u0099\u009A\u009B\u009C\u009D\u009E\u009F" +
    "\u00A0\u00A1\u00A2\u00A3\u20AC\u00A5\u0160\u00A7\u0161\u00A9\u00AA\u00AB\u00AC\u00AD\u00AE\u00AF" +
    "\u00B0\u00B1\u00B2\u00B3\u017D\u00B5\u00B6\u00B7\u017E\u00B9\u00BA\u00BB\u0152\u0153\u0178\u00BF" +
    "\u00C0\u00C1\u00C2\u00C3\u00C4\u00C5\u00C6\u00C7\u00C8\u00C9\u00CA\u00CB\u00CC\u00CD\u00CE\u00CF" +
    "\u00D0\u00D1\u00D2\u00D3\u00D4\u00D5\u00D6\u00D7\u00D8\u00D9\u00DA\u00DB\u00DC\u00DD\u00DE\u00DF" +
    "\u00E0\u00E1\u00E2\u00E3\u00E4\u00E5\u00E6\u00E7\u00E8\u00E9\u00EA\u00EB\u00EC\u00ED\u00EE\u00EF" +
    "\u00F0\u00F1\u00F2\u00F3\u00F4\u00F5\u00F6\u00F7\u00F8\u00F9\u00FA\u00FB\u00FC\u00FD\u00FE\u00FF",
  "iso-8859-16":
    "\u0080\u0081\u0082\u0083\u0084\u0085\u0086\u0087\u0088\u0089\u008A\u008B\u008C\u008D\u008E\u008F" +
    "\u0090\u0091\u0092\u0093\u0094\u0095\u0096\u0097\u0098\u0099\u009A\u009B\u009C\u009D\u009E\u009F" +
    "\u00A0\u0104\u0105\u0141\u20AC\u201E\u0160\u00A7\u0161\u00A9\u0218\u00AB\u0179\u00AD\u017A\u017B" +
    "\u00B0\u00B1\u010C\u0142\u017D\u201D\u00B6\u00B7\u017E\u010D\u0219\u00BB\u0152\u0153\u0178\u017C" +
    "\u00C0\u00C1\u00C2\u0102\u00C4\u0106\u00C6\u00C7\u00C8\u00C9\u00CA\u00CB\u00CC\u00CD\u00CE\u00CF" +
    "\u0110\u0143\u00D2\u00D3\u00D4\u0150\u00D6\u015A\u0170\u00D9\u00DA\u00DB\u00DC\u0118\u021A\u00DF" +
    "\u00E0\u00E1\u00E2\u0103\u00E4\u0107\u00E6\u00E7\u00E8\u00E9\u00EA\u00EB\u00EC\u00ED\u00EE\u00EF" +
    "\u0111\u0144\u00F2\u00F3\u00F4\u0151\u00F6\u015B\u0171\u00F9\u00FA\u00FB\u00FC\u0119\u021B\u00FF",
  "koi8-r":
    "\u2500\u2502\u250C\u2510\u2514\u2518\u251C\u2524\u252C\u2534\u253C\u2580\u2584\u2588\u258C\u2590" +
    "\u2591\u2592\u2593\u2320\u25A0\u2219\u221A\u2248\u2264\u2265\u00A0\u2321\u00B0\u00B2\u00B7\u00F7" +
    "\u2550\u2551\u2552\u0451\u2553\u2554\u2555\u2556\u2557\u2558\u2559\u255A\u255B\u255C\u255D\u255E" +
    "\u255F\u2560\u2561\u0401\u2562\u2563\u2564\u2565\u2566\u2567\u2568\u2569\u256A\u256B\u256C\u00A9" +
    "\u044E\u0430\u0431\u0446\u0434\u0435\u0444\u0433\u0445\u0438\u0439\u043A\u043B\u043C\u043D\u043E" +
    "\u043F\u044F\u0440\u0441\u0442\u0443\u0436\u0432\u044C\u044B\u0437\u0448\u044D\u0449\u0447\u044A" +
    "\u042E\u0410\u0411\u0426\u0414\u0415\u0424\u0413\u0425\u0418\u0419\u041A\u041B\u041C\u041D\u041E" +
    "\u041F\u042F\u0420\u0421\u0422\u0423\u0416\u0412\u042C\u042B\u0417\u0428\u042D\u0429\u0427\u042A",
  "koi8-u":
    "\u2500\u2502\u250C\u2510\u2514\u2518\u251C\u2524\u252C\u2534\u253C\u2580\u2584\u2588\u258C\u2590" +
    "\u2591\u2592\u2593\u2320\u25A0\u2219\u221A\u2248\u2264\u2265\u00A0\u2321\u00B0\u00B2\u00B7\u00F7" +
    "\u2550\u2551\u2552\u0451\u0454\u2554\u0456\u0457\u2557\u2558\u2559\u255A\u255B\u0491\u045E\u255E" +
    "\u255F\u2560\u2561\u0401\u0404\u2563\u0406\u0407\u2566\u2567\u2568\u2569\u256A\u0490\u040E\u00A9" +
    "\u044E\u0430\u0431\u0446\u0434\u0435\u0444\u0433\u0445\u0438\u0439\u043A\u043B\u043C\u043D\u043E" +
    "\u043F\u044F\u0440\u0441\u0442\u0443\u0436\u0432\u044C\u044B\u0437\u0448\u044D\u0449\u0447\u044A" +
    "\u042E\u0410\u0411\u0426\u0414\u0415\u0424\u0413\u0425\u0418\u0419\u041A\u041B\u041C\u041D\u041E" +
    "\u041F\u042F\u0420\u0421\u0422\u0423\u0416\u0412\u042C\u042B\u0417\u0428\u042D\u0429\u0427\u042A",
  "macintosh":
    "\u00C4\u00C5\u00C7\u00C9\u00D1\u00D6\u00DC\u00E1\u00E0\u00E2\u00E4\u00E3\u00E5\u00E7\u00E9\u00E8" +
    "\u00EA\u00EB\u00ED\u00EC\u00EE\u00EF\u00F1\u00F3\u00F2\u00F4\u00F6\u00F5\u00FA\u00F9\u00FB\u00FC" +
    "\u2020\u00B0\u00A2\u00A3\u00A7\u2022\u00B6\u00DF\u00AE\u00A9\u2122\u00B4\u00A8\u2260\u00C6\u00D8" +
    "\u221E\u00B1\u2264\u2265\u00A5\u00B5\u2202\u2211\u220F\u03C0\u222B\u00AA\u00BA\u03A9\u00E6\u00F8" +
    "\u00BF\u00A1\u00AC\u221A\u0192\u2248\u2206\u00AB\u00BB\u2026\u00A0\u00C0\u00C3\u00D5\u0152\u0153" +
    "\u2013\u2014\u201C\u201D\u2018\u2019\u00F7\u25CA\u00FF\u0178\u2044\u20AC\u2039\u203A\uFB01\uFB02" +
    "\u2021\u00B7\u201A\u201E\u2030\u00C2\u00CA\u00C1\u00CB\u00C8\u00CD\u00CE\u00CF\u00CC\u00D3\u00D4" +
    "\uF8FF\u00D2\u00DA\u00DB\u00D9\u0131\u02C6\u02DC\u00AF\u02D8\u02D9\u02DA\u00B8\u02DD\u02DB\u02C7",
  "windows-874":
    "\u20AC\u0081\u0082\u0083\u0084\u2026\u0086\u0087\u0088\u0089\u008A\u008B\u008C\u008D\u008E\u008F" +
    "\u0090\u2018\u2019\u201C\u201D\u2022\u2013\u2014\u0098\u0099\u009A\u009B\u009C\u009D\u009E\u009F" +
    "\u00A0\u0E01\u0E02\u0E03\u0E04\u0E05\u0E06\u0E07\u0E08\u0E09\u0E0A\u0E0B\u0E0C\u0E0D\u0E0E\u0E0F" +
    "\u0E10\u0E11\u0E12\u0E13\u0E14\u0E15\u0E16\u0E17\u0E18\u0E19\u0E1A\u0E1B\u0E1C\u0E1D\u0E1E\u0E1F" +
    "\u0E20\u0E21\u0E22\u0E23\u0E24\u0E25\u0E26\u0E27\u0E28\u0E29\u0E2A\u0E2B\u0E2C\u0E2D\u0E2E\u0E2F" +
    "\u0E30\u0E31\u0E32\u0E33\u0E34\u0E35\u0E36\u0E37\u0E38\u0E39\u0E3A\uFFFD\uFFFD\uFFFD\uFFFD\u0E3F" +
    "\u0E40\u0E41\u0E42\u0E43\u0E44\u0E45\u0E46\u0E47\u0E48\u0E49\u0E4A\u0E4B\u0E4C\u0E4D\u0E4E\u0E4F" +
    "\u0E50\u0E51\u0E52\u0E53\u0E54\u0E55\u0E56\u0E57\u0E58\u0E59\u0E5A\u0E5B\uFFFD\uFFFD\uFFFD\uFFFD",
  "windows-1250":
    "\u20AC\u0081\u201A\u0083\u201E\u2026\u2020\u2021\u0088\u2030\u0160\u2039\u015A\u0164\u017D\u0179" +
    "\u0090\u2018\u2019\u201C\u201D\u2022\u2013\u2014\u0098\u2122\u0161\u203A\u015B\u0165\u017E\u017A" +
    "\u00A0\u02C7\u02D8\u0141\u00A4\u0104\u00A6\u00A7\u00A8\u00A9\u015E\u00AB\u00AC\u00AD\u00AE\u017B" +
    "\u00B0\u00B1\u02DB\u0142\u00B4\u00B5\u00B6\u00B7\u00B8\u0105\u015F\u00BB\u013D\u02DD\u013E\u017C" +
    "\u0154\u00C1\u00C2\u0102\u00C4\u0139\u0106\u00C7\u010C\u00C9\u0118\u00CB\u011A\u00CD\u00CE\u010E" +
    "\u0110\u0143\u0147\u00D3\u00D4\u0150\u00D6\u00D7\u0158\u016E\u00DA\u0170\u00DC\u00DD\u0162\u00DF" +
    "\u0155\u00E1\u00E2\u0103\u00E4\u013A\u0107\u00E7\u010D\u00E9\u0119\u00EB\u011B\u00ED\u00EE\u010F" +
    "\u0111\u0144\u0148\u00F3\u00F4\u0151\u00F6\u00F7\u0159\u016F\u00FA\u0171\u00FC\u00FD\u0163\u02D9",
  "windows-1251":
    "\u0402\u0403\u201A\u0453\u201E\u2026\u2020\u2021\u20AC\u2030\u0409\u2039\u040A\u040C\u040B\u040F" +
    "\u0452\u2018\u2019\u201C\u201D\u2022\u2013\u2014\u0098\u2122\u0459\u203A\u045A\u045C\u045B\u045F" +
    "\u00A0\u040E\u045E\u0408\u00A4\u0490\u00A6\u00A7\u0401\u00A9\u0404\u00AB\u00AC\u00AD\u00AE\u0407" +
    "\u00B0\u00B1\u0406\u0456\u0491\u00B5\u00B6\u00B7\u0451\u2116\u0454\u00BB\u0458\u0405\u0455\u0457" +
    "\u0410\u0411\u0412\u0413\u0414\u0415\u0416\u0417\u0418\u0419\u041A\u041B\u041C\u041D\u041E\u041F" +
    "\u0420\u0421\u0422\u0423\u0424\u0425\u0426\u0427\u0428\u0429\u042A\u042B\u042C\u042D\u042E\u042F" +
    "\u0430\u0431\u0432\u0433\u0434\u0435\u0436\u0437\u0438\u0439\u043A\u043B\u043C\u043D\u043E\u043F" +
    "\u0440\u0441\u0442\u0443\u0444\u0445\u0446\u0447\u0448\u0449\u044A\u044B\u044C\u044D\u044E\u044F",
  "windows-1252":
    "\u20AC\u0081\u201A\u0192\u201E\u2026\u2020\u2021\u02C6\u2030\u0160\u2039\u0152\u008D\u017D\u008F" +
    "\u0090\u2018\u2019\u201C\u201D\u2022\u2013\u2014\u02DC\u2122\u0161\u203A\u0153\u009D\u017E\u0178" +
    "\u00A0\u00A1\u00A2\u00A3\u00A4\u00A5\u00A6\u00A7\u00A8\u00A9\u00AA\u00AB\u00AC\u00AD\u00AE\u00AF" +
    "\u00B0\u00B1\u00B2\u00B3\u00B4\u00B5\u00B6\u00B7\u00B8\u00B9\u00BA\u00BB\u00BC\u00BD\u00BE\u00BF" +
    "\u00C0\u00C1\u00C2\u00C3\u00C4\u00C5\u00C6\u00C7\u00C8\u00C9\u00CA\u00CB\u00CC\u00CD\u00CE\u00CF" +
    "\u00D0\u00D1\u00D2\u00D3\u00D4\u00D5\u00D6\u00D7\u00D8\u00D9\u00DA\u00DB\u00DC\u00DD\u00DE\u00DF" +
    "\u00E0\u00E1\u00E2\u00E3\u00E4\u00E5\u00E6\u00E7\u00E8\u00E9\u00EA\u00EB\u00EC\u00ED\u00EE\u00EF" +
    "\u00F0\u00F1\u00F2\u00F3\u00F4\u00F5\u00F6\u00F7\u00F8\u00F9\u00FA\u00FB\u00FC\u00FD\u00FE\u00FF",
  "windows-1253":
    "\u20AC\u0081\u201A\u0192\u201E\u2026\u2020\u2021\u0088\u2030\u008A\u2039\u008C\u008D\u008E\u008F" +
    "\u0090\u2018\u2019\u201C\u201D\u2022\u2013\u2014\u0098\u2122\u009A\u203A\u009C\u009D\u009E\u009F" +
    "\u00A0\u0385\u0386\u00A3\u00A4\u00A5\u00A6\u00A7\u00A8\u00A9\uFFFD\u00AB\u00AC\u00AD\u00AE\u2015" +
    "\u00B0\u00B1\u00B2\u00B3\u0384\u00B5\u00B6\u00B7\u0388\u0389\u038A\u00BB\u038C\u00BD\u038E\u038F" +
    "\u0390\u0391\u0392\u0393\u0394\u0395\u0396\u0397\u0398\u0399\u039A\u039B\u039C\u039D\u039E\u039F" +
    "\u03A0\u03A1\uFFFD\u03A3\u03A4\u03A5\u03A6\u03A7\u03A8\u03A9\u03AA\u03AB\u03AC\u03AD\u03AE\u03AF" +
    "\u03B0\u03B1\u03B2\u03B3\u03B4\u03B5\u03B6\u03B7\u03B8\u03B9\u03BA\u03BB\u03BC\u03BD\u03BE\u03BF" +
    "\u03C0\u03C1\u03C2\u03C3\u03C4\u03C5\u03C6\u03C7\u03C8\u03C9\u03CA\u03CB\u03CC\u03CD\u03CE\uFFFD",
  "windows-1254":
    "\u20AC\u0081\u201A\u0192\u201E\u2026\u2020\u2021\u02C6\u2030\u0160\u2039\u0152\u008D\u008E\u008F" +
    "\u0090\u2018\u2019\u201C\u201D\u2022\u2013\u2014\u02DC\u2122\u0161\u203A\u0153\u009D\u009E\u0178" +
    "\u00A0\u00A1\u00A2\u00A3\u00A4\u00A5\u00A6\u00A7\u00A8\u00A9\u00AA\u00AB\u00AC\u00AD\u00AE\u00AF" +
    "\u00B0\u00B1\u00B2\u00B3\u00B4\u00B5\u00B6\u00B7\u00B8\u00B9\u00BA\u00BB\u00BC\u00BD\u00BE\u00BF" +
    "\u00C0\u00C1\u00C2\u00C3\u00C4\u00C5\u00C6\u00C7\u00C8\u00C9\u00CA\u00CB\u00CC\u00CD\u00CE\u00CF" +
    "\u011E\u00D1\u00D2\u00D3\u00D4\u00D5\u00D6\u00D7\u00D8\u00D9\u00DA\u00DB\u00DC\u0130\u015E\u00DF" +
    "\u00E0\u00E1\u00E2\u00E3\u00E4\u00E5\u00E6\u00E7\u00E8\u00E9\u00EA\u00EB\u00EC\u00ED\u00EE\u00EF" +
    "\u011F\u00F1\u00F2\u00F3\u00F4\u00F5\u00F6\u00F7\u00F8\u00F9\u00FA\u00FB\u00FC\u0131\u015F\u00FF",
  "windows-1255":
    "\u20AC\u0081\u201A\u0192\u201E\u2026\u2020\u2021\u02C6\u2030\u008A\u2039\u008C\u008D\u008E\u008F" +
    "\u0090\u2018\u2019\u201C\u201D\u2022\u2013\u2014\u02DC\u2122\u009A\u203A\u009C\u009D\u009E\u009F" +
    "\u00A0\u00A1\u00A2\u00A3\u20AA\u00A5\u00A6\u00A7\u00A8\u00A9\u00D7\u00AB\u00AC\u00AD\u00AE\u00AF" +
    "\u00B0\u00B1\u00B2\u00B3\u00B4\u00B5\u00B6\u00B7\u00B8\u00B9\u00F7\u00BB\u00BC\u00BD\u00BE\u00BF" +
    "\u05B0\u05B1\u05B2\u05B3\u05B4\u05B5\u05B6\u05B7\u05B8\u05B9\u05BA\u05BB\u05BC\u05BD\u05BE\u05BF" +
    "\u05C0\u05C1\u05C2\u05C3\u05F0\u05F1\u05F2\u05F3\u05F4\uFFFD\uFFFD\uFFFD\uFFFD\uFFFD\uFFFD\uFFFD" +
    "\u05D0\u05D1\u05D2\u05D3\u05D4\u05D5\u05D6\u05D7\u05D8\u05D9\u05DA\u05DB\u05DC\u05DD\u05DE\u05DF" +
    "\u05E0\u05E1\u05E2\u05E3\u05E4\u05E5\u05E6\u05E7\u05E8\u05E9\u05EA\uFFFD\uFFFD\u200E\u200F\uFFFD",
  "windows-1256":
    "\u20AC\u067E\u201A\u0192\u201E\u2026\u2020\u2021\u02C6\u2030\u0679\u2039\u0152\u0686\u0698\u0688" +
    "\u06AF\u2018\u2019\u201C\u201D\u2022\u2013\u2014\u06A9\u2122\u0691\u203A\u0153\u200C\u200D\u06BA" +
    "\u00A0\u060C\u00A2\u00A3\u00A4\u00A5\u00A6\u00A7\u00A8\u00A9\u06BE\u00AB\u00AC\u00AD\u00AE\u00AF" +
    "\u00B0\u00B1\u00B2\u00B3\u00B4\u00B5\u00B6\u00B7\u00B8\u00B9\u061B\u00BB\u00BC\u00BD\u00BE\u061F" +
    "\u06C1\u0621\u0622\u0623\u0624\u0625\u0626\u0627\u0628\u0629\u062A\u062B\u062C\u062D\u062E\u062F" +
    "\u0630\u0631\u0632\u0633\u0634\u0635\u0636\u00D7\u0637\u0638\u0639\u063A\u0640\u0641\u0642\u0643" +
    "\u00E0\u0644\u00E2\u0645\u0646\u0647\u0648\u00E7\u00E8\u00E9\u00EA\u00EB\u0649\u064A\u00EE\u00EF" +
    "\u064B\u064C\u064D\u064E\u00F4\u064F\u0650\u00F7\u0651\u00F9\u0652\u00FB\u00FC\u200E\u200F\u06D2",
  "windows-1257":
    "\u20AC\u0081\u201A\u0083\u201E\u2026\u2020\u2021\u0088\u2030\u008A\u2039\u008C\u00A8\u02C7\u00B8" +
    "\u0090\u2018\u2019\u201C\u201D\u2022\u2013\u2014\u0098\u2122\u009A\u203A\u009C\u00AF\u02DB\u009F" +
    "\u00A0\uFFFD\u00A2\u00A3\u00A4\uFFFD\u00A6\u00A7\u00D8\u00A9\u0156\u00AB\u00AC\u00AD\u00AE\u00C6" +
    "\u00B0\u00B1\u00B2\u00B3\u00B4\u00B5\u00B6\u00B7\u00F8\u00B9\u0157\u00BB\u00BC\u00BD\u00BE\u00E6" +
    "\u0104\u012E\u0100\u0106\u00C4\u00C5\u0118\u0112\u010C\u00C9\u0179\u0116\u0122\u0136\u012A\u013B" +
    "\u0160\u0143\u0145\u00D3\u014C\u00D5\u00D6\u00D7\u0172\u0141\u015A\u016A\u00DC\u017B\u017D\u00DF" +
    "\u0105\u012F\u0101\u0107\u00E4\u00E5\u0119\u0113\u010D\u00E9\u017A\u0117\u0123\u0137\u012B\u013C" +
    "\u0161\u0144\u0146\u00F3\u014D\u00F5\u00F6\u00F7\u0173\u0142\u015B\u016B\u00FC\u017C\u017E\u02D9",
  "windows-1258":
    "\u20AC\u0081\u201A\u0192\u201E\u2026\u2020\u2021\u02C6\u2030\u008A\u2039\u0152\u008D\u008E\u008F" +
    "\u0090\u2018\u2019\u201C\u201D\u2022\u2013\u2014\u02DC\u2122\u009A\u203A\u0153\u009D\u009E\u0178" +
    "\u00A0\u00A1\u00A2\u00A3\u00A4\u00A5\u00A6\u00A7\u00A8\u00A9\u00AA\u00AB\u00AC\u00AD\u00AE\u00AF" +
    "\u00B0\u00B1\u00B2\u00B3\u00B4\u00B5\u00B6\u00B7\u00B8\u00B9\u00BA\u00BB\u00BC\u00BD\u00BE\u00BF" +
    "\u00C0\u00C1\u00C2\u0102\u00C4\u00C5\u00C6\u00C7\u00C8\u00C9\u00CA\u00CB\u0300\u00CD\u00CE\u00CF" +
    "\u0110\u00D1\u0309\u00D3\u00D4\u01A0\u00D6\u00D7\u00D8\u00D9\u00DA\u00DB\u00DC\u01AF\u0303\u00DF" +
    "\u00E0\u00E1\u00E2\u0103\u00E4\u00E5\u00E6\u00E7\u00E8\u00E9\u00EA\u00EB\u0301\u00ED\u00EE\u00EF" +
    "\u0111\u00F1\u0323\u00F3\u00F4\u01A1\u00F6\u00F7\u00F8\u00F9\u00FA\u00FB\u00FC\u01B0\u20AB\u00FF",
  "x-mac-cyrillic":
    "\u0410\u0411\u0412\u0413\u0414\u0415\u0416\u0417\u0418\u0419\u041A\u041B\u041C\u041D\u041E\u041F" +
    "\u0420\u0421\u0422\u0423\u0424\u0425\u0426\u0427\u0428\u0429\u042A\u042B\u042C\u042D\u042E\u042F" +
    "\u2020\u00B0\u0490\u00A3\u00A7\u2022\u00B6\u0406\u00AE\u00A9\u2122\u0402\u0452\u2260\u0403\u0453" +
    "\u221E\u00B1\u2264\u2265\u0456\u00B5\u0491\u0408\u0404\u0454\u0407\u0457\u0409\u0459\u040A\u045A" +
    "\u0458\u0405\u00AC\u221A\u0192\u2248\u2206\u00AB\u00BB\u2026\u00A0\u040B\u045B\u040C\u045C\u0455" +
    "\u2013\u2014\u201C\u201D\u2018\u2019\u00F7\u201E\u040E\u045E\u040F\u045F\u2116\u0401\u0451\u044F" +
    "\u0430\u0431\u0432\u0433\u0434\u0435\u0436\u0437\u0438\u0439\u043A\u043B\u043C\u043D\u043E\u043F" +
    "\u0440\u0441\u0442\u0443\u0444\u0445\u0446\u0447\u0448\u0449\u044A\u044B\u044C\u044D\u044E\u20AC",
};

describe("TextDecoder.prototype.decode with a single-byte encoding", () => {
  const ALL_BYTES = new Uint8Array(256).map((_, i) => i);
  const ASCII = String.fromCharCode(...Array.from({ length: 128 }, (_, i) => i));

  test("decodes every byte as the encoding's index says", () => {
    for (const name of Object.keys(HIGH_HALVES)) {
      expect(new TextDecoder(name).decode(ALL_BYTES)).toBe(ASCII + HIGH_HALVES[name]);
    }
  });

  test("x-user-defined decodes bytes 0x80-0xFF as U+F780-U+F7FF", () => {
    const high = String.fromCharCode(...Array.from({ length: 128 }, (_, i) => 0xF780 + i));
    expect(new TextDecoder("x-user-defined").decode(ALL_BYTES)).toBe(ASCII + high);
    expect(new TextDecoder("x-user-defined", { fatal: true }).decode(ALL_BYTES)).toBe(ASCII + high);
  });

  test("x-user-defined keeps the bytes of a UTF-8 byte order mark", () => {
    const bom = new Uint8Array([0xEF, 0xBB, 0xBF, 0x41]);
    expect(new TextDecoder("x-user-defined").decode(bom)).toBe("\uF7EF\uF7BB\uF7BFA");
  });

  test("x-user-defined decodes across streamed calls", () => {
    const d = new TextDecoder("x-user-defined");
    expect(d.decode(new Uint8Array([0x41, 0x80]), { stream: true })).toBe("A\uF780");
    expect(d.decode(new Uint8Array([0xFF]))).toBe("\uF7FF");
  });

  test("decodes windows-1252's 0x80-0x9F as its index maps them", () => {
    const d = new TextDecoder("latin1");
    expect(d.decode(new Uint8Array([0x80, 0x81, 0x8D, 0x9F]))).toBe("€\u0081\u008DŸ");
    expect(d.decode(new Uint8Array([0xA0, 0xE9, 0xFF]))).toBe(" éÿ");
  });

  test("decodes a Radiance HDR header with the latin1 label", () => {
    const header = new Uint8Array([0x23, 0x3F, 0x52, 0x41, 0x44, 0x49, 0x41, 0x4E, 0x43, 0x45, 0x0A]);
    expect(new TextDecoder("latin1").decode(header)).toBe("#?RADIANCE\n");
  });

  test("decodes a byte the index has no code point for as U+FFFD", () => {
    expect(new TextDecoder("iso-8859-3").decode(new Uint8Array([0x41, 0xA5, 0x42]))).toBe("A�B");
  });

  test("a fatal decoder throws TypeError for a byte the index has no code point for", () => {
    expect(() => new TextDecoder("iso-8859-3", { fatal: true }).decode(new Uint8Array([0x41, 0xA5]))).toThrow(TypeError);
  });

  test("a fatal decoder decodes after an error", () => {
    const d = new TextDecoder("iso-8859-3", { fatal: true });
    expect(() => d.decode(new Uint8Array([0xA5]))).toThrow(TypeError);
    expect(d.decode(new Uint8Array([0x41, 0xA4]))).toBe("A\u00A4");
  });

  test("a fatal decoder throws for such a byte at the end of a long input", () => {
    const bytes = new Uint8Array(10000).fill(0x41);
    bytes[9999] = 0xA5;
    expect(() => new TextDecoder("iso-8859-3", { fatal: true }).decode(bytes)).toThrow(TypeError);
  });

  test("a fatal decoder decodes an encoding whose index maps every byte", () => {
    expect(new TextDecoder("windows-1252", { fatal: true }).decode(ALL_BYTES)).toBe(ASCII + HIGH_HALVES["windows-1252"]);
  });

  test("keeps the bytes of a UTF-8 byte order mark", () => {
    const bom = new Uint8Array([0xEF, 0xBB, 0xBF, 0x41]);
    expect(new TextDecoder("latin1").decode(bom)).toBe("\u00EF\u00BB\u00BFA");
  });

  test("keeps the bytes of a UTF-8 byte order mark with ignoreBOM", () => {
    const bom = new Uint8Array([0xEF, 0xBB, 0xBF, 0x41]);
    expect(new TextDecoder("latin1", { ignoreBOM: true }).decode(bom)).toBe("\u00EF\u00BB\u00BFA");
  });

  test("decodes a stream a call at a time, keeping nothing between calls", () => {
    const d = new TextDecoder("koi8-r");
    expect(d.decode(new Uint8Array([0xC1]), { stream: true })).toBe("а");
    expect(d.decode(new Uint8Array([0xC2]), { stream: true })).toBe("б");
    expect(d.decode()).toBe("");
  });

  test("reads the options' stream member", () => {
    let reads = 0;
    const options = { get stream() { reads++; return true; } };
    expect(new TextDecoder("latin1").decode(new Uint8Array([0xE9]), options)).toBe("é");
    expect(reads).toBe(1);
  });

  test("decodes an ArrayBuffer", () => {
    const buffer = new Uint8Array([0x41, 0xE9, 0x80, 0x42]).buffer;
    expect(new TextDecoder("latin1").decode(buffer)).toBe("A\u00E9\u20ACB");
  });

  test("decodes a DataView", () => {
    const buffer = new Uint8Array([0x41, 0xE9, 0x80, 0x42]).buffer;
    expect(new TextDecoder("latin1").decode(new DataView(buffer, 1, 2))).toBe("\u00E9\u20AC");
  });

  test("decodes the bytes of a view of another element type", () => {
    const buffer = new Uint8Array([0x41, 0xE9, 0x80, 0x42]).buffer;
    expect(new TextDecoder("latin1").decode(new Uint16Array(buffer, 2, 1))).toBe("\u20ACB");
  });

  test("decodes a subarray's bytes only", () => {
    const bytes = new Uint8Array([0x41, 0xE9, 0x80, 0x42]);
    expect(new TextDecoder("latin1").decode(bytes.subarray(1, 3))).toBe("\u00E9\u20AC");
  });

  test("decodes a SharedArrayBuffer", () => {
    const shared = new SharedArrayBuffer(3);
    new Uint8Array(shared).set([0x80, 0x41, 0xFF]);
    expect(new TextDecoder("latin1").decode(shared)).toBe("\u20ACA\u00FF");
  });

  test("decodes a view of a SharedArrayBuffer", () => {
    const shared = new SharedArrayBuffer(3);
    new Uint8Array(shared).set([0x80, 0x41, 0xFF]);
    expect(new TextDecoder("latin1").decode(new Uint8Array(shared, 1))).toBe("A\u00FF");
  });

  test("decodes a detached buffer as nothing", () => {
    const buffer = new Uint8Array([0x80]).buffer;
    buffer.transfer();
    expect(new TextDecoder("latin1").decode(buffer)).toBe("");
  });

  test("decodes a view of a detached buffer as nothing", () => {
    const buffer = new Uint8Array([0x80]).buffer;
    const view = new Uint8Array(buffer);
    buffer.transfer();
    expect(new TextDecoder("latin1").decode(view)).toBe("");
  });

  test("throws TypeError for a resizable buffer", () => {
    expect(() => new TextDecoder("latin1").decode(new ArrayBuffer(4, { maxByteLength: 8 }))).toThrow(TypeError);
  });

  test("decodes a long input", () => {
    const bytes = Uint8Array.from({ length: 10000 }, (_, i) => i & 0xFF);
    const all = ASCII + HIGH_HALVES["windows-1252"];
    const expected = Array.from({ length: 10000 }, (_, i) => all[i & 0xFF]).join("");
    expect(new TextDecoder("latin1").decode(bytes)).toBe(expected);
  });

  test("throws TypeError for input that is not a buffer or a view", () => {
    expect(() => new TextDecoder("latin1").decode("abc")).toThrow(TypeError);
  });
});

describe("TextDecoder.prototype.decode with UTF-16", () => {
  const le = (...units) => new Uint8Array(units.flatMap((u) => [u & 0xFF, u >> 8]));
  const be = (...units) => new Uint8Array(units.flatMap((u) => [u >> 8, u & 0xFF]));

  test("decodes UTF-16LE and UTF-16BE code units", () => {
    expect(new TextDecoder("utf-16le").decode(le(0x41, 0xE9, 0x20AC))).toBe("Aé€");
    expect(new TextDecoder("utf-16be").decode(be(0x41, 0xE9, 0x20AC))).toBe("Aé€");
  });

  test("decodes a surrogate pair as one code point", () => {
    expect(new TextDecoder("utf-16le").decode(le(0xD83D, 0xDE00))).toBe("\u{1F600}");
    expect(new TextDecoder("utf-16be").decode(be(0xD83D, 0xDE00))).toBe("\u{1F600}");
  });

  test("decodes a lone trail surrogate as U+FFFD", () => {
    expect(new TextDecoder("utf-16le").decode(le(0x41, 0xDE00, 0x42))).toBe("A�B");
  });

  test("decodes a lead surrogate before another code unit as U+FFFD, then decodes that code unit", () => {
    expect(new TextDecoder("utf-16le").decode(le(0xD83D, 0x41))).toBe("�A");
    expect(new TextDecoder("utf-16le").decode(le(0xD83D, 0xD83D, 0xDE00))).toBe("�\u{1F600}");
  });

  test("decodes a lead surrogate at the end as U+FFFD", () => {
    expect(new TextDecoder("utf-16le").decode(le(0x41, 0xD83D))).toBe("A�");
  });

  test("decodes a lead surrogate and one byte at the end as one U+FFFD", () => {
    const bytes = new Uint8Array([0x3D, 0xD8, 0x41]);
    expect(new TextDecoder("utf-16le").decode(bytes)).toBe("�");
  });

  test("decodes an odd byte at the end as U+FFFD", () => {
    expect(new TextDecoder("utf-16le").decode(new Uint8Array([0x41, 0x00, 0x42]))).toBe("A�");
    expect(new TextDecoder("utf-16be").decode(new Uint8Array([0x00]))).toBe("�");
  });

  test("keeps an odd byte across streamed calls", () => {
    const d = new TextDecoder("utf-16le");
    expect(d.decode(new Uint8Array([0x41]), { stream: true })).toBe("");
    expect(d.decode(new Uint8Array([0x00, 0x42]), { stream: true })).toBe("A");
    expect(d.decode(new Uint8Array([0x00]))).toBe("B");
  });

  test("keeps a lead surrogate across streamed calls", () => {
    const d = new TextDecoder("utf-16be");
    const bytes = be(0xD83D, 0xDE00);
    expect(d.decode(bytes.subarray(0, 2), { stream: true })).toBe("");
    expect(d.decode(bytes.subarray(2, 3), { stream: true })).toBe("");
    expect(d.decode(bytes.subarray(3))).toBe("\u{1F600}");
  });

  test("decodes what a stream kept as an error when the stream ends", () => {
    const d = new TextDecoder("utf-16le");
    expect(d.decode(le(0xD83D), { stream: true })).toBe("");
    expect(d.decode()).toBe("�");
    expect(d.decode(le(0x41))).toBe("A");
  });

  test("a fatal decoder throws TypeError for a lone surrogate or an odd byte", () => {
    expect(() => new TextDecoder("utf-16le", { fatal: true }).decode(le(0xDE00))).toThrow(TypeError);
    expect(() => new TextDecoder("utf-16le", { fatal: true }).decode(le(0xD83D))).toThrow(TypeError);
    expect(() => new TextDecoder("utf-16be", { fatal: true }).decode(new Uint8Array([0]))).toThrow(TypeError);
  });

  test("a fatal decoder decodes after an error", () => {
    const d = new TextDecoder("utf-16le", { fatal: true });
    expect(() => d.decode(le(0x41, 0xDE00))).toThrow(TypeError);
    expect(d.decode(le(0x42))).toBe("B");
  });

  test("strips a byte order mark at the start unless ignoreBOM is set", () => {
    expect(new TextDecoder("utf-16le").decode(le(0xFEFF, 0x41))).toBe("A");
    expect(new TextDecoder("utf-16be").decode(be(0xFEFF, 0x41))).toBe("A");
    expect(new TextDecoder("utf-16le", { ignoreBOM: true }).decode(le(0xFEFF, 0x41))).toBe("﻿A");
  });

  test("keeps a byte order mark in the other byte order, which decodes as U+FFFE", () => {
    expect(new TextDecoder("utf-16le").decode(be(0xFEFF, 0x41))).toBe("￾䄀");
  });

  test("decodes a long input across the host's chunks", () => {
    const units = Array.from({ length: 10000 }, (_, i) => 0x41 + (i % 26));
    expect(new TextDecoder("utf-16le").decode(le(...units))).toBe(String.fromCharCode(...units));
  });
});
