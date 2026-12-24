/*---
description: JSON.parse converts JSON strings to JavaScript values
features: [JSON.parse]
---*/

test("JSON.parse basic values", () => {
  expect(JSON.parse("42")).toBe(42);
  expect(JSON.parse('"hello"')).toBe("hello");
  expect(JSON.parse("true")).toBeTruthy();
  expect(JSON.parse("false")).toBeFalsy();
  expect(JSON.parse("null")).toBeNull();
});

test("JSON.parse rounds decimal numbers directly to binary64", () => {
  expect(JSON.parse("0.30000000000000004")).toBe(0.1 + 0.2);
  expect(JSON.parse("9007199254740993")).toBe(9007199254740992);
  expect(JSON.parse("2.4703282292062327e-324")).toBe(0);
  expect(JSON.parse("2.4703282292062328e-324")).toBe(Number.MIN_VALUE);
  expect(JSON.parse("1.7976931348623158e308")).toBe(Number.MAX_VALUE);
  expect(JSON.parse("1.7976931348623159e308")).toBe(Infinity);
});

test("JSON.parse has the spec function length", () => {
  expect(JSON.parse.length).toBe(2);
  const descriptor = Object.getOwnPropertyDescriptor(JSON.parse, "length");
  expect(descriptor.writable).toBe(false);
  expect(descriptor.enumerable).toBe(false);
  expect(descriptor.configurable).toBe(true);
});

test("JSON.parse applies ToString to the text argument", () => {
  expect(JSON.parse(42)).toBe(42);
  expect(JSON.parse(true)).toBe(true);
  expect(JSON.parse(null)).toBe(null);
  expect(() => JSON.parse()).toThrow(SyntaxError);
  expect(() => JSON.parse(undefined)).toThrow(SyntaxError);
});

test("JSON.parse objects", () => {
  const json = '{"name":"Alice","age":30,"active":true}';
  const obj = JSON.parse(json);
  expect(obj.name).toBe("Alice");
  expect(obj.age).toBe(30);
  expect(obj.active).toBeTruthy();
});

test("JSON.parse arrays", () => {
  const json = '[1,"hello",true,null]';
  const arr = JSON.parse(json);
  expect(arr.length).toBe(4);
  expect(arr[0]).toBe(1);
  expect(arr[1]).toBe("hello");
  expect(arr[2]).toBeTruthy();
  expect(arr[3]).toBeNull();
});

test("JSON.parse nested objects", () => {
  const obj = JSON.parse('{"a":{"b":1}}');
  expect(obj.a.b).toBe(1);
});

// The parser polls the run's limits every 1,024 values and every 4,096 code
// units of a string; a parse that spans many polls reads the same values.
const manyPollsRows = () => Array.from({ length: 5000 }, (_, i) => ({ id: i, tags: ["t" + i, i % 2 === 0], none: null }));

test("JSON.parse reads every value of a text longer than many polls", () => {
  const text = JSON.stringify(manyPollsRows());
  const parsed = JSON.parse(text);
  expect(parsed.length).toBe(5000);
  expect(parsed[0]).toEqual({ id: 0, tags: ["t0", true], none: null });
  expect(parsed[4999]).toEqual({ id: 4999, tags: ["t4999", false], none: null });
  expect(JSON.stringify(parsed)).toBe(text);
});

test("JSON.parse hands a reviver every value and its source text in a text longer than many polls", () => {
  const text = JSON.stringify(manyPollsRows());
  const revived = JSON.parse(text, (key, value, context) => (key === "id" ? Number(context.source) * 2 : value));
  expect(revived.length).toBe(5000);
  expect(revived[4999].id).toBe(9998);
  expect(revived[4999].tags).toEqual(["t4999", false]);
});

test("JSON.parse reads a string without escapes longer than many polls", () => {
  const plain = "a".repeat(4096 * 3 + 7);
  expect(JSON.parse(JSON.stringify(plain))).toBe(plain);
});

test("JSON.parse reads a string whose escapes start on either side of a poll", () => {
  for (const before of [4094, 4095, 4096, 4097, 8191]) {
    const value = "b".repeat(before) + "\n\"\\" + "é".repeat(5000) + "\t";
    expect(JSON.parse(JSON.stringify(value))).toBe(value);
  }
});

test("JSON.parse reads a Unicode escape on either side of a poll", () => {
  for (const before of [4094, 4095, 4096, 4097, 8191]) {
    expect(JSON.parse('"' + "c".repeat(before) + '\\u0041"')).toBe("c".repeat(before) + "A");
  }
});

test("JSON.parse throws on an unterminated string without escapes longer than many polls", () => {
  expect(() => JSON.parse('"' + "d".repeat(10000))).toThrow(SyntaxError);
});

test("JSON.parse throws on an unterminated string with an escape longer than many polls", () => {
  expect(() => JSON.parse('"' + "d".repeat(10000) + "\\n" + "e".repeat(10000))).toThrow(SyntaxError);
});

test("JSON.parse skips leading, internal and trailing whitespace longer than many polls", () => {
  const ws = " \t\r\n".repeat(2500);
  const parsed = JSON.parse(`${ws}{${ws}"a"${ws}:${ws}[${ws}1${ws},${ws}2${ws}]${ws}}${ws}`);
  expect(parsed).toEqual({ a: [1, 2] });
});

test("JSON.parse reads long numbers that overflow to Infinity and -Infinity across polls", () => {
  expect(JSON.parse("1".repeat(5000))).toBe(Infinity);
  expect(JSON.parse("-" + "1".repeat(5000))).toBe(-Infinity);
  expect(JSON.parse("1".repeat(5000) + ".5")).toBe(Infinity);
});

test("JSON.parse reads long zero decimals with signed zero preserved across polls", () => {
  expect(Object.is(JSON.parse("0." + "0".repeat(5000)), 0)).toBe(true);
  expect(Object.is(JSON.parse("-0." + "0".repeat(5000)), -0)).toBe(true);
  expect(Object.is(JSON.parse("-0." + "0".repeat(5000) + "1"), -0)).toBe(true);
});

test("JSON.parse reads long numbers whose digits and exponent cancel to a finite value", () => {
  expect(JSON.parse("0." + "0".repeat(5000) + "125e5003")).toBe(125);
  expect(JSON.parse("1" + "0".repeat(5000) + "e-5000")).toBe(1);
  expect(JSON.parse("1.5e+" + "0".repeat(5000) + "2")).toBe(150);
  expect(JSON.parse("1.5e-" + "0".repeat(5000) + "1")).toBe(0.15);
  for (const zeros of [1020, 1021, 1022, 1023, 1024, 1025]) {
    expect(JSON.parse("0." + "0".repeat(zeros) + "5e" + (zeros + 1))).toBe(5);
    expect(JSON.parse("1" + "0".repeat(zeros) + ".5e-" + zeros)).toBe(1);
  }
});

test("JSON.parse rounds the exact 768-digit binary64 subnormal midpoint with trailing zeros or a sticky digit", () => {
  // 2^-1075 = 5^1075 * 10^-1075 (768 significant digits, exact midpoint between 0 and Number.MIN_VALUE).
  const halfMin =
    "2.47032822920623272088284396434110686182529901307162382212792841250337753635104375932649918180817996" +
    "1898982823477228588654633283551779698981993873980053909390631503565951557022639229085839244910518443" +
    "5931802849936536152500319370457678249219365623669863658480757001585769269903706311928279558551332927" +
    "8343384093519780155312465972635795746227664652728272200563740064854999770965994704540208281662262378" +
    "5739345073633900796776193057750674017632467360096895134053553745851666113422376667860416215968046191" +
    "4467291840300530057530849048765391711386591646239524912623653881879636239373280423891018672348497668" +
    "2350898633885879256283027559956575244555072551893136908362547791869486679949683240497058210285131854" +
    "51396213837722826145437693412532098591327667236328125";
  expect(JSON.parse(halfMin + "0".repeat(1000) + "e-324")).toBe(0);
  expect(JSON.parse(halfMin + "0".repeat(1000) + "1e-324")).toBe(Number.MIN_VALUE);
});

test("JSON.parse hands a reviver the full source text of a long number", () => {
  const raw = "1" + "0".repeat(5000) + "e-5000";
  let seenSource = "";
  const revived = JSON.parse(raw, (_key, value, context) => {
    seenSource = context.source;
    return value;
  });
  expect(revived).toBe(1);
  expect(seenSource).toBe(raw);
});

test("JSON.parse throws on malformed long numbers", () => {
  expect(() => JSON.parse("1".repeat(5000) + ".")).toThrow(SyntaxError);
  expect(() => JSON.parse("1".repeat(5000) + "e+")).toThrow(SyntaxError);
  expect(() => JSON.parse("0" + "1".repeat(5000))).toThrow(SyntaxError);
});

// The grammar has no nesting limit. The engine parses containers thousands
// deep, and past its nesting bound (10,000) or the thread's native stack guard
// it throws a RangeError instead of exhausting the native stack.
test("JSON.parse reads deeply nested containers", () => {
  const depth = 5000;
  const value = JSON.parse("[".repeat(depth) + "0" + "]".repeat(depth));
  expect(JSON.stringify(value)).toBe("[".repeat(depth) + "0" + "]".repeat(depth));
  expect(value.flat(Infinity)).toEqual([0]);
});

test("JSON.parse past the engine's nesting bound throws a RangeError", () => {
  expect(() => JSON.parse("[".repeat(100000) + "]".repeat(100000))).toThrow(RangeError);
});

test("JSON.parse of objects nested past the engine's nesting bound throws a RangeError", () => {
  expect(() => JSON.parse('{"a":'.repeat(12000) + "0" + "}".repeat(12000))).toThrow(RangeError);
});

// The parser refuses deep text before a reviver runs, so the reviver walk meets
// a value nested past the bound only when the reviver itself puts one in.
test("JSON.parse reviver introducing a cycle throws a RangeError", () => {
  const helper = {
    revive(key, value) {
      if (key === "a") {
        delete this.a;
        this.b = this;
      }
      return value;
    },
  };
  expect(() => JSON.parse('{"a":1,"b":2}', helper.revive)).toThrow(RangeError);
});

test("JSON.parse reviver replacing a sibling with a deeply nested value throws a RangeError", () => {
  const deep = Array(25000).fill(0).reduce((child) => [child], 0);
  const helper = {
    revive(key, value) {
      if (key === "a") {
        this.b = deep;
      }
      return value;
    },
  };
  expect(() => JSON.parse('{"a":1,"b":2}', helper.revive)).toThrow(RangeError);
});

test("JSON.parse revives the next text after a reviver's value was nested too deep", () => {
  const deep = Array(25000).fill(0).reduce((child) => [child], 0);
  const helper = {
    revive(key, value) {
      if (key === "a") {
        this.b = deep;
      }
      return value;
    },
  };
  let refused = false;
  try {
    JSON.parse('{"a":1,"b":2}', helper.revive);
  } catch (error) {
    refused = error instanceof RangeError;
  }
  const doubled = JSON.parse('{"a":[1,{"b":2}]}', (key, value) =>
    typeof value === "number" ? value * 2 : value,
  );
  expect([refused, doubled]).toEqual([true, { a: [2, { b: 4 }] }]);
});

test("JSON.parse empty structures", () => {
  const obj = JSON.parse("{}");
  expect(Object.keys(obj).length).toBe(0);
  const arr = JSON.parse("[]");
  expect(arr.length).toBe(0);
});

test("JSON.parse with escape sequences", () => {
  expect(JSON.parse('"hello\\nworld"')).toBe("hello\nworld");
  expect(JSON.parse('"tab\\there"')).toBe("tab\there");
});

test("JSON.parse unicode escape sequences", () => {
  expect(JSON.parse('"\\u0041"')).toBe("A");
  expect(JSON.parse('"\\u00e9"')).toBe("\u00e9");
  expect(JSON.parse('"caf\\u00e9"')).toBe("caf\u00e9");
  expect(JSON.parse('"\\u4e16\\u754c"')).toBe("\u4e16\u754c");
});

test("JSON.parse surrogate pairs", () => {
  const result = JSON.parse('"\\uD83D\\uDE00"');
  expect(result.length).toBeGreaterThan(0);
  expect(result).toBe("\uD83D\uDE00");
});

test("JSON.parse high surrogate without low surrogate", () => {
  const result = JSON.parse('"\\uD83Dabc"');
  expect(result.length).toBeGreaterThan(0);
});

test("JSON.parse throws on invalid JSON", () => {
  expect(() => JSON.parse("undefined")).toThrow(SyntaxError);
  expect(() => JSON.parse("{invalid}")).toThrow(SyntaxError);
  expect(() => JSON.parse("")).toThrow(SyntaxError);
});

test("JSON.parse throws on unterminated object", () => {
  expect(() => JSON.parse('{"a": 1')).toThrow(SyntaxError);
  expect(() => JSON.parse('{"a": 1, "b": 2')).toThrow(SyntaxError);
});

test("JSON.parse throws on unterminated array", () => {
  expect(() => JSON.parse("[1, 2")).toThrow(SyntaxError);
  expect(() => JSON.parse("[1, [2, 3")).toThrow(SyntaxError);
});

test("JSON.parse throws on unterminated string", () => {
  expect(() => JSON.parse('"hello')).toThrow(SyntaxError);
  expect(() => JSON.parse('{"key": "value')).toThrow(SyntaxError);
});

test("JSON.parse throws on trailing comma", () => {
  expect(() => JSON.parse("[1, 2,]")).toThrow(SyntaxError);
  expect(() => JSON.parse('{"a": 1,}')).toThrow(SyntaxError);
});

test("JSON.parse throws on invalid number formats", () => {
  expect(() => JSON.parse("+1")).toThrow(SyntaxError);
  expect(() => JSON.parse(".5")).toThrow(SyntaxError);
  expect(() => JSON.parse("01")).toThrow(SyntaxError);
});

test("JSON.parse throws on single quotes", () => {
  expect(() => JSON.parse("'hello'")).toThrow(SyntaxError);
  expect(() => JSON.parse("{'a': 1}")).toThrow(SyntaxError);
});

test("JSON.parse remains strict about JSON5-only syntax", () => {
  expect(() => JSON.parse("{unquoted: 1}")).toThrow(SyntaxError);
  expect(() => JSON.parse("{\"a\": 1,}")).toThrow(SyntaxError);
  expect(() => JSON.parse("// comment\n{\"a\":1}")).toThrow(SyntaxError);
  expect(() => JSON.parse("0x10")).toThrow(SyntaxError);
  expect(() => JSON.parse("Infinity")).toThrow(SyntaxError);
});

test("JSON.parse with reviver transforms values", () => {
  const result = JSON.parse('{"a":1,"b":2}', (key, value) => {
    if (typeof value === "number") {
      return value * 2;
    }
    return value;
  });
  expect(result.a).toBe(2);
  expect(result.b).toBe(4);
});

// InternalizeJSONProperty walks an object value's keys with
// EnumerableOwnProperties, so a typed array a reviver stores ahead of the walk
// has each of its elements revived.
test("JSON.parse reviver walks the elements of a typed array it stores", () => {
  const keys = [];
  const reviver = {
    revive(key, value) {
      keys.push(key);
      if (key === "a") {
        this.b = new Uint8Array([9, 8]);
      }
      if (key === "0") {
        return 7;
      }
      return value;
    },
  }.revive;

  const result = JSON.parse('{"a":1,"b":2}', reviver);
  expect(keys).toEqual(["a", "0", "1", "b", ""]);
  expect(result.b[0]).toBe(7);
  expect(result.b[1]).toBe(8);
});

test("JSON.parse reviver can remove properties", () => {
  const result = JSON.parse('{"a":1,"b":2,"c":3}', (key, value) => {
    if (key === "b") {
      return undefined;
    }
    return value;
  });
  expect(result.a).toBe(1);
  expect(result.c).toBe(3);
  expect(result.b).toBeUndefined();
});

test("JSON.parse reviver receives key and value", () => {
  const keys = [];
  JSON.parse('{"x":10}', (key, value) => {
    keys.push(key);
    return value;
  });
  expect(keys.length).toBe(2);
  expect(keys[0]).toBe("x");
  expect(keys[1]).toBe("");
});

test("JSON.parse reviver works with arrays", () => {
  const result = JSON.parse("[1,2,3]", (key, value) => {
    if (typeof value === "number") {
      return value + 10;
    }
    return value;
  });
  expect(result[0]).toBe(11);
  expect(result[1]).toBe(12);
  expect(result[2]).toBe(13);
});

test("JSON.parse reviver returning undefined deletes array elements", () => {
  const result = JSON.parse("[1,2,3]", (key, value) => {
    if (key === "1") {
      return undefined;
    }
    return value;
  });

  expect(result.length).toBe(3);
  expect(0 in result).toBe(true);
  expect(1 in result).toBe(false);
  expect(2 in result).toBe(true);
  expect(result[1]).toBe(undefined);
});

test("JSON.parse reviver is called with the holder as this", () => {
  const holders = [];
  const helper = {
    reviver(key, value) {
      if (key === "a" || key === "0") {
        holders.push(this);
      }
      return value;
    },
  };
  const obj = JSON.parse('{"a":1}', helper.reviver);
  const arr = JSON.parse("[1]", helper.reviver);

  expect(holders[0]).toBe(obj);
  expect(holders[1]).toBe(arr);
});

test("JSON.parse reviver visits nested properties before parents", () => {
  const keys = [];

  JSON.parse('{"outer":{"inner":1},"list":[2]}', (key, value) => {
    keys.push(key);
    return value;
  });

  expect(keys).toEqual(["inner", "outer", "0", "list", ""]);
});

test("JSON.parse reviver rethrows the original thrown value", () => {
  const marker = new RangeError("reviver boom");
  let caught;

  try {
    JSON.parse('{"a":1}', () => {
      throw marker;
    });
  } catch (error) {
    caught = error;
  }

  expect(caught).toBe(marker);
});

test("JSON.parse reviver receives context with source for number", () => {
  let receivedSource;
  JSON.parse("42", (key, value, context) => {
    if (key === "") {
      receivedSource = context.source;
    }
    return value;
  });
  expect(receivedSource).toBe("42");
});

test("JSON.parse reviver receives context with source for string", () => {
  let receivedSource;
  JSON.parse('"hello"', (key, value, context) => {
    if (key === "") {
      receivedSource = context.source;
    }
    return value;
  });
  expect(receivedSource).toBe('"hello"');
});

test("JSON.parse reviver receives context with source for boolean and null", () => {
  const sources = [];
  JSON.parse("[true, false, null]", (key, value, context) => {
    if (key !== "") {
      sources.push(context.source);
    }
    return value;
  });
  expect(sources).toEqual(["true", "false", "null"]);
});

test("JSON.parse reviver context has no source for objects and arrays", () => {
  const contextHasSource = [];
  JSON.parse('{"a":{"b":1},"c":[2]}', (key, value, context) => {
    if (key !== "") {
      contextHasSource.push({ key, has: "source" in context });
    }
    return value;
  });
  expect(contextHasSource).toEqual([
    { key: "b", has: true },
    { key: "a", has: false },
    { key: "0", has: true },
    { key: "c", has: false },
  ]);
});

test("JSON.parse reviver source preserves raw JSON text", () => {
  const sources = {};
  JSON.parse('{"a":"caf\\u00e9","b":1e2,"c":-0}', (key, value, context) => {
    if (key !== "" && context.source !== undefined) {
      sources[key] = context.source;
    }
    return value;
  });
  expect(sources.a).toBe('"caf\\u00e9"');
  expect(sources.b).toBe("1e2");
  expect(sources.c).toBe("-0");
});

test("JSON.parse reviver source for nested array primitives", () => {
  const sources = [];
  JSON.parse("[[1, 2], [3]]", (key, value, context) => {
    if (context.source !== undefined) {
      sources.push(context.source);
    }
    return value;
  });
  expect(sources).toEqual(["1", "2", "3"]);
});

test("JSON.parse reviver source for root primitive", () => {
  const rootSources = [];
  const check = (json) => {
    JSON.parse(json, (key, value, context) => {
      if (key === "") {
        rootSources.push(context.source);
      }
      return value;
    });
  };
  check("42");
  check('"text"');
  check("true");
  check("null");
  expect(rootSources).toEqual(["42", '"text"', "true", "null"]);
});

test("JSON.parse reviver context is always an object", () => {
  const contextTypes = [];
  JSON.parse('{"a":1}', (key, value, context) => {
    contextTypes.push(typeof context);
    return value;
  });
  expect(contextTypes).toEqual(["object", "object"]);
});

test("JSON.parse reviver source with decimal numbers", () => {
  let src;
  JSON.parse("3.14", (key, value, context) => {
    if (key === "") {
      src = context.source;
    }
    return value;
  });
  expect(src).toBe("3.14");
});

test("JSON.parse reviver source with negative numbers", () => {
  let src;
  JSON.parse("-42", (key, value, context) => {
    if (key === "") {
      src = context.source;
    }
    return value;
  });
  expect(src).toBe("-42");
});

test("JSON.parse reviver source text is reentrant", () => {
  const outerSources = [];
  const result = JSON.parse('{"a":1,"b":2}', (key, value, context) => {
    if (key !== "") {
      outerSources.push(context.source);
      // Nested JSON.parse with its own reviver must not clobber outer state.
      const inner = JSON.parse('"nested"', (k, v, ctx) => {
        expect(ctx.source).toBe('"nested"');
        return v;
      });
      expect(inner).toBe("nested");
    }
    return value;
  });
  expect(outerSources).toEqual(["1", "2"]);
  expect(result.a).toBe(1);
  expect(result.b).toBe(2);
});

// The reviver is user code, so it is a GC safe point. The synthetic wrapper
// holding the parsed tree, the value being internalized, and the source-text
// context object are all held in native locals that are not roots. The
// allocation churn after each gc() is what makes a freed slot observable.
describe.runIf(typeof Goccia !== "undefined")("explicit GC during parse", () => {
  const churn = () => {
    Goccia.gc();
    let total = 0;
    for (const i of [1, 2, 3, 4, 5, 6, 7, 8, 9, 10]) {
      const scratch = { a: i * 7.5, b: [i, i + 1], c: "x" + i };
      total += scratch.a + scratch.b[0];
    }
    return total;
  };

  test("keeps the wrapper and parsed tree alive when the reviver collects", () => {
    const result = JSON.parse('{"a":{"b":[1,2]},"c":3}', (key, value) => {
      churn();
      return value;
    });

    expect(result).toEqual({ a: { b: [1, 2] }, c: 3 });
  });

  test("keeps the source-text context alive when the reviver collects", () => {
    const sources = [];
    const result = JSON.parse('{"a":1,"b":2}', (key, value, context) => {
      churn();
      if (key !== "") {
        sources.push(context.source);
      }
      return value;
    });

    expect(sources).toEqual(["1", "2"]);
    expect(result).toEqual({ a: 1, b: 2 });
  });
});

test("JSON.parse rounds the smallest subnormal midpoint accurately", () => {
  const minMidDigits = (5n ** 1075n).toString();
  const minMid = minMidDigits[0] + "." + minMidDigits.slice(1);
  expect(JSON.parse(minMid + "0".repeat(1000) + "e-324")).toBe(0);
  expect(JSON.parse(minMid + "0".repeat(1000) + "1e-324")).toBe(Number.MIN_VALUE);
});

test("JSON.parse rounds the overflow midpoint around Number.MAX_VALUE", () => {
  const overflowMid = (((1n << 54n) - 1n) * (1n << 970n)).toString();
  const overflowBelow = ((((1n << 54n) - 1n) * (1n << 970n)) - 1n).toString();
  expect(JSON.parse(overflowMid + "." + "0".repeat(1000))).toBe(Infinity);
  expect(JSON.parse(overflowBelow + "." + "9".repeat(1000))).toBe(Number.MAX_VALUE);
});

test("JSON.parse converts long fractional and negative-exponent decimals", () => {
  expect(JSON.parse("0." + "1".repeat(50000))).toBe(1 / 9);
  expect(JSON.parse("1".repeat(50000) + "e-50000")).toBe(1 / 9);
});

test("JSON.parse converts decimals whose exponent past 1,000,000 is cancelled by zeros", () => {
  const millionOneZeros = "0".repeat(1000001);
  expect(JSON.parse("0." + millionOneZeros + "1e1000001")).toBe(0.1);
  expect(JSON.parse("1" + millionOneZeros + "e-1000001")).toBe(1);
});

test("JSON.parse gives Infinity or zero, with the sign kept, for an exponent with no digits to cancel it", () => {
  expect(JSON.parse("1e100000000000000000000")).toBe(Infinity);
  expect(Object.is(JSON.parse("-1e-100000000000000000000"), -0)).toBe(true);
});
