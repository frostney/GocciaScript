/*---
description: String.prototype.split works correctly
features: [String.prototype.split]
---*/

test("String.prototype.split splits strings", () => {
  const str = "hello world";
  expect(str.split(" ")).toEqual(["hello", "world"]);
  expect("a-b-c".split("-")).toEqual(["a", "b", "c"]);
  expect(str.split("")).toEqual([
    "h",
    "e",
    "l",
    "l",
    "o",
    " ",
    "w",
    "o",
    "r",
    "l",
    "d",
  ]);
  expect("  hello world  ".split(" ")).toEqual([
    "",
    "",
    "hello",
    "world",
    "",
    "",
  ]);
});

test("String.prototype.split with spaces and empty strings", () => {
  const str = "  hello world  ";
  expect(str.split(" ")).toEqual(["", "", "hello", "world", "", ""]);
  expect("".split("")).toEqual([]);
  expect("".split(" ")).toEqual([""]);
  expect(" ".split("")).toEqual([" "]);
  expect("  ".split("")).toEqual([" ", " "]);
});

test("String.prototype.split with limits", () => {
  expect("a,b,c,d".split(",", 2)).toEqual(["a", "b"]);
  expect("a,b,c,d".split(",", 0)).toEqual([]);
  expect("hello world".split("", 3)).toEqual(["h", "e", "l"]);
  expect("one-two-three".split("-", 1)).toEqual(["one"]);
});

test("String.prototype.split edge cases", () => {
  expect("hello".split(null)).toEqual(["hello"]);
  expect("hello".split(undefined)).toEqual(["hello"]);
  expect("hello".split(0)).toEqual(["hello"]);
  expect("hello".split(2)).toEqual(["hello"]);
  expect("hello".split(NaN)).toEqual(["hello"]);
  expect("hello".split(Infinity)).toEqual(["hello"]);
  expect("hello".split(-Infinity)).toEqual(["hello"]);
  expect("hello".split(true)).toEqual(["hello"]);
  expect("hello".split(false)).toEqual(["hello"]);
  expect("hello".split({})).toEqual(["hello"]);
  expect("hello".split([])).toEqual(["h", "e", "l", "l", "o"]);
});

test("String.prototype.split with limits and edge cases", () => {
  expect("".split("", 5)).toEqual([]);
  expect("abc".split("", 0)).toEqual([]);
  expect("a,b,c".split(",", 10)).toEqual(["a", "b", "c"]);
  expect("a,b,c".split(",", undefined)).toEqual(["a", "b", "c"]);
  expect("a,b,c".split(",", NaN)).toEqual([]);
  expect("a,b,c".split(",", Infinity)).toEqual([]);
  expect("a,b,c".split(",", -Infinity)).toEqual([]);
  expect("a,b,c".split(",", 4294967297)).toEqual(["a"]);
  expect("a,b,c".split(",", -4294967295)).toEqual(["a"]);
});

test("String.prototype.split supports regex separators", () => {
  expect("a,b;c".split(/[;,]/)).toEqual(["a", "b", "c"]);
  expect("ab1cd2".split(/(\d)/)).toEqual(["ab", "1", "cd", "2", ""]);
  expect("a,b,c".split(/,/, 2)).toEqual(["a", "b"]);
  expect("a,b,c".split(/,/, undefined)).toEqual(["a", "b", "c"]);
  expect("a,b,c".split(/,/, Infinity)).toEqual([]);
  expect("ab".split(/(?:)/)).toEqual(["a", "b"]);
});

test("String.prototype.split dispatches through Symbol.split", () => {
  const splitter = {
    [Symbol.split](input, limit) {
      expect(input).toBe("abc");
      expect(limit).toBe(2);
      return ["custom", "split"];
    },
  };

  expect("abc".split(splitter, 2)).toEqual(["custom", "split"]);
});

test("Symbol.split fires before ToString on the receiver (ES2026 §22.1.3.23 step 2)", () => {
  let poisoned = false;
  let splitterFired = false;
  const poison = { toString() { poisoned = true; return ""; } };
  const splitter = {
    [Symbol.split]() { splitterFired = true; return []; },
  };
  "".split.call(poison, splitter);
  expect(splitterFired).toBe(true);
  expect(poisoned).toBe(false);
});

test("Symbol.split receives O directly, not a stringified copy", () => {
  const receiver = { tag: "unique-receiver" };
  let receivedThis;
  const splitter = {
    [Symbol.split](o) { receivedThis = o; return []; },
  };
  "".split.call(receiver, splitter);
  expect(receivedThis).toBe(receiver);
});

test("split throws TypeError when called on null or undefined", () => {
  expect(() => "".split.call(null, ",")).toThrow(TypeError);
  expect(() => "".split.call(undefined, ",")).toThrow(TypeError);
});

const hasGocciaGc =
  typeof Goccia !== "undefined" && typeof Goccia.gc === "function";

const fillNurseryNear = (targetBytes) => {
  const start = Goccia.gc.bytesAllocated;
  let prev = start;
  for (const _ of Array.from({ length: 34 })) {
    const chunk = "x".repeat(125000);
    const cur = Goccia.gc.bytesAllocated;
    if (cur < prev || cur - start >= targetBytes - 300000 || chunk.length === 0)
      break;
    prev = cur;
  }
  for (const _ of Array.from({ length: 80 })) {
    const chunk = "x".repeat(2000);
    const cur = Goccia.gc.bytesAllocated;
    if (cur < prev || cur - start >= targetBytes || chunk.length === 0) break;
    prev = cur;
  }
};

const nurseryFillTargets = [8340000, 8360000, 8375000];

test.runIf(hasGocciaGc)(
  "String.prototype.split with a RegExp returns all pieces across a collection",
  () => {
    for (const target of nurseryFillTargets) {
      const base = "ab,".repeat(2000) + "ab,";
      Goccia.gc();
      const input = base + "z";
      fillNurseryNear(target);
      const parts = input.split(/,/);
      expect(parts.length).toBe(2002);
      expect(parts[0]).toBe("ab");
      expect(parts[2000]).toBe("ab");
      expect(parts[2001]).toBe("z");
    }
  }
);

test.runIf(hasGocciaGc)(
  "String.prototype.split with a capturing RegExp returns all pieces and captures across a collection",
  () => {
    for (const target of nurseryFillTargets) {
      const base = "a::::".repeat(2000) + "a::::";
      Goccia.gc();
      const input = base + "z";
      fillNurseryNear(target);
      const parts = input.split(/(::::)/);
      expect(parts.length).toBe(4003);
      expect(parts[0]).toBe("a");
      expect(parts[1]).toBe("::::");
      expect(parts[4001]).toBe("::::");
      expect(parts[4002]).toBe("z");
    }
  }
);

test.runIf(hasGocciaGc)(
  "String.prototype.split with a RegExp and limit returns all pieces up to the limit across a collection",
  () => {
    for (const target of nurseryFillTargets) {
      const base = "ab,".repeat(2000) + "ab,";
      Goccia.gc();
      const input = base + "z";
      fillNurseryNear(target);
      const parts = input.split(/,/, 2000);
      expect(parts.length).toBe(2000);
      expect(parts[0]).toBe("ab");
      expect(parts[1999]).toBe("ab");
    }
  }
);
