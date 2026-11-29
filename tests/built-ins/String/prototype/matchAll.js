/*---
description: String.prototype.matchAll with regex arguments
features: [String.prototype.matchAll, Iterator]
---*/

test("matchAll returns an iterator of match arrays", () => {
  const matches = [];

  for (const match of "ababa".matchAll(/(a)(b)/g)) {
    matches.push([match[0], match[1], match[2], match.index]);
  }

  expect(matches).toEqual([
    ["ab", "a", "b", 0],
    ["ab", "a", "b", 2],
  ]);
});

test("matchAll requires a global regex", () => {
  expect(() => {
    "hello".matchAll(/l/);
  }).toThrow(TypeError);
});

test("matchAll without an argument uses an empty global regex", () => {
  const matches = [];

  for (const match of "ab".matchAll()) {
    matches.push(match[0]);
  }

  expect(matches).toEqual(["", "", ""]);
});

test("matchAll coerces string arguments to a global regex", () => {
  const matches = [];

  for (const match of "hello".matchAll("l")) {
    matches.push([match[0], match.index]);
  }

  expect(matches).toEqual([
    ["l", 2],
    ["l", 3],
  ]);
});

test("matchAll dispatches through Symbol.matchAll", () => {
  const matcher = {
    [Symbol.matchAll](input) {
      expect(input).toBe("abc");
      return ["custom matchAll"];
    },
  };

  expect("abc".matchAll(matcher)).toEqual(["custom matchAll"]);
});

test("matchAll is lazy - partial consumption does not compute all matches", () => {
  const iter = "aaa".matchAll(/a/g);
  const first = iter.next();
  expect(first.done).toBe(false);
  expect(first.value[0]).toBe("a");
  expect(first.value.index).toBe(0);

  const second = iter.next();
  expect(second.done).toBe(false);
  expect(second.value.index).toBe(1);
});

test("matchAll iterator returns done after all matches consumed", () => {
  const iter = "ab".matchAll(/a/g);
  const first = iter.next();
  expect(first.done).toBe(false);
  expect(first.value[0]).toBe("a");

  const second = iter.next();
  expect(second.done).toBe(true);
  expect(second.value).toBe(undefined);
});

test("matchAll iterator works with spread", () => {
  const matches = [...("hello".matchAll(/l/g))];
  expect(matches.length).toBe(2);
  expect(matches[0][0]).toBe("l");
  expect(matches[0].index).toBe(2);
  expect(matches[1].index).toBe(3);
});

test("matchAll iterator works with for-of", () => {
  const indices = [];
  for (const match of "abab".matchAll(/a/g)) {
    indices.push(match.index);
  }
  expect(indices).toEqual([0, 2]);
});

test("matchAll with capture groups in lazy iteration", () => {
  const iter = "a1b2".matchAll(/([a-z])(\d)/g);

  const first = iter.next();
  expect(first.value[0]).toBe("a1");
  expect(first.value[1]).toBe("a");
  expect(first.value[2]).toBe("1");

  const second = iter.next();
  expect(second.value[0]).toBe("b2");
  expect(second.value[1]).toBe("b");
  expect(second.value[2]).toBe("2");

  const third = iter.next();
  expect(third.done).toBe(true);
});

test("matchAll iterator does not mutate the original regex", () => {
  const regex = /a/g;
  regex.lastIndex = 2;

  const iter = "aaa".matchAll(regex);
  iter.next();
  iter.next();

  expect(regex.lastIndex).toBe(2);
});

test("Symbol.matchAll fires before ToString on the receiver (ES2026 §22.1.3.16 step 3)", () => {
  let poisoned = false;
  let matcherFired = false;
  const poison = { toString() { poisoned = true; return ""; } };
  const matcher = {
    [Symbol.matchAll]() { matcherFired = true; return [].values(); },
  };
  "".matchAll.call(poison, matcher);
  expect(matcherFired).toBe(true);
  expect(poisoned).toBe(false);
});

test("Symbol.matchAll receives O directly, not a stringified copy", () => {
  const receiver = { tag: "unique-receiver" };
  let receivedThis;
  const matcher = {
    [Symbol.matchAll](o) { receivedThis = o; return [].values(); },
  };
  "".matchAll.call(receiver, matcher);
  expect(receivedThis).toBe(receiver);
});

test("matchAll throws TypeError when called on null or undefined", () => {
  expect(() => "".matchAll.call(null, /x/g)).toThrow(TypeError);
  expect(() => "".matchAll.call(undefined, /x/g)).toThrow(TypeError);
});

test("matchAll rejects Symbol.match truthy object without global flag", () => {
  expect(() => {
    "abc".matchAll({ [Symbol.match]: true, flags: "" });
  }).toThrow(TypeError);
});

test("matchAll accepts Symbol.match truthy object with global flag", () => {
  const obj = {
    flags: "g",
    [Symbol.match]: true,
    [Symbol.matchAll](str) { return ["ok"]; },
  };
  expect("abc".matchAll(obj)).toEqual(["ok"]);
});

test("matchAll throws TypeError when IsRegExp object has null flags", () => {
  expect(() => {
    "abc".matchAll({ [Symbol.match]: true, flags: null });
  }).toThrow(TypeError);
});

test("matchAll throws TypeError when IsRegExp object has undefined flags", () => {
  expect(() => {
    "abc".matchAll({ [Symbol.match]: true });
  }).toThrow(TypeError);
});

test("RegExp string iterator prototype inherits from Iterator.prototype", () => {
  const iteratorPrototype = Object.getPrototypeOf(
    Object.getPrototypeOf([][Symbol.iterator]())
  );
  const regexpStringIteratorPrototype = Object.getPrototypeOf(
    "abc".matchAll(/a/g)
  );
  const tagDescriptor = Object.getOwnPropertyDescriptor(
    regexpStringIteratorPrototype,
    Symbol.toStringTag
  );

  expect(Object.getPrototypeOf(regexpStringIteratorPrototype)).toBe(
    iteratorPrototype
  );
  expect(tagDescriptor.value).toBe("RegExp String Iterator");
  expect(tagDescriptor.writable).toBe(false);
  expect(tagDescriptor.enumerable).toBe(false);
  expect(tagDescriptor.configurable).toBe(true);
});

test("matchAll starts the matcher at the regex's lastIndex and leaves the regex as it was", () => {
  const regex = /a/g;
  regex.lastIndex = 2;
  expect([..."aaaa".matchAll(regex)].map((match) => match.index)).toEqual([2, 3]);
  expect(regex.lastIndex).toBe(2);
  regex.lastIndex = -3;
  expect([..."aaaa".matchAll(regex)].map((match) => match.index)).toEqual([0, 1, 2, 3]);
  expect(regex.lastIndex).toBe(-3);
});

test("matchAll constructs the matcher through a patched Symbol.species", () => {
  const descriptor = Object.getOwnPropertyDescriptor(RegExp, Symbol.species);
  const made = [];
  class Species extends RegExp {
    constructor(source, flags) {
      super(source, flags);
      made.push(flags);
    }
  }
  Object.defineProperty(RegExp, Symbol.species, { get: () => Species, configurable: true });
  let matches;
  try {
    matches = [..."a1a2".matchAll(/a(\d)/g)].map((match) => match[1]);
  } finally {
    Object.defineProperty(RegExp, Symbol.species, descriptor);
  }
  expect(matches).toEqual(["1", "2"]);
  expect(made).toEqual(["g"]);
});

test("matchAll reads a patched flags getter and Symbol.matchAll", () => {
  const flags = Object.getOwnPropertyDescriptor(RegExp.prototype, "flags");
  const reads = [];
  Object.defineProperty(RegExp.prototype, "flags", {
    get() {
      reads.push("flags");
      return flags.get.call(this);
    },
    configurable: true,
  });
  let matches;
  try {
    matches = [..."abab".matchAll(/b/g)].map((match) => match.index);
  } finally {
    Object.defineProperty(RegExp.prototype, "flags", flags);
  }
  expect(matches).toEqual([1, 3]);
  expect(reads).toEqual(["flags", "flags"]);

  const original = RegExp.prototype[Symbol.matchAll];
  RegExp.prototype[Symbol.matchAll] = {
    [Symbol.matchAll](string) {
      return ["patched", string];
    },
  }[Symbol.matchAll];
  let result;
  try {
    result = "abc".matchAll(/b/g);
  } finally {
    RegExp.prototype[Symbol.matchAll] = original;
  }
  expect(result).toEqual(["patched", "abc"]);
});

test("matchAll with a primitive pattern reads a patched Symbol.matchAll", () => {
  const original = RegExp.prototype[Symbol.matchAll];
  const seen = [];
  RegExp.prototype[Symbol.matchAll] = {
    [Symbol.matchAll](string) {
      seen.push([this.source, this.flags, string]);
      return original.call(this, string);
    },
  }[Symbol.matchAll];
  let matches;
  try {
    matches = [..."a.b.c".matchAll(".")].map((match) => match.index);
  } finally {
    RegExp.prototype[Symbol.matchAll] = original;
  }
  expect(matches).toEqual([0, 1, 2, 3, 4]);
  expect(seen).toEqual([[".", "g", "a.b.c"]]);
});

test("matchAll throws a TypeError for a Symbol pattern and a SyntaxError for an invalid one", () => {
  expect(() => "a".matchAll(Symbol("x"))).toThrow(TypeError);
  expect(() => "a".matchAll("(")).toThrow(SyntaxError);
});

test("matchAll empty matches advance by code point under the u and v flags", () => {
  const subject = "\u{1F600}a";
  expect([...subject.matchAll(/(?:)/g)].map((match) => match.index)).toEqual([0, 1, 2, 3]);
  expect([...subject.matchAll(/(?:)/gu)].map((match) => match.index)).toEqual([0, 2, 3]);
  expect([...subject.matchAll(/(?:)/gv)].map((match) => match.index)).toEqual([0, 2, 3]);
});

test("matchAll iteration updates the legacy RegExp statics", () => {
  const iterator = "x1y2".matchAll(/[a-z](\d)/g);
  iterator.next();
  expect(RegExp.$1).toBe("1");
  iterator.next();
  expect(RegExp.$1).toBe("2");
  expect(RegExp.lastMatch).toBe("y2");
});

test("a finished RegExp String Iterator stays done", () => {
  const regex = /a/g;
  const iterator = "a".matchAll(regex);
  expect(iterator.next().value[0]).toBe("a");
  expect(iterator.next()).toEqual({ value: undefined, done: true });
  expect(iterator.next()).toEqual({ value: undefined, done: true });
});

test("%RegExpStringIteratorPrototype%.next checks its receiver", () => {
  const next = Object.getPrototypeOf("a".matchAll(/a/g)).next;
  expect(next.name).toBe("next");
  expect(next.length).toBe(0);
  expect(() => new next()).toThrow(TypeError);
  for (const receiver of [undefined, null, 1, "a", {}, [][Symbol.iterator](), Object.create(Object.getPrototypeOf("a".matchAll(/a/g)))]) {
    expect(() => next.call(receiver)).toThrow(TypeError);
  }
  const other = "bb".matchAll(/b/g);
  expect(next.call(other).value.index).toBe(0);
});

test("a RegExp String Iterator is an ordinary extensible object", () => {
  const iterator = "a".matchAll(/a/g);
  expect(Object.isExtensible(iterator)).toBe(true);
  expect(Reflect.ownKeys(iterator)).toEqual([]);
  iterator.extra = 1;
  expect(iterator.extra).toBe(1);
  Object.preventExtensions(iterator);
  expect(Object.isExtensible(iterator)).toBe(false);
  expect(iterator.next().value[0]).toBe("a");
  expect(Object.prototype.toString.call(iterator)).toBe("[object RegExp String Iterator]");
});
