/*---
description: >
  String.prototype.split with a regular expression finds the separators by searching, where no script code can tell
  (ES2026 §22.1.3.23, §22.2.6.14)
features: [String.prototype.split, RegExp, Symbol.split]
---*/

// The steps of §22.2.6.14 as written, with a sticky copy of the pattern tried at every position
const byTheSteps = (string, pattern, limit = 2 ** 32 - 1) => {
  const unicode = pattern.unicode || pattern.unicodeSets;
  const splitter = new RegExp(pattern.source, pattern.flags.includes("y") ? pattern.flags : pattern.flags + "y");
  const parts = [];
  if (limit === 0) return parts;
  if (string === "") return splitter.exec(string) ? [] : [string];
  const size = string.length;
  const after = (at) => (unicode && string.codePointAt(at) > 0xffff ? at + 2 : at + 1);
  const from = (p, q) => {
    for (const _ of Array.from({ length: 2 * size + 2 })) {
      if (q >= size) break;
      splitter.lastIndex = q;
      const match = splitter.exec(string);
      const end = Math.min(splitter.lastIndex, size);
      if (match === null || end === p) {
        q = after(q);
        continue;
      }
      for (const part of [string.slice(p, q), ...match.slice(1)]) {
        parts.push(part);
        if (parts.length === limit) return -1;
      }
      p = end;
      q = end;
    }
    return p;
  };
  const rest = from(0, 0);
  if (rest >= 0) parts.push(string.slice(rest));
  return parts;
};

const PATTERNS = [
  /,/, /\r?\n/, /QZX/, /(,)|(;)/, /(?:)/, /,*/, /,*?/, /a|/, /(a)?/, /\b/, /\B/, /^/, /$/, /^/m, /$/m, /^a/, /a$/, /$|,/,
  /(?<=,)/, /(?=,)/, /(?<=(,))b/, /(?<![ab]),/, /(.)\1/, /(?<x>a)|(?<y>b)/, /[^a]/, /[^]/, /.$/s, /a/gi, /,/y, /,/gy, /\s*,\s*/,
  /(?:)/u, /,*/u, /\u{1f600}/u, /\ud83d/, /\ud83d/u, /\ude00/, /\ude00/u, /./u, /[^a]/v, /(?<=\u{1f600})/u, /(?=\ude00)/,
];
const TEXTS = [
  "", "a", ",", ",,", "a,b", ",a,,b,", "a , b;c", "aabb,ab", "one\r\ntwo\nthree\n", "\n\n", "AbaB", "\u{1f600}", "a\u{1f600},\u{1f600}b",
  "\ud83d", "\ude00\ud83d", "\ud83d\ud83d\ude00", "x".repeat(50) + "," + "y".repeat(50), "\u2028a\u2029",
];

test("the parts are those of the steps as written", () => {
  for (const pattern of PATTERNS)
    for (const text of TEXTS)
      for (const limit of [undefined, 0, 1, 2, 3, 5])
        expect([pattern, text, limit, text.split(pattern, limit)]).toEqual([pattern, text, limit, byTheSteps(text, pattern, limit)]);
});

test("the pattern's lastIndex is neither read nor set", () => {
  for (const flags of ["", "g", "y"]) {
    const pattern = new RegExp(",", flags);
    pattern.lastIndex = 3;
    expect("a,b,c".split(pattern)).toEqual(["a", "b", "c"]);
    expect(pattern.lastIndex).toBe(3);
  }
});

test("a separator that is found only far on, or never", () => {
  const text = "x".repeat(200000);
  expect(text.split(/,/)).toEqual([text]);
  expect((text + ",b").split(/,/)).toEqual([text, "b"]);
  expect((text + ",").split(/,/)).toEqual([text, ""]);
  // a match at the end of the text separates nothing, and the pattern is not tried there: this one would reach the
  // matcher's step limit
  expect(text.split(/$/)).toEqual([text]);
  const short = "a".repeat(100);
  expect(short.split(/$(?<=b(a|aa)*)\1/)).toEqual([short]);
});

test("RegExp's legacy properties hold the last separator, not a match at the end of the text", () => {
  /(z)/.exec("zz");
  expect("ab".split(/$/)).toEqual(["ab"]);
  expect([RegExp.lastMatch, RegExp.$1]).toEqual(["z", "z"]);
  expect("a,b".split(/,|$/)).toEqual(["a", "b"]);
  expect([RegExp.lastMatch, RegExp.leftContext, RegExp.rightContext]).toEqual([",", "a", "b"]);
});

describe("what a script replaces is called as the steps say", () => {
  // Nothing replaced here is a getter when it is put back: a getter that is put back counts as replaced from then on,
  // and the searches of this file's later tests would not be the native ones (split-pattern-*.js replace those)

  // what is called while replaced(log) is in place, and the parts. `undo` puts everything back
  const calls = (replaced, text = "a,b") => {
    const log = [];
    const { pattern = /,/, undo = () => {} } = replaced(log);
    try {
      return { parts: text.split(pattern), log };
    } finally {
      undo();
    }
  };
  const replaceOn = (object, key, descriptor) => {
    const original = Object.getOwnPropertyDescriptor(object, key);
    Object.defineProperty(object, key, { configurable: true, ...descriptor });
    return () => Object.defineProperty(object, key, original);
  };

  test("Symbol.match, which the splitter's constructor reads", () => {
    const shared = calls((log) => ({
      undo: replaceOn(RegExp.prototype, Symbol.match, { get() { log.push("match"); return undefined; } }),
    }));
    expect(shared).toEqual({ parts: ["a", "b"], log: ["match"] });
    const own = calls((log) => ({
      pattern: Object.defineProperty(/,/, Symbol.match, { get() { log.push("match"); return undefined; } }),
    }));
    expect(own).toEqual({ parts: ["a", "b"], log: ["match"] });
  });

  test("exec on RegExp.prototype is called at every position", () => {
    const { exec } = RegExp.prototype;
    const { parts, log } = calls((log) => ({
      undo: replaceOn(RegExp.prototype, "exec", {
        value(string) { log.push(this.lastIndex); return exec.call(this, string); },
      }),
    }));
    expect(parts).toEqual(["a", "b"]);
    expect(log).toEqual([0, 1, 2]);
  });

  test("Symbol.split on RegExp.prototype and on the pattern", () => {
    const replacement = { value(string, limit) { return [this.source, string, limit]; } };
    const shared = calls(() => ({ undo: replaceOn(RegExp.prototype, Symbol.split, replacement) }));
    expect(shared.parts).toEqual([",", "a,b", undefined]);
    const own = calls(() => ({ pattern: Object.defineProperty(/,/, Symbol.split, replacement) }));
    expect(own.parts).toEqual([",", "a,b", undefined]);
  });

  test("the species constructor, through constructor", () => {
    const species = (log) => class {
      constructor(pattern, flags) { log.push(flags); return new RegExp(";", flags); }
    };
    const shared = calls((log) => ({
      undo: replaceOn(RegExp.prototype, "constructor", { value: { [Symbol.species]: species(log) } }),
    }), "a,b;c");
    expect(shared).toEqual({ parts: ["a,b", "c"], log: ["y"] });
    const own = calls((log) => ({
      pattern: Object.defineProperty(/,/g, "constructor", { value: { [Symbol.species]: species(log) } }),
    }), "a,b;c");
    expect(own).toEqual({ parts: ["a,b", "c"], log: ["gy"] });
  });

  test("flags on the pattern", () => {
    const own = calls((log) => ({
      pattern: Object.defineProperty(/B/, "flags", { get() { log.push("flags"); return "i"; } }),
    }), "abc");
    expect(own).toEqual({ parts: ["a", "c"], log: ["flags"] });
  });

  test("a subclass's exec", () => {
    const { parts, log } = calls((log) => {
      class Logged extends RegExp {
        exec(string) { log.push(this.lastIndex); return super.exec(string); }
      }
      return { pattern: new Logged(",") };
    });
    expect(parts).toEqual(["a", "b"]);
    expect(log).toEqual([0, 1, 2]);
  });

  test("a limit that is an object is converted", () => {
    expect("a,b,c".split(/,/, { valueOf: () => 2 })).toEqual(["a", "b"]);
  });
});
