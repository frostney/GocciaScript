// Shared reference searches, generated repetitive/surrogate corpora, and paired-round
// linear-growth helpers for String.prototype search methods.

export const range = (length) => Array.from({ length }, (_, index) => index);

// Plain code-unit comparison without calling any String.prototype search method.
const matchesAt = (text, search, start) => {
  const m = search.length;
  for (const j of range(m)) {
    if (text.charCodeAt(start + j) !== search.charCodeAt(j)) return false;
  }
  return true;
};

export const plainIndexOf = (text, search, from = 0) => {
  const len = text.length;
  const m = search.length;
  let pos = Number(from);
  if (Number.isNaN(pos)) pos = 0;
  else if (pos < 0) pos = 0;
  else if (pos > len) pos = len;
  else pos = Math.trunc(pos);
  if (m === 0) return pos;
  const last = len - m;
  if (pos > last) return -1;
  for (const offset of range(last - pos + 1)) {
    const idx = pos + offset;
    if (matchesAt(text, search, idx)) return idx;
  }
  return -1;
};

export const plainLastIndexOf = (text, search, from) => {
  const len = text.length;
  const m = search.length;
  let pos;
  if (from === undefined) {
    pos = len;
  } else {
    const num = Number(from);
    if (Number.isNaN(num)) pos = len;
    else if (num < 0) pos = 0;
    else if (num > len) pos = len;
    else pos = Math.trunc(num);
  }
  const start = Math.min(pos, len - m);
  if (start < 0) return -1;
  if (m === 0) return start;
  for (const offset of range(start + 1)) {
    const idx = start - offset;
    if (matchesAt(text, search, idx)) return idx;
  }
  return -1;
};

export const plainIncludes = (text, search, from = 0) =>
  plainIndexOf(text, search, from) >= 0;

export const plainSplit = (text, sep, limit) => {
  const lim = limit === undefined ? 0xffffffff : Number(limit) >>> 0;
  if (lim === 0) return [];
  if (sep === "") {
    const count = Math.min(text.length, lim);
    return Array.from({ length: count }, (_, i) => text.slice(i, i + 1));
  }
  const out = [];
  let start = 0;
  const stepCap = text.length + 1;
  for (const _ of range(stepCap)) {
    const idx = plainIndexOf(text, sep, start);
    if (idx < 0) break;
    out.push(text.slice(start, idx));
    if (out.length >= lim) return out;
    start = idx + sep.length;
  }
  out.push(text.slice(start));
  return out;
};

export const plainReplace = (text, search, replacement) => {
  const idx = plainIndexOf(text, search, 0);
  if (idx < 0) return text;
  return text.slice(0, idx) + replacement + text.slice(idx + search.length);
};

export const plainReplaceAll = (text, search, replacement) => {
  if (search === "") {
    let out = replacement;
    for (const i of range(text.length)) {
      out += text.slice(i, i + 1) + replacement;
    }
    return out;
  }
  let out = "";
  let start = 0;
  const stepCap = text.length + 1;
  for (const _ of range(stepCap)) {
    const idx = plainIndexOf(text, search, start);
    if (idx < 0) break;
    out += text.slice(start, idx) + replacement;
    start = idx + search.length;
  }
  return out + text.slice(start);
};

// Deterministic generator for repetitive 2- and 3-character strings including lone surrogates.
const makeGenerator = (seedInit) => {
  let state = seedInit >>> 0;
  return (bound) => {
    state = (Math.imul(state, 1664525) + 1013904223) >>> 0;
    return state % bound;
  };
};

const randomString = (nextInt, alphabet, length) =>
  Array.from({ length }, () => alphabet[nextInt(alphabet.length)]).join("");

export const fibWord = (targetLen) => {
  let a = "a";
  let b = "ab";
  for (const _ of range(40)) {
    if (b.length >= targetLen) break;
    const next = b + a;
    a = b;
    b = next;
  }
  return b.slice(0, targetLen);
};

export const reverseUnits = (s) =>
  Array.from({ length: s.length }, (_, i) => s.slice(s.length - 1 - i, s.length - i)).join("");

// Generates a mix of short random repetitive strings (2-char, 3-char, lone surrogates)
// and longer repetitive strings that trigger both periodic and non-periodic Two-Way search.
export const buildDifferentialCorpus = () => {
  const nextInt = makeGenerator(3389);
  const alphabets = [
    ["a", "b"],
    ["\uD800", "\uDC00"],
    ["a", "\uD800", "\uDC00"],
    ["a", "b", "c"],
  ];
  const pairs = [
    ["", ""],
    ["", "a"],
    ["a", ""],
    ["\uD800\uDC00\uD800", "\uD800"],
    ["\uD800\uDC00\uD800", "\uDC00"],
    ["\uD800\uDC00\uD800", "\uD800\uDC00"],
    ["\uD800\uDC00\uD800", "\uDC00\uD800"],
    // Long repetitive pairs that cross the fallback threshold into Two-Way (periodic and non-periodic)
    ["a".repeat(160) + "b", "a".repeat(80) + "b"],
    ["a".repeat(160), "a".repeat(80) + "b"],
    ["b" + "a".repeat(160), "b" + "a".repeat(80)],
    // The first position's partial match hands over to Two-Way, and the only match is one position after it, forwards
    // in the first pair and backwards in the second
    ["a".repeat(81) + "b", "a".repeat(80) + "b"],
    ["b" + "a".repeat(81), "b" + "a".repeat(80)],
    ["ab".repeat(90) + "a", "ab".repeat(40) + "a"],
    ["ab".repeat(90) + "c", "ab".repeat(40) + "d"],
    ["\uD800\uDC00".repeat(80) + "\uD800", "\uD800\uDC00".repeat(35) + "\uD800"],
    ["\uD800\uDC00".repeat(80) + "\uDC00", "\uD800\uDC00".repeat(35) + "\uD800\uD800"],
    [fibWord(180), fibWord(75)],
    [fibWord(180), fibWord(75) + "c"],
    [
      ("a".repeat(40) + "b" + "a".repeat(40) + "c").repeat(3),
      "a".repeat(40) + "b" + "a".repeat(40) + "d",
    ],
    [
      ("a".repeat(40) + "b" + "a".repeat(40) + "c").repeat(3),
      "a".repeat(40) + "b" + "a".repeat(40) + "c",
    ],
    // Non-periodic needle with long period
    ["a".repeat(90) + "b" + "a".repeat(90), "a".repeat(45) + "b" + "a".repeat(45)],
    ["a".repeat(180), "a".repeat(45) + "b" + "a".repeat(45)],
    // Periodic needles where Two-Way hits a left-half mismatch immediately before a true match at +period
    [
      "ab".repeat(38) + "c" + "bb" + "ab".repeat(40) + "a",
      "ab".repeat(40) + "a",
    ],
    [
      reverseUnits("ab".repeat(38) + "c" + "bb" + "ab".repeat(40) + "a"),
      reverseUnits("ab".repeat(40) + "a"),
    ],
    [
      "aab".repeat(28) + "c" + "xxb" + "aab".repeat(30) + "aa",
      "aab".repeat(30) + "aa",
    ],
    [
      reverseUnits("aab".repeat(28) + "c" + "xxb" + "aab".repeat(30) + "aa"),
      reverseUnits("aab".repeat(30) + "aa"),
    ],
    // Periodic needle with two consecutive left-half mismatches before matching (exercises carried memory)
    [
      "aab".repeat(28) + "c" + "xab" + "xab" + "aab".repeat(30) + "aa",
      "aab".repeat(30) + "aa",
    ],
    [
      reverseUnits("aab".repeat(28) + "c" + "xab" + "xab" + "aab".repeat(30) + "aa"),
      reverseUnits("aab".repeat(30) + "aa"),
    ],
  ];
  for (const alphabet of alphabets) {
    for (const _ of range(16)) {
      const hLen = nextInt(22);
      const pLen = nextInt(10);
      const h = randomString(nextInt, alphabet, hLen);
      const p = randomString(nextInt, alphabet, pLen);
      pairs.push([h, p]);
      if (hLen > 0 && pLen > 0 && pLen <= hLen) {
        const at = nextInt(hLen - pLen + 1);
        pairs.push([h, h.slice(at, at + pLen)]);
      }
    }
  }
  return pairs;
};

// Adversarial input builders for linear-growth assertions.
export const periodicSingle = (n) => ({
  h: "a".repeat(2 * n),
  p: "a".repeat(n) + "b",
});

export const periodicDouble = (n) => ({
  h: "ab".repeat(n),
  p: "ab".repeat(Math.floor(n / 2)) + "c",
});

export const middleChange = (n) => ({
  h: "a".repeat(2 * n),
  p: "a".repeat(Math.floor(n / 2)) + "b" + "a".repeat(Math.floor(n / 2)),
});

export const halfRepeatOneChange = (n) => {
  const k = Math.max(2, Math.floor(n / 2));
  const half = "a".repeat(k - 1) + "b";
  const p = half + "a".repeat(k - 1) + "c";
  const h = (half + "a".repeat(k - 1) + "d").repeat(3) + p;
  return { h, p };
};

export const reversedCase = (make) => (n) => {
  const { h, p } = make(n);
  return { h: reverseUnits(h), p: reverseUnits(p) };
};

export const manyNearMatches = (n) => {
  const m = Math.max(40, Math.floor(n / 12));
  const p = "a".repeat(m) + "b";
  const unit = "a".repeat(m) + "c" + p;
  return { h: unit.repeat(6), p };
};

// How many times longer one call takes on the large input than on the small one. Each round times one large call and as
// many small ones as the large input is longer, so that both take about as long on a linear search, and rounds
// alternate which goes first. The fastest of each are compared: a busy machine only adds time (docs/testing.md). For a
// tenfold input a linear search gives about 10 and a quadratic one about 100; the tests hold it below 30.
//
// The timed stretches are short, about 0.1 ms, and the rounds many: a short stretch fits between two waits for the CPU,
// where a long one never does. The first calls on WebAssembly take several times as long as later ones, as the host has
// not optimized the code yet (#3594), so the rounds go on for MEASURE_MS. A quadratic search is past that in MIN_ROUNDS.
const MEASURE_MS = 200;
const MIN_ROUNDS = 9;
const MAX_ROUNDS = 5000;

const timeCalls = (fn, { h, p }, calls) => {
  const start = performance.now();
  for (const _ of calls) fn(h, p);
  return performance.now() - start;
};

export const searchGrowth = (make, small, large, run) => {
  const smallPair = make(small);
  const largePair = make(large);
  const smallCalls = range(Math.max(1, Math.round(large / small)));
  const largeCalls = range(1);
  let fastestSmall = Infinity;
  let fastestLarge = Infinity;
  const timeSmall = () => {
    fastestSmall = Math.min(fastestSmall, timeCalls(run, smallPair, smallCalls));
  };
  const timeLarge = () => {
    fastestLarge = Math.min(fastestLarge, timeCalls(run, largePair, largeCalls));
  };
  const start = performance.now();
  for (const round of range(MAX_ROUNDS)) {
    if (round >= MIN_ROUNDS && performance.now() - start >= MEASURE_MS) break;
    if (round % 2 === 0) {
      timeLarge();
      timeSmall();
    } else {
      timeSmall();
      timeLarge();
    }
  }
  return (fastestLarge / fastestSmall) * smallCalls.length;
};
