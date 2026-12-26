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

// How many times longer one call takes on the large input than on the small one: the median of 11 rounds, each of
// which times both sizes, alternating which goes first, as tests/built-ins/RegExp/compile-cost.js does for a pattern's
// compile and explains there. For a tenfold input a linear search gives about 10 and a quadratic one about 100; the
// tests hold it below 30.
//
// A round has to outlast a wait for the CPU, or a few waits decide the median. One trial call cannot tell how many
// calls that takes: the first call on WebAssembly runs before the host has optimized the code and takes several times
// as long as a later one (#3594). So the count doubles until a batch really takes MIN_BATCH_MS. A machine can still be
// busy for most of a measurement, so one that ends over the bound but well below a quadratic search's is taken again.
const MIN_BATCH_MS = 20;
const MAX_DOUBLINGS = 12;
const ROUNDS = 11;
const BOUND = 30;
const CLEARLY_QUADRATIC = 60;
const ATTEMPTS = 3;

const timeBatch = (fn, h, p, count) => {
  const loop = range(count);
  const start = performance.now();
  for (const _ of loop) fn(h, p);
  return performance.now() - start;
};

const callsPerBatch = (fn, h, p) => {
  let calls = 1;
  for (const _ of range(MAX_DOUBLINGS)) {
    if (timeBatch(fn, h, p, calls) >= MIN_BATCH_MS) break;
    calls *= 2;
  }
  return calls;
};

const medianGrowth = (smallPair, largePair, scale, run) => {
  const largeCalls = callsPerBatch(run, largePair.h, largePair.p);
  const timeSmall = () => timeBatch(run, smallPair.h, smallPair.p, largeCalls * scale) / scale;
  const timeLarge = () => timeBatch(run, largePair.h, largePair.p, largeCalls);
  const ratios = range(ROUNDS).map((round) => {
    if (round % 2 === 0) {
      const largeTime = timeLarge();
      return largeTime / timeSmall();
    }
    const smallTime = timeSmall();
    return timeLarge() / smallTime;
  });
  ratios.sort((a, b) => a - b);
  return ratios[Math.floor(ratios.length / 2)];
};

export const searchGrowth = (make, small, large, run) => {
  const smallPair = make(small);
  const largePair = make(large);
  const scale = Math.max(1, Math.round(large / small));
  let growth;
  for (const _ of range(ATTEMPTS)) {
    growth = medianGrowth(smallPair, largePair, scale, run);
    if (growth < BOUND || growth >= CLEARLY_QUADRATIC) break;
  }
  return growth;
};
