/*---
description: Compiling a pattern avoids quadratic cost for alternation, named groups, loops, empty groups and literals
features: [RegExp, Goccia]
---*/

// ES2026 §22.2.1 gives a pattern no size limit, so the bookkeeping for its
// alternatives and named groups scales without quadratic growth (#1800, #3147):
// linear for alternatives and named groups, and m log m in the range count m
// when distinct single-character alternatives are sorted and merged. The passes
// that then improve the program are linear too (#3333): dropping a loop's
// empty-iteration check, dropping a capture's reset, sorting the literals of an
// alternation by length, marking the program's ends and its loops that need
// not backtrack. Each read the whole program, or every literal, once per loop
// or group.
// Each `|` used to walk every alternative before it, and every named group was
// compared with every other, so 30,000 alternatives took 0.7 s. (The compiled
// program can still outgrow the source: a counted quantifier repeats its body.)
// The cost checks compare two sizes on the same machine instead of an absolute
// time: a pattern 10 times longer costs about 10 times as much when the cost is
// linear (or slightly more for m log m), and about 100 times as much when it is
// quadratic.

const alternatives = (n) => "a|".repeat(n) + "b";
const distinctDescendingAlternatives = (n) =>
  Array.from({ length: n }, (_, i) =>
    String.fromCharCode(0x0100 + (n - 1 - i) * 2),
  ).join("|");
// Just under a power-of-two range-buffer boundary followed by repeats of an
// existing character: exercises amortized growth after in-place normalization (#3147).
const nearPowerOfTwoThenRepeats = (n) =>
  `${distinctDescendingAlternatives(n)}|${`${String.fromCharCode(0x0100)}|`.repeat(n)}${String.fromCharCode(0x0100)}`;
const separateSingleCharAlternations = (n) => "(?:a|b)".repeat(n);
const namedGroups = (n) =>
  Array.from({ length: n }, (_, i) => `(?<g${i}>a)`).join("");
// One name in every alternative: every pair of groups may share the name.
const duplicateNames = (n) => "(?<a>x)|".repeat(n) + "(?<a>y)";
const deepDuplicateNames = (n) =>
  "(?:".repeat(500) + duplicateNames(n) + ")".repeat(500);
// Loops whose body may match empty keep a check that each iteration consumes;
// one that always consumes loses it.
const optionalLoops = (n) => "(?:a?)*".repeat(n);
const consumingLoops = (n) => "(?:ab)*".repeat(n);
// A captured loop resets its capture on each iteration; one whose capture
// cannot hold an earlier value loses the reset.
const capturedOptionalLoops = (n) => "(a?)*".repeat(n);
const capturedLoops = (n) => "(a)*".repeat(n);
// Empty groups compile to their capture saves alone.
const emptyGroups = (n) => "()".repeat(n);
// An anchored alternation of literals of two lengths: its literals are sorted
// by length.
const literalsOfTwoLengths = (n) => `^(?:${"aaa|aa|".repeat(n / 2)}z)$`;
const freshLiteral = (source, count) =>
  Array.from({ length: count }, () => source.replace("z)$", `z${serial++})$`));
// Loops side by side, and loops in an alternation that a tail follows: each
// loop looks at what can follow it.
const sideBySideLoops = (n) => "a*".repeat(n);
const loopsBeforeTail = (n) =>
  `(?:${"a*|".repeat(n)}a*)(?:${"xy|".repeat(n)}xy)`;
// Loops nested around one body: each loop measures what its body consumes,
// reusing the measure of the loop inside it. The compiler still copies the body
// once for each loop around it, so this cost grows with depth times body
// length; measuring it again in each loop cost more than ten times that copy.
const nestedLoops = (depth, body) =>
  "(?:".repeat(depth) + "a".repeat(body) + ")*".repeat(depth);

// Character classes of n characters that do not touch, in an order that sorting
// has to undo; n that touch, written last to first; n set operations on one
// class; and a class with a character taken out at each of depth levels (#3834).
const scatteredClass = (n) =>
  `[${Array.from({ length: n }, (_, i) =>
    String.fromCodePoint(0x4e00 + 2 * ((i * 7919) % n)),
  ).join("")}]`;
const descendingClass = (n) =>
  `[${Array.from({ length: n }, (_, i) =>
    String.fromCodePoint(0x4e00 + n - i),
  ).join("")}]`;
const subtractionChain = (n) =>
  `[${scatteredClass(n)}${Array.from({ length: n }, (_, i) =>
    `--${String.fromCodePoint(0x4e00 + 2 * i)}`,
  ).join("")}]`;
const nestedSubtraction = (depth, n, removed) =>
  "[".repeat(depth) + scatteredClass(n) + `--${removed}]`.repeat(depth);

// A \q{…} of n strings of two characters in an order that sorting has to undo,
// each ending in the given character; an operator between two of them; n
// subtractions from one, each of another string; and a class of n characters,
// half of them in two strings and half in a chain that takes short ones away
// (#3875).
const stringDisjunction = (n, end) =>
  `\\q{${Array.from({ length: n }, (_, i) =>
    String.fromCodePoint(0x4e00 + 2 * ((i * 7919) % n)) + end,
  ).join("|")}}`;
const stringOperation = (operator, end) => (n) =>
  `[${stringDisjunction(n, "a")}${operator}${stringDisjunction(n, end)}]`;
const stringSubtractionChain = (n) =>
  `[${stringDisjunction(n, "a")}${Array.from({ length: n }, (_, i) =>
    `--\\q{${String.fromCodePoint(0x4e00 + 2 * i)}a}`,
  ).join("")}]`;
const shortFromLongStrings = (n) => {
  const long = "a".repeat(n / 4);
  return `[\\q{${long}b|${long}c}${"--\\q{xy|zz|ww}".repeat(n / 28)}]`;
};

// Pair the large and small patterns inside each round, alternating which runs
// first, and take the median of the per-round ratios (#2979). Timing all rounds
// of one size before the other lets load that shifts between the two stretches
// skew the ratio past 30 even on linear code. One compile of the small pattern
// warms the compiler before a single probe of the large pattern sets
// largeCompiles (at most MAX_LARGE_COMPILES) to run for about MIN_ROUND_MS,
// well above the clock's resolution, and smallCompiles multiplies it by
// large / small, rounded, so that on linear code both halves spend about the
// same CPU time and, alternating, face the same load on average even when load
// clamps largeCompiles to 1. Every compile gets a source of its own (one more
// alternative, made before the clock starts), so an engine that caches compiled
// patterns by their source still compiles each one: a cache hit for the small
// pattern against a compile of the large one would time the cache, not the
// compiler.
const MIN_ROUND_MS = 20;
const MAX_LARGE_COMPILES = 100;
const ROUNDS = 11;
let serial = 0;
const fresh = (source, count) =>
  Array.from({ length: count }, () => `${source}|z${serial++}`);
// Appends a unique single BMP code point in U+4E00..U+D7FF (outside ASCII and
// surrogates) so every compile gets a distinct source while still folding as a
// chain of single-character alternatives (#3147).
let singleSerial = 0;
const freshSingle = (source, count) =>
  Array.from(
    { length: count },
    () => `${source}|${String.fromCharCode(0x4E00 + (singleSerial++ % 0x8A00))}`,
  );
const compileBatch = (sources, flags) => {
  const start = performance.now();
  for (const each of sources) new RegExp(each, flags);
  return (performance.now() - start) / sources.length;
};

const growth = (make, small, large, makeFresh = fresh, flags = "") =>
  costRatio(make(small), make(large), Math.max(1, Math.round(large / small)), makeFresh, flags);

// The cost of compiling largeSource over that of smallSource, each round
// compiling smallSource scale times as often as largeSource.
const costRatio = (smallSource, largeSource, scale, makeFresh = fresh, flags = "") => {
  new RegExp(makeFresh(smallSource, 1)[0], flags);
  const [probeSource] = makeFresh(largeSource, 1);
  const probeStart = performance.now();
  new RegExp(probeSource, flags);
  const probe = Math.max(performance.now() - probeStart, 0.01);
  const largeCompiles = Math.min(
    MAX_LARGE_COMPILES,
    Math.max(1, Math.ceil(MIN_ROUND_MS / probe)),
  );
  const smallCompiles = largeCompiles * scale;
  const ratios = [];
  for (const round of Array.from({ length: ROUNDS }, (_, index) => index)) {
    const smallSources = makeFresh(smallSource, smallCompiles);
    const largeSources = makeFresh(largeSource, largeCompiles);
    let smallTime;
    let largeTime;
    if (round % 2 === 0) {
      largeTime = compileBatch(largeSources, flags);
      smallTime = compileBatch(smallSources, flags);
    } else {
      smallTime = compileBatch(smallSources, flags);
      largeTime = compileBatch(largeSources, flags);
    }
    ratios.push(largeTime / smallTime);
  }
  ratios.sort((a, b) => a - b);
  return ratios[Math.floor(ratios.length / 2)];
};

describe.runIf(typeof Goccia !== "undefined")("compile cost", () => {
  test("30,000 alternatives cost at most about 3 times the linear growth over 3,000", () => {
    expect(growth(alternatives, 3000, 30000)).toBeLessThan(30);
  });

  test("a run of 6,000 single-character alternatives costs at most about 3 times the linear growth over 600", () => {
    expect(growth(alternatives, 600, 6000, freshSingle)).toBeLessThan(30);
  });

  test("3,000 distinct non-adjacent single-character alternatives in descending order cost at most about 3 times the linear growth over 300", () => {
    expect(
      growth(distinctDescendingAlternatives, 300, 3000, freshSingle),
    ).toBeLessThan(30);
  });

  test("4,095 distinct single-character alternatives followed by 4,096 repeats cost at most about 3 times the linear growth over 409", () => {
    expect(
      growth(nearPowerOfTwoThenRepeats, 409, 4095, freshSingle),
    ).toBeLessThan(30);
  });

  test("5,000 separate single-character alternations cost at most about 3 times the linear growth over 500", () => {
    expect(growth(separateSingleCharAlternations, 500, 5000)).toBeLessThan(30);
  });

  test("8,000 named groups cost at most about 3 times the linear growth over 800", () => {
    expect(growth(namedGroups, 800, 8000)).toBeLessThan(30);
  });

  test("30,000 groups sharing a name across alternatives cost at most about 3 times the linear growth over 3,000", () => {
    expect(growth(duplicateNames, 3000, 30000)).toBeLessThan(30);
  });
});

describe.runIf(typeof Goccia !== "undefined")("compile cost", () => {
  test("30,000 groups sharing a name inside 500 nested groups cost at most about 3 times the linear growth over 3,000", () => {
    expect(growth(deepDuplicateNames, 3000, 30000)).toBeLessThan(30);
  });
});

describe.runIf(typeof Goccia !== "undefined")("compile cost of loops, empty groups and literals", () => {
  test("3,000 loops whose body may match empty cost at most about 3 times the linear growth over 300", () => {
    expect(growth(optionalLoops, 300, 3000)).toBeLessThan(30);
  });

  test("3,000 loops whose body always consumes cost at most about 3 times the linear growth over 300", () => {
    expect(growth(consumingLoops, 300, 3000)).toBeLessThan(30);
  });

  test("3,000 captured loops whose body may match empty cost at most about 3 times the linear growth over 300", () => {
    expect(growth(capturedOptionalLoops, 300, 3000)).toBeLessThan(30);
  });

  test("3,000 captured loops cost at most about 3 times the linear growth over 300", () => {
    expect(growth(capturedLoops, 300, 3000)).toBeLessThan(30);
  });

  test("30,000 empty groups cost at most about 3 times the linear growth over 3,000", () => {
    expect(growth(emptyGroups, 3000, 30000)).toBeLessThan(30);
  });

  test("20,000 literals of two lengths cost at most about 3 times the linear growth over 2,000", () => {
    expect(growth(literalsOfTwoLengths, 2000, 20000, freshLiteral)).toBeLessThan(30);
  });

  test("10,000 loops side by side cost at most about 3 times the linear growth over 1,000", () => {
    expect(growth(sideBySideLoops, 1000, 10000)).toBeLessThan(30);
  });

  test("3,000 loops in an alternation before a tail cost at most about 3 times the linear growth over 300", () => {
    expect(growth(loopsBeforeTail, 300, 3000)).toBeLessThan(30);
  });

  // About 12 here and above 120 when each loop measures its body again; the
  // one loop compiles 12 times a round so both halves take about as long.
  test("500 loops nested around a body of 20,000 characters cost less than 60 times one loop around it", () => {
    expect(costRatio(nestedLoops(1, 20000), nestedLoops(500, 20000), 12)).toBeLessThan(60);
  });
});

describe("alternation", () => {
  test("a pattern of 30,000 alternatives matches the last and rejects others", () => {
    const re = new RegExp(alternatives(30000));
    expect(re.test("b")).toBe(true);
    expect(re.test("a")).toBe(true);
    expect(re.test("c")).toBe(false);
    expect(new RegExp(`^(?:${alternatives(30000)})$`).test("ab")).toBe(false);
  });

  test("the first alternative that lets the match succeed wins", () => {
    expect(/a|ab/.exec("ab")[0]).toBe("a");
    expect(/ab|a/.exec("ab")[0]).toBe("ab");
    // A later alternative is tried when the rest of the pattern fails.
    expect(/^(?:a|ab)$/.exec("ab")[0]).toBe("ab");
    expect(/(?:a|ab)(?:c|bcd)/.exec("abcd")[0]).toBe("abcd");
  });

  test("empty alternatives match the empty string", () => {
    expect(/|a/.exec("a")[0]).toBe("");
    expect(/a|/.exec("b")[0]).toBe("");
    expect(/a||b/.exec("b")[0]).toBe("");
    expect(/^(?:a||b)$/.test("b")).toBe(true);
    expect(/^(?:a||b)$/.test("")).toBe(true);
    expect(/^(?:a||b)$/.test("c")).toBe(false);
  });

  test("each alternative sets its own captures and leaves the others undefined", () => {
    const match = /(a)|(b)|(c)/.exec("c");
    expect(match.length).toBe(4);
    expect(match[1]).toBe(undefined);
    expect(match[2]).toBe(undefined);
    expect(match[3]).toBe("c");
  });

  test("alternation inside groups, loops and lookarounds", () => {
    expect(/^(?:a|b|c)+$/.test("abcabc")).toBe(true);
    expect(/^(?:a|b|c)+$/.test("abd")).toBe(false);
    expect(/(?=b|c)./.exec("abc")[0]).toBe("b");
    expect(/(?!a|b)./.exec("abc")[0]).toBe("c");
    expect(/(?<=x|yz)w/.exec("yzw").index).toBe(2);
    expect(/(?<!x|yz)w/.exec("xwyzww").index).toBe(5);
    expect(/(?:a|b)*?c/.exec("abac")[0]).toBe("abac");
  });

  test("a jump over alternatives that contain loops and groups", () => {
    const re = /^(?:(?:ab)+|(?:cd){2}|e(?:f|g)h)i$/;
    expect(re.test("ababi")).toBe(true);
    expect(re.test("cdcdi")).toBe(true);
    expect(re.test("cdi")).toBe(false);
    expect(re.test("egh" + "i")).toBe(true);
    expect(re.test("eh" + "i")).toBe(false);
  });

  test("alternatives with the u and v flags", () => {
    expect(/^(?:\u{1F600}|a|[\u{1F601}-\u{1F64F}])$/u.test("\u{1F602}")).toBe(true);
    expect(/^(?:ab|cd|[\p{L}--[a-z]])$/v.test("Z")).toBe(true);
    expect(/^(?:ab|cd|[\p{L}--[a-z]])$/v.test("z")).toBe(false);
    expect(/^(?:[\p{ASCII_Hex_Digit}--[0-9]]|z|[0-3])$/v.test("F")).toBe(true);
    expect(/^(?:[\p{ASCII_Hex_Digit}--[0-9]]|z|[0-3])$/v.test("4")).toBe(false);
  });

  test("alternatives with the iu and iv flags match simple case folds", () => {
    expect(/^(?:a|k|s)$/iu.test("\u212A")).toBe(true);
    expect(/^(?:a|k|s)$/iu.test("\u017F")).toBe(true);
    expect(/^(?:a|k|s)$/iv.test("\u212A")).toBe(true);
    expect(/^(?:[\p{ASCII_Hex_Digit}--[0-9]]|z|[0-3])$/iv.test("f")).toBe(true);
  });

  test("single-character alternatives in ascending order across the surrogate gap match every member and reject gaps", () => {
    let cp = 0xC800;
    const codes = Array.from({ length: 4000 }, () => {
      if (cp >= 0xD800 && cp <= 0xDFFF) cp = 0xE000;
      const value = cp;
      cp += 2;
      return value;
    });
    const asc = new RegExp(`^(?:${codes.map((c) => String.fromCharCode(c)).join("|")})$`);
    for (const c of codes) {
      expect(asc.test(String.fromCharCode(c))).toBe(true);
      expect(asc.test(String.fromCharCode(c + 1))).toBe(false);
    }
  });

  test("single-character alternatives in descending order match every member and reject gaps", () => {
    const desc = new RegExp(`^(?:${distinctDescendingAlternatives(2000)})$`);
    for (const i of Array.from({ length: 2000 }, (_, idx) => idx)) {
      const c = 0x0100 + i * 2;
      expect(desc.test(String.fromCharCode(c))).toBe(true);
      expect(desc.test(String.fromCharCode(c + 1))).toBe(false);
    }
  });

  test("single-character alternatives in shuffled order up to 16 distinct ranges match every member and reject gaps", () => {
    for (const count of [15, 16]) {
      const codes = Array.from({ length: count }, (_, i) => 0x0200 + i * 2);
      const shuffled = Array.from(
        { length: count },
        (_, i) => codes[(i * 7 + 3) % count],
      );
      const re = new RegExp(`^(?:${shuffled.map((c) => String.fromCharCode(c)).join("|")})$`);
      for (const c of codes) {
        expect(re.test(String.fromCharCode(c))).toBe(true);
        expect(re.test(String.fromCharCode(c + 1))).toBe(false);
      }
    }
  });

  test("single-character alternatives in shuffled order above 16 distinct ranges match every member and reject gaps", () => {
    for (const count of [17, 18, 33, 250]) {
      const codes = Array.from({ length: count }, (_, i) => 0x0200 + i * 2);
      const shuffled = Array.from(
        { length: count },
        (_, i) => codes[(i * 7 + 3) % count],
      );
      const re = new RegExp(`^(?:${shuffled.map((c) => String.fromCharCode(c)).join("|")})$`);
      for (const c of codes) {
        expect(re.test(String.fromCharCode(c))).toBe(true);
        expect(re.test(String.fromCharCode(c + 1))).toBe(false);
      }
    }
  });

  test("overlapping character-class alternatives match their union", () => {
    const classes = /^(?:[0-9]|x|[a-f]|[d-h])$/;
    expect(classes.test("5")).toBe(true);
    expect(classes.test("x")).toBe(true);
    expect(classes.test("h")).toBe(true);
    expect(classes.test("i")).toBe(false);
  });

  test("empty character-class alternatives do not match or block sibling alternatives", () => {
    const withEmpty = /^(?:[]|a|[]|b|[])$/;
    expect(withEmpty.test("a")).toBe(true);
    expect(withEmpty.test("b")).toBe(true);
    expect(withEmpty.test("c")).toBe(false);
    expect(/^(?:[]|[])$/.test("a")).toBe(false);
  });

  test("alternating multi-range classes merge into a contiguous range", () => {
    const even = `[${Array.from({ length: 2000 }, (_, i) => String.fromCharCode(0x0100 + i * 2)).join("")}]`;
    const odd = `[${Array.from({ length: 2000 }, (_, i) => String.fromCharCode(0x0101 + i * 2)).join("")}]`;
    const src = Array.from({ length: 60 }, (_, i) => (i % 2 === 0 ? even : odd)).join("|");
    const re = new RegExp(`^(?:${src})$`);
    expect(re.test(String.fromCharCode(0x0100))).toBe(true);
    expect(re.test(String.fromCharCode(0x0100 + 3999))).toBe(true);
    expect(re.test(String.fromCharCode(0x0100 + 4000))).toBe(false);
  });

  test("alternation chains interrupted by a multi-character alternative keep exact semantics", () => {
    const broken = /^(?:a|b|cd|e|f)$/;
    expect(broken.test("a")).toBe(true);
    expect(broken.test("cd")).toBe(true);
    expect(broken.test("e")).toBe(true);
    expect(broken.test("f")).toBe(true);
    expect(broken.test("c")).toBe(false);
  });

  test("alternation chains interrupted by a negated class keep exact semantics", () => {
    expect(/^(?:a|[^b]|c)$/.test("b")).toBe(false);
    expect(/^(?:a|[^b]|c)$/.test("d")).toBe(true);
  });

  test("single-character alternations inside loops and lookarounds match as expected", () => {
    expect(/(?=(?:a|b|c)+)./.exec("xxb")[0]).toBe("b");
    expect(/(?<=x|y|z)w/.exec("ayw").index).toBe(2);
    expect(/(?<!x|y|z)w/.exec("xwywzwaw").index).toBe(7);
  });
});

describe("loops", () => {
  test("a loop whose body may match empty stops at an empty iteration", () => {
    expect(/(?:a?)*b/.exec("aab")[0]).toBe("aab");
    expect(/(?:(?:a|b)?)*c/.exec("abc")[0]).toBe("abc");
    expect(new RegExp(optionalLoops(3000) + "b").exec("aab")[0]).toBe("aab");
  });

  test("a loop whose body always consumes matches every iteration", () => {
    expect(/(?:ab)*c/.exec("ababc")[0]).toBe("ababc");
    expect(new RegExp(consumingLoops(3000) + "c").exec("ababc")[0]).toBe("ababc");
  });

  test("a captured loop keeps the capture of its last iteration", () => {
    expect(Array.from(/(a?)*/.exec("aa"))).toEqual(["aa", "a"]);
    expect(Array.from(/(a)*(a)*/.exec("aaa"))).toEqual(["aaa", "a", undefined]);
    expect(Array.from(/((a?)*)*/.exec("aa"))).toEqual(["aa", "aa", "a"]);
  });

  test("a capture inside a loop is reset on each iteration", () => {
    expect(Array.from(/((a)|(b))*/.exec("ab"))).toEqual(["ab", "b", undefined, "b"]);
    expect(Array.from(/(?:x|(a|b))*/.exec("axb"))).toEqual(["axb", "b"]);
  });

  // The programs below are large enough for the passes' tables (SCAN_WORK in
  // Goccia.Regex.pas), where the small ones above take one candidate at a time.
  test("3,000 captured loops keep the capture of their last iteration", () => {
    const loops = new RegExp(capturedLoops(3000)).exec("aa");
    expect(loops.length).toBe(3001);
    expect(loops[1]).toBe("a");
    expect(loops[2]).toBe(undefined);
    const optional = new RegExp(capturedOptionalLoops(3000)).exec("aa");
    expect(optional.length).toBe(3001);
    expect(optional[1]).toBe("a");
    expect(optional[2]).toBe(undefined);
    expect(optional[3000]).toBe(undefined);
  });

  test("900 loops of alternative captures reset them on each iteration", () => {
    const match = new RegExp("((a)|(b))*".repeat(900)).exec("ab");
    expect(match.length).toBe(2701);
    expect(Array.from(match).slice(0, 5)).toEqual(["ab", "b", undefined, "b", undefined]);
    expect(match[2700]).toBe(undefined);
  });

  test("3,000 empty groups each capture the empty string", () => {
    const empty = new RegExp(emptyGroups(3000)).exec("x");
    expect(empty.length).toBe(3001);
    expect(empty[1]).toBe("");
    expect(empty[3000]).toBe("");
  });

  test("an anchored alternation of 20,000 literals of two lengths matches each of them and nothing else", () => {
    const literals = new RegExp(literalsOfTwoLengths(20000));
    expect(literals.test("aa")).toBe(true);
    expect(literals.test("aaa")).toBe(true);
    expect(literals.test("z")).toBe(true);
    expect(literals.test("a")).toBe(false);
    expect(literals.test("aaaa")).toBe(false);
  });

  test("10,000 loops side by side match as one", () => {
    expect(new RegExp(sideBySideLoops(10000) + "b").exec("aab")[0]).toBe("aab");
  });

  test("loops in an alternation give way to the tail after them", () => {
    expect(new RegExp(loopsBeforeTail(3000)).exec("aaxy")[0]).toBe("aaxy");
  });

  test("500 loops nested around one body repeat it greedily", () => {
    expect(new RegExp(nestedLoops(500, 3)).exec("aaaaaab")[0]).toBe("aaaaaa");
  });
});

describe("nested groups", () => {
  test("captures are numbered by their opening parenthesis", () => {
    const match = /((a)(b(c)))(d)/.exec("abcd");
    expect(match.length).toBe(6);
    expect(match[1]).toBe("abc");
    expect(match[2]).toBe("a");
    expect(match[3]).toBe("bc");
    expect(match[4]).toBe("c");
    expect(match[5]).toBe("d");
  });

  test("a capture inside a repeated alternation is reset on each iteration", () => {
    const match = /(?:(a)|b)*/.exec("ab");
    expect(match[0]).toBe("ab");
    expect(match[1]).toBe(undefined);
  });

  test("1,023 nested groups and 30,000 sibling groups compile and match", () => {
    const deep = new RegExp("(".repeat(1023) + "a" + ")".repeat(1023)).exec("a");
    expect(deep.length).toBe(1024);
    expect(deep[1023]).toBe("a");
    const wide = new RegExp("(a)".repeat(30000)).exec("a".repeat(30000));
    expect(wide.length).toBe(30001);
    expect(wide[30000]).toBe("a");
  });
});

describe("named groups", () => {
  test("every group is on the groups object under its own name", () => {
    const match = /(?<year>\d{4})-(?<month>\d\d)-(?<day>\d\d)/.exec("2026-10-19");
    expect(match.groups.year).toBe("2026");
    expect(match.groups.month).toBe("10");
    expect(match.groups.day).toBe("19");
    expect(Object.keys(match.groups).join()).toBe("year,month,day");
  });

  test("1,000 named groups keep their order and numbers", () => {
    const source = Array.from({ length: 1000 }, (_, i) => `(?<g${i}>${i % 10})`).join("");
    const input = Array.from({ length: 1000 }, (_, i) => `${i % 10}`).join("");
    const match = new RegExp(source).exec(input);
    expect(match.length).toBe(1001);
    expect(match.groups.g0).toBe("0");
    expect(match.groups.g999).toBe("9");
    expect(match[1000]).toBe("9");
    expect(Object.keys(match.groups).length).toBe(1000);
    expect(Object.keys(match.groups)[500]).toBe("g500");
  });

  test("a group name may be written with escapes", () => {
    expect(/(?<ab>x)/.exec("x").groups.ab).toBe("x");
    expect(/(?<\u{61}b>x)\k<ab>/.test("xx")).toBe(true);
  });

  test("a name repeated in different alternatives is allowed", () => {
    const re = /(?<y>\d{4})-\d\d|\d\d-(?<y>\d{4})/;
    expect(re.exec("2026-10").groups.y).toBe("2026");
    expect(re.exec("10-2026").groups.y).toBe("2026");
    expect(/(?:(?<a>x)|(?<a>y))(?:(?<b>1)|(?<b>2))/.exec("y2").groups.b).toBe("2");
    expect(new RegExp(duplicateNames(1000)).exec("y").groups.a).toBe("y");
    expect(new RegExp(deepDuplicateNames(1000)).exec("y").groups.a).toBe("y");
    expect(/(?:(?<a>x)|(?<a>y)|z)/.exec("y").groups.a).toBe("y");
    expect(/(?:(?<a>x)|(?<a>y))|(?<a>z)/.exec("z").groups.a).toBe("z");
    expect(/(?<a>x)|(?:y|(?:(?<a>z)|w))/.exec("z").groups.a).toBe("z");
  });

  test("a name repeated where both groups can take part in one match is a SyntaxError", () => {
    expect(() => new RegExp("(?<a>x)(?<a>y)")).toThrow(SyntaxError);
    expect(() => new RegExp("(?<a>x)(?:(?<a>y)|z)")).toThrow(SyntaxError);
    expect(() => new RegExp("(?:(?<a>x)|y)(?<a>z)")).toThrow(SyntaxError);
    expect(() => new RegExp("(?<a>(?<a>x))")).toThrow(SyntaxError);
    // One group sits in an alternative of the other, which it is part of.
    expect(() => new RegExp("(?<a>x|(?<a>y))")).toThrow(SyntaxError);
    // Alternatives of two different disjunctions can both be taken.
    expect(() => new RegExp("(?:(?<a>x)|z)(?:w|(?<a>y))")).toThrow(SyntaxError);
    expect(() => new RegExp("(?:(?<a>x)|z)(?:(?<a>y)|w)")).toThrow(SyntaxError);
    expect(() => new RegExp("(?:(?<a>x)|(?<a>y))(?<a>z)")).toThrow(SyntaxError);
    expect(() => new RegExp("(?:(?<a>x)|(?<a>y))|(?<a>z)(?:w|(?<a>v))")).toThrow(SyntaxError);
    expect(() => new RegExp("(?<a>x)|(?<b>y)(?<b>z)")).toThrow(SyntaxError);
    expect(() => new RegExp("(?<a>x)|(?<a>y)(?<a>w)")).toThrow(SyntaxError);
    expect(() => new RegExp(duplicateNames(1000) + "(?<a>z)")).toThrow(SyntaxError);
  });

  test("a group name must be a valid identifier", () => {
    expect(() => new RegExp("(?<1a>x)")).toThrow(SyntaxError);
    expect(() => new RegExp("(?<>x)")).toThrow(SyntaxError);
  });
});

describe("backreferences", () => {
  test("a numbered backreference matches what its group captured", () => {
    expect(/(a)\1/.test("aa")).toBe(true);
    expect(/(a)\1/.test("ab")).toBe(false);
    expect(/(a|b)\1/.exec("abba")[0]).toBe("bb");
    expect(/((a)|(b))\3/.test("bb")).toBe(true);
  });

  test("a backreference to a group that has not captured matches the empty string", () => {
    expect(/\1(a)/.exec("a")[0]).toBe("a");
    expect(/(?:(a)|b)\1/.exec("b")[0]).toBe("b");
  });

  test("a named backreference matches what its group captured", () => {
    expect(/(?<n>a|b)\k<n>/.exec("abba")[0]).toBe("bb");
    expect(/(?<n>a)\k<n>/.test("ab")).toBe(false);
    expect(/\k<n>(?<n>a)/.test("a")).toBe(true);
  });

  test("a backreference to a name that more than one group has uses the one that took part", () => {
    const re = /(?:(?<a>x)|(?<a>y))\k<a>/;
    expect(re.test("xx")).toBe(true);
    expect(re.test("yy")).toBe(true);
    expect(re.test("xy")).toBe(false);
    expect(re.test("yx")).toBe(false);
    const three = /^(?:(?<a>x)|(?<a>y)|(?<a>z))\k<a>$/;
    expect(three.test("zz")).toBe(true);
    expect(three.test("zx")).toBe(false);
  });

  test("a named backreference to a group that is missing", () => {
    expect(() => new RegExp("(?<a>x)\\k<b>")).toThrow(SyntaxError);
    expect(() => new RegExp("\\k<a>", "u")).toThrow(SyntaxError);
    expect(new RegExp("\\k<a>").test("k<a>")).toBe(true);
  });

  test("backreferences honour the i flag and sit in lookbehinds", () => {
    expect(/(?<n>a)\k<n>/i.test("aA")).toBe(true);
    expect(/(a)\1/i.test("aA")).toBe(true);
    expect(/(?<=(a)\1)b/.test("aab")).toBe(true);
    expect(/(?<=\1(a))b/.test("aab")).toBe(true);
  });

  test("3,000 named backreferences to one group compile and match", () => {
    const re = new RegExp("(?<n>a)" + "\\k<n>".repeat(3000));
    expect(re.test("a".repeat(3001))).toBe(true);
    expect(re.test("a".repeat(3000))).toBe(false);
  });
});

describe.runIf(typeof Goccia !== "undefined")("compile cost of a character class", () => {
  test.each(["", "u", "v", "i", "iu", "iv"])(
    "10,000 scattered characters cost at most about 3 times the linear growth over 1,000 with flags '%s'",
    (flags) => {
      expect(growth(scatteredClass, 1000, 10000, fresh, flags)).toBeLessThan(30);
    },
  );

  test("10,000 characters written last to first cost at most about 3 times the linear growth over 1,000", () => {
    expect(growth(descendingClass, 1000, 10000)).toBeLessThan(30);
  });

  test("10,000 subtractions from a class of 10,000 cost at most about 3 times the linear growth over 1,000", () => {
    expect(growth(subtractionChain, 1000, 10000, fresh, "v")).toBeLessThan(30);
  });

  test.each([
    ["subtractions of strings that are not there", stringOperation("--", "b")],
    ["subtractions of every string", stringOperation("--", "a")],
    ["intersections with no string in common", stringOperation("&&", "b")],
    ["intersections with the same strings", stringOperation("&&", "a")],
    ["strings with a chain of as many subtractions", stringSubtractionChain],
  ])("10,000 %s cost at most about 3 times the linear growth over 1,000", (_, make) => {
    expect(growth(make, 1000, 10000, fresh, "v")).toBeLessThan(30);
  });

  test("80,000 characters of short strings taken from long ones cost at most about 3 times the linear growth over 8,000", () => {
    expect(growth(shortFromLongStrings, 8000, 80000, fresh, "v")).toBeLessThan(30);
  });

  test("500 nested subtractions of a character before a class of 4,000 cost less than 3 times those of one after it", () => {
    // Only a character before the others is out of order at every level.
    expect(
      costRatio(
        nestedSubtraction(500, 4000, "\u{10FFFF}"),
        nestedSubtraction(500, 4000, "a"),
        1,
        fresh,
        "v",
      ),
    ).toBeLessThan(3);
  });
});
