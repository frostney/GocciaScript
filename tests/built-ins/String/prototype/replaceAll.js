import {
  buildDifferentialCorpus,
  fibonacciMiss,
  manyNearMatches,
  manyShortMatches,
  periodicSingle,
  plainReplaceAll,
  searchGrowth,
} from "./helpers/search-cost-fixtures.js";

describe('String.prototype.replaceAll', () => {
  test('replaces all occurrences of a substring', () => {
    expect('aabbcc'.replaceAll('b', 'x')).toBe('aaxxcc');
  });

  test('replaces all occurrences when multiple exist', () => {
    expect('hello world hello'.replaceAll('hello', 'hi')).toBe('hi world hi');
  });

  test('returns original string when search not found', () => {
    expect('hello'.replaceAll('xyz', 'abc')).toBe('hello');
  });

  test('replaces with empty string', () => {
    expect('aabbcc'.replaceAll('b', '')).toBe('aacc');
  });

  test('replaceAll with callback function', () => {
    const result = 'hello hello'.replaceAll('hello', (match) => match.toUpperCase());
    expect(result).toBe('HELLO HELLO');
  });

  test('replaceAll string search uses UTF-16 offsets', () => {
    const emoji = String.fromCodePoint(0x1f600);

    expect((emoji + 'a').replaceAll('a', '$`')).toBe(emoji + emoji);
    expect((emoji + 'a').replaceAll('a', (match, offset) => String(offset))).toBe(emoji + '2');
  });

  test('no occurrences returns original', () => {
    const str = 'hello';
    expect(str.replaceAll('xyz', 'abc')).toBe('hello');
  });

  test('replaceAll supports global regex arguments', () => {
    expect('abcabc'.replaceAll(/bc/g, 'X')).toBe('aXaX');
    expect('abcabc'.replaceAll(/(b)(c)/g, (match, b, c) => c + b)).toBe('acbacb');
  });

  test('replaceAll rejects non-global regex arguments', () => {
    expect(() => {
      'abcabc'.replaceAll(/bc/, 'X');
    }).toThrow(TypeError);
  });

  test('replaceAll expands regex replacement tokens', () => {
    expect('abcabc'.replaceAll(/(b)(c)/g, '<$2$1>')).toBe('a<cb>a<cb>');
    expect('aba'.replaceAll(/a/g, '$$')).toBe('$b$');
  });

  test('replaceAll expands named regex replacement tokens', () => {
    const re = new RegExp('(?<year>\\d{4})-(?<month>\\d{2})-(?<day>\\d{2})', 'g');
    expect('2026-04-07'.replaceAll(re, '$<day>/$<month>/$<year>')).toBe(
      '07/04/2026'
    );
  });

  test('replaceAll expands string replacement tokens', () => {
    expect('aXbXc'.replaceAll('X', '$$')).toBe('a$b$c');
    expect('aXbXc'.replaceAll('X', '$&')).toBe('aXbXc');
    expect('aXbXc'.replaceAll('X', '$`')).toBe('aabaXbc');
    expect('aXbXc'.replaceAll('X', "$'")).toBe('abXcbcc');
    expect('aXbXc'.replaceAll('X', '$1')).toBe('a$1b$1c');
  });

  test('replaceAll handles empty string search values', () => {
    expect('abc'.replaceAll('', '-')).toBe('-a-b-c-');
    expect('é'.replaceAll('', '-')).toBe('-é-');
    expect(String.fromCodePoint(0x1f600).replaceAll('', '-')).toBe('-\uD83D-\uDE00-');
  });

  test('replaceAll calls function replacer for empty string search values', () => {
    const offsets = [];
    const result = 'ab'.replaceAll('', (match, offset, input) => {
      offsets.push(offset);
      expect(match).toBe('');
      expect(input).toBe('ab');
      return String(offset);
    });

    expect(result).toBe('0a1b2');
    expect(offsets).toEqual([0, 1, 2]);
  });

  test('replaceAll calls function replacer for empty string at UTF-16 offsets', () => {
    const offsets = [];
    const result = String.fromCodePoint(0x1f600).replaceAll('', (match, offset) => {
      offsets.push(offset);
      return String(offset);
    });

    expect(result).toBe('0\uD83D1\uDE002');
    expect(offsets).toEqual([0, 1, 2]);
  });

  test('replaceAll dispatches through Symbol.replace', () => {
    const searchValue = {
      [Symbol.replace](input, replacement) {
        expect(input).toBe('abc');
        expect(replacement).toBe('x');
        return 'custom replaceAll';
      },
    };

    expect('abc'.replaceAll(searchValue, 'x')).toBe('custom replaceAll');
  });

  test('Symbol.replace fires before ToString on the receiver (ES2026 §22.1.3.20 step 2.c-d)', () => {
    let poisoned = false;
    let replacerFired = false;
    const poison = { toString() { poisoned = true; return ''; } };
    const searchValue = {
      [Symbol.match]: false,
      flags: 'g',
      [Symbol.replace]() { replacerFired = true; return 'ok'; },
    };
    ''.replaceAll.call(poison, searchValue, 'x');
    expect(replacerFired).toBe(true);
    expect(poisoned).toBe(false);
  });

  test('Symbol.replace receives O directly, not a stringified copy', () => {
    const receiver = { tag: 'unique-receiver' };
    let receivedThis;
    const searchValue = {
      [Symbol.match]: false,
      flags: 'g',
      [Symbol.replace](o) { receivedThis = o; return 'ok'; },
    };
    ''.replaceAll.call(receiver, searchValue, 'x');
    expect(receivedThis).toBe(receiver);
  });

  test('throws TypeError when called on null or undefined', () => {
    expect(() => ''.replaceAll.call(null, /x/g, 'y')).toThrow(TypeError);
    expect(() => ''.replaceAll.call(undefined, /x/g, 'y')).toThrow(TypeError);
  });

  test('rejects Symbol.match truthy object without global flag', () => {
    expect(() => {
      'abc'.replaceAll({ [Symbol.match]: true, flags: '' }, 'x');
    }).toThrow(TypeError);
  });

  test('accepts Symbol.match truthy object with global flag', () => {
    const obj = {
      flags: 'g',
      [Symbol.match]: true,
      [Symbol.replace](str, rep) { return 'ok'; },
    };
    expect('abc'.replaceAll(obj, 'x')).toBe('ok');
  });

  test('throws TypeError when IsRegExp object has null flags', () => {
    expect(() => {
      'abc'.replaceAll({ [Symbol.match]: true, flags: null }, 'x');
    }).toThrow(TypeError);
  });

  test('throws TypeError when IsRegExp object has undefined flags', () => {
    expect(() => {
      'abc'.replaceAll({ [Symbol.match]: true }, 'x');
    }).toThrow(TypeError);
  });

  test('matches a plain search over generated repetitive strings and lone surrogates', () => {
    const corpus = buildDifferentialCorpus();
    for (const [text, search] of corpus) {
      expect(text.replaceAll(search, 'X')).toBe(plainReplaceAll(text, search, 'X'));
      expect(text.replaceAll(search, () => 'Y')).toBe(plainReplaceAll(text, search, 'Y'));
    }
  });

  test('keeps search state valid when a replacer callback allocates and triggers collection', () => {
    const needle = "a".repeat(80) + "b";
    const unit = "a".repeat(80) + "c" + needle;
    const text = unit.repeat(5);
    const seen = [];
    const result = text.replaceAll(needle, (match, offset) => {
      seen.push(offset);
      if (typeof Goccia !== "undefined" && typeof Goccia.gc === "function") Goccia.gc();
      return `[${match.length}]`;
    });
    expect(seen).toEqual([81, 243, 405, 567, 729]);
    expect(result).toBe(("a".repeat(80) + "c[81]").repeat(5));
  });
});

describe.runIf(typeof Goccia !== "undefined")("String.prototype.replaceAll search cost", () => {
  const run = (h, p) => h.replaceAll(p, "x");

  test("periodic single-character search stays linear", () => {
    expect(searchGrowth(periodicSingle, 5000, 50000, run)).toBeLessThan(30);
  });

  test("Fibonacci word search stays linear", () => {
    expect(searchGrowth(fibonacciMiss, 5000, 50000, run)).toBeLessThan(30);
  });

  test("many short matches with near matches stay linear", () => {
    expect(searchGrowth(manyShortMatches, 4000, 40000, run)).toBeLessThan(30);
  });

  test("many long near matches reuse prepared search state and stay linear", () => {
    expect(searchGrowth(manyNearMatches, 5000, 50000, run)).toBeLessThan(30);
  });
});
