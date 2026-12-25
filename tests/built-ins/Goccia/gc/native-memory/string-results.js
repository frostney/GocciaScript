/*---
description: >
  A string result whose length the script chose is reserved before it is
  made: the buffer a concatenation grows into, and the copy a built-in makes
  of the text it built outside the heap. A result that does not fit is a
  catchable RangeError with the heap still within the limit, so a collection
  in the handler is not refused too.
features: [Goccia.gc]
---*/

// a module, for import.meta
export {};

const refusal = (fn) => {
  try {
    fn();
    return "none";
  } catch (error) {
    return error instanceof RangeError ? "RangeError" : String(error);
  }
};

// keeps results until one is refused, then collects with the kept ones still
// alive: before, the result that did not fit was made and kept, and this
// collection was refused because the heap was past the limit
const keepUntilRefused = (make) => {
  const kept = [];
  const refused = refusal(() => {
    for (const _ of Array.from({ length: 24 })) kept.push(make());
  });
  const afterwards = refusal(() => {
    Goccia.gc();
    return [1, 2, 3].map((n) => n * 2);
  });
  const results = kept.length;
  kept.length = 0;
  Goccia.gc();
  return { refused, afterwards, results };
};

// On main, the five concatenations, toWellFormed, Error.prototype.toString,
// Object.prototype.toString, join of a typed array, an Error's stack, the
// test of a result made when twice its size does not fit, import() with a
// type attribute, String of a symbol and a function's name from a computed
// key fail, and the test that the program goes on fails after them (alone it
// passes there). The other cases pass on main too, so they guard the change
// rather than prove it: the case conversions, normalize, the URI functions,
// btoa, the RegExp replace, import.meta.resolve, the TypeError and a HEAD
// response.
// scripts/test-cli-apps.ts catches main on the last three: by the count for
// import.meta.resolve, by the peak for the other two.
describe("a string result is reserved before it is made", () => {
  // each input is made in its own test, so that only one is alive at a time
  const plain = () => "a".repeat(2000000);

  test.each([
    ["+", plain, (s) => s + "y"],
    ["+ with the string on the right", plain, (s) => "y" + s],
    ["+ with a number", plain, (s) => s + 1],
    ["concat", plain, (s) => s.concat("y")],
    ["a template literal", plain, (s) => `${s}y`],
  ])("concatenation with %s", (_, input, make) => {
    const s = input();
    const { refused, afterwards, results } = keepUntilRefused(() => make(s));
    expect(refused).toBe("RangeError");
    expect(afterwards).toBe("none");
    expect(results > 0).toBe(true);
  });

  const upper = () => "A".repeat(2000000);
  const lone = () => "\ud800" + "a".repeat(1999999);
  const accented = () => "\u00e9".repeat(1000000);
  const escaped = () => "%41" + "a".repeat(1999999);

  test.each([
    ["toUpperCase", plain, (s) => s.toUpperCase()],
    ["toLowerCase", upper, (s) => s.toLowerCase()],
    ["toLocaleUpperCase", plain, (s) => s.toLocaleUpperCase()],
    ["toLocaleLowerCase", upper, (s) => s.toLocaleLowerCase()],
    ["toWellFormed", lone, (s) => s.toWellFormed()],
    ["normalize", accented, (s) => s.normalize("NFD")],
    ["encodeURIComponent", plain, (s) => encodeURIComponent(s)],
    ["encodeURI", plain, (s) => encodeURI(s)],
    ["decodeURIComponent", escaped, (s) => decodeURIComponent(s)],
    ["decodeURI", escaped, (s) => decodeURI(s)],
    ["btoa", () => "a".repeat(1500000), (s) => btoa(s)],
    ["replace with a RegExp", plain, (s) => s.replace(/a/, "b")],
    ["Error.prototype.toString", plain, (s) => Error.prototype.toString.call({ name: "E", message: s })],
    ["Object.prototype.toString", plain, (s) => Object.prototype.toString.call({ [Symbol.toStringTag]: s })],
    ["join of a typed array", () => new Uint8Array(1000000), (array) => array.join("xx")],
    ["an Error's stack", plain, (s) => new Error(s)],
    ["import.meta.resolve", plain, (s) => import.meta.resolve("./" + s)],
    // the TypeError's message quotes the key; the limit's RangeError passes through
    ["a TypeError that quotes a property key", plain, (s) => {
      try {
        return null[s];
      } catch (error) {
        if (error instanceof RangeError) throw error;
        return error.message;
      }
    }],
  ])("%s", (_, input, make) => {
    const s = input();
    const { refused, afterwards, results } = keepUntilRefused(() => make(s));
    expect(refused).toBe("RangeError");
    expect(afterwards).toBe("none");
    expect(results > 0).toBe(true);
  });

  test("a concatenation whose result fits is made when a buffer of twice its size does not fit", () => {
    // copies as large as the result are kept until one is refused, which
    // leaves less room than one result, then one is dropped: the result fits
    // and the buffer of twice its size does not
    const s = plain();
    const kept = [];
    const filled = refusal(() => {
      for (const _ of Array.from({ length: 24 })) kept.push("a".repeat(2000001));
    });
    kept.pop();
    const made = refusal(() => kept.push(s + "y"));
    const length = kept[kept.length - 1].length;
    kept.length = 0;
    Goccia.gc();
    expect(filled).toBe("RangeError");
    expect(made).toBe("none");
    expect(length).toBe(2000001);
  });

  test("a response without a body keeps its URL within the limit", async () => {
    // a HEAD response's URL is the request's, as long as the script made it. The URL is a quarter of the other
    // inputs: with one of 2,000,000 code units, its copies on the way in left no room beside what this file holds
    // under 32 MiB for even one response to be kept
    const url = "data:," + "a".repeat(500000);
    const kept = [];
    let refused = "none";
    try {
      for (const _ of Array.from({ length: 24 })) kept.push(await fetch(url, { method: "HEAD" }));
    } catch (error) {
      refused = error instanceof RangeError ? "RangeError" : String(error);
    }
    const afterwards = refusal(() => Goccia.gc());
    const results = kept.length;
    kept.length = 0;
    Goccia.gc();
    expect(refused).toBe("RangeError");
    expect(afterwards).toBe("none");
    expect(results > 0).toBe(true);
  });

  test("import() with a type attribute rejects with the limit's RangeError when its request key does not fit", async () => {
    // the request key copies the specifier: 18 MB beside the specifier's own 18 MB does not fit under 32 MiB
    const s = "./x".repeat(3000000);
    let result;
    try {
      result = typeof (await import(s, { with: { type: "text" } }));
    } catch (error) {
      result = error instanceof RangeError ? "RangeError" : String(error);
    }
    expect(result).toBe("RangeError");
  });

  test("the program goes on after each refusal", () => {
    const s = plain();
    expect(s.length).toBe(2000000);
    expect(("x" + s.slice(0, 300)).length).toBe(301);
  });

  // last, as each keeps memory to the end of the file: a computed key is
  // interned as a property key, and the tests after it had less room
  test.each([
    ["String of a symbol", () => Symbol(plain()), (symbol) => String(symbol)],
    ["a function's name from a computed key", plain, (s) => ({ [s]: () => 0 })[s].name],
  ])("%s", (_, input, make) => {
    const s = input();
    const { refused, afterwards, results } = keepUntilRefused(() => make(s));
    expect(refused).toBe("RangeError");
    expect(afterwards).toBe("none");
    expect(results > 0).toBe(true);
  });
});
