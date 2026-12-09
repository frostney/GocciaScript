/*---
description: >
  Allocations whose size the script chose are refused before they are made
  when they cannot fit under the memory limit, and memory held outside the
  heap (property keys, symbols, a builder's text) is refused once it fills the
  limit. A substring copied out of a string built by concatenation is such an
  allocation. Each refusal is a catchable RangeError, and the program goes on.
features: [Goccia.gc]
---*/

const refusal = (fn) => {
  try {
    fn();
    return "none";
  } catch (error) {
    return error instanceof RangeError ? "RangeError" : String(error);
  }
};

describe("memory limit refusals", () => {
  test("an array's elements, before they are allocated", () => {
    expect(refusal(() => new Array(6e7))).toBe("RangeError");
    expect(refusal(() => { const a = []; a.length = 6e7; })).toBe("RangeError");
  });

  test("a built string, before it is allocated", () => {
    expect(refusal(() => "".padEnd(5e8, "ab"))).toBe("RangeError");
    expect(refusal(() => "ab".repeat(2.5e8))).toBe("RangeError");
  });

  test("a copy whose indices cannot fit, before it reads the source", () => {
    let reads = 0;
    const source = { length: 7e7, get 0() { reads++; return 0; } };
    expect(refusal(() => Array.prototype.toSpliced.call(source, 0, 0))).toBe("RangeError");
    expect(reads).toBe(0);
  });

  test("a builder's text, once it fills the limit", () => {
    expect(refusal(() => new Array(2e8).join("ab"))).toBe("RangeError");
  });

  test("a substring copied out of a built string, before it is copied", () => {
    // a string built by concatenation keeps its characters in a growable
    // buffer, so a long substring of it is a copy: refused before it is made,
    // so a collection with the copies kept so far still alive does not refuse
    // again
    let built = " ";
    for (const _ of Array.from({ length: 2000 })) built += "x".repeat(1000);
    const kept = [];
    const refused = refusal(() => {
      for (const _ of Array.from({ length: 12 })) kept.push(built.slice(1));
    });
    const afterwards = refusal(() => {
      Goccia.gc();
      return [1, 2, 3].map((n) => n * 2);
    });
    const copies = kept.length;
    kept.length = 0;
    expect(refused).toBe("RangeError");
    expect(afterwards).toBe("none");
    expect(copies > 0).toBe(true);
    expect(built.length).toBe(2000001);
  });

  test("a refused match with the g flag leaves lastIndex at the refused match's end", () => {
    // the state exec leaves when its result is refused: the match was found,
    // its copy was not made. Finding the match takes memory too (the
    // matcher's own tables, up to 2 MB a match), and a match refused for
    // those leaves lastIndex where the attempt began, so the room left is
    // bounded on both sides: 3 MB copies are kept until one is refused, which
    // leaves less than 3 MB, then one is dropped. Between 3 and 6 MB are free:
    // the matcher fits, the 8 MB copy of its match does not.
    let built = " ";
    for (const _ of Array.from({ length: 4000 })) built += "x".repeat(1000);
    const kept = [];
    const filled = refusal(() => {
      for (const _ of Array.from({ length: 16 })) kept.push(built.slice(1, 1500001));
    });
    kept.pop();
    const pattern = /x+/g;
    pattern.lastIndex = 5;
    const refused = refusal(() => built.match(pattern));
    const lastIndex = pattern.lastIndex;
    kept.length = 0;
    expect(filled).toBe("RangeError");
    expect(refused).toBe("RangeError");
    expect(lastIndex).toBe(4000001);
  });

  test("the program goes on after each refusal", () => {
    expect(Array.from({ length: 1000 }, (_, i) => i * 2)[999]).toBe(1998);
  });

  // last: the keys live as long as the engine, so they keep most of the limit
  test("fresh property keys, once they fill the limit", () => {
    expect(refusal(() => {
      const o = {};
      for (const i of Array.from({ length: 2e6 }, (_, i) => i)) o["k" + i] = 0;
    })).toBe("RangeError");
  });
});
