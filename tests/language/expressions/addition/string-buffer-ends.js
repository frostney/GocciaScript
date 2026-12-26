/*---
description: Strings built by prepending and appending keep their text, and so does every string that shares their buffer
features: [addition, String]
---*/

// A concatenation of 256 code units or more is a view of a buffer with room at both ends: a prepend to the newest
// front of a buffer and an append to its newest end write in place (#3616). These check the text of every string such
// a loop makes, old and new, since an in-place write must never change a string another variable holds.

// the code units of s, read one by one
const units = (s) => {
  const r = [];
  for (const i of Array.from({ length: s.length }, (_, k) => k)) r.push(s.charCodeAt(i));
  return r;
};

describe("strings built in a buffer with room at both ends", () => {
  test("a run of one-byte prepends", () => {
    let s = "a".repeat(300);
    const kept = [];
    for (const _ of Array.from({ length: 200 })) {
      s = "bc" + s;
      kept.push(s);
    }
    expect(s).toBe("bc".repeat(200) + "a".repeat(300));
    kept.forEach((k, i) => expect(k).toBe("bc".repeat(i + 1) + "a".repeat(300)));
  });

  test("a run of two-byte prepends", () => {
    let s = "\u4e2d".repeat(300);
    for (const _ of Array.from({ length: 200 })) s = "\u0105\u010d" + s;
    expect(s).toBe("\u0105\u010d".repeat(200) + "\u4e2d".repeat(300));
    expect(s.charCodeAt(0)).toBe(0x105);
    expect(s.charCodeAt(s.length - 1)).toBe(0x4e2d);
  });

  test("prepends that change from one-byte to two-byte text halfway", () => {
    let s = "a".repeat(300);
    for (const i of Array.from({ length: 200 }, (_, k) => k)) s = (i < 100 ? "xy" : "\u03a9\u03a9") + s;
    expect(s).toBe("\u03a9\u03a9".repeat(100) + "xy".repeat(100) + "a".repeat(300));
  });

  test("prepends and appends mixed in one loop", () => {
    let s = "m".repeat(300);
    const kept = [];
    for (const _ of Array.from({ length: 150 })) {
      s = "<" + s + ">";
      kept.push(s);
    }
    expect(s).toBe("<".repeat(150) + "m".repeat(300) + ">".repeat(150));
    kept.forEach((k, i) => expect(k).toBe("<".repeat(i + 1) + "m".repeat(300) + ">".repeat(i + 1)));
  });

  test("a prefix longer than the string", () => {
    let s = "q".repeat(300);
    s = "p" + s;
    s = "p" + s;
    const long = "L".repeat(5000);
    const t = long + s;
    expect(t).toBe(long + "pp" + "q".repeat(300));
    expect(s).toBe("pp" + "q".repeat(300));
    expect("r" + s).toBe("rpp" + "q".repeat(300));
  });

  test("a string two variables share keeps its own text when each is prepended to", () => {
    let s = "s".repeat(300);
    s = "1" + s;
    s = "2" + s;
    const shared = s;
    const a = "A" + shared;
    const b = "B" + shared;
    const c = shared + "C";
    const d = shared + "D";
    expect(shared).toBe("21" + "s".repeat(300));
    expect(a).toBe("A21" + "s".repeat(300));
    expect(b).toBe("B21" + "s".repeat(300));
    expect(c).toBe("21" + "s".repeat(300) + "C");
    expect(d).toBe("21" + "s".repeat(300) + "D");
    expect("Z" + a).toBe("ZA21" + "s".repeat(300));
    expect(b + "Y").toBe("B21" + "s".repeat(300) + "Y");
  });

  test("a string prepended to itself", () => {
    let s = "x".repeat(300);
    s = "0" + s;
    s = "1" + s;
    const t = s + s;
    const u = s + s;
    expect(t).toBe(("10" + "x".repeat(300)).repeat(2));
    expect(u).toBe(t);
    expect(s).toBe("10" + "x".repeat(300));
  });

  test("slices of a prepended string keep their text after more prepends", () => {
    let s = "k".repeat(300);
    for (const i of Array.from({ length: 50 }, (_, k) => k)) s = String.fromCharCode(97 + (i % 26)) + s;
    const head = s.slice(0, 60);
    const middle = s.slice(10, 300);
    for (const _ of Array.from({ length: 50 })) s = "#" + s;
    expect(head).toBe(units(head).map((c) => String.fromCharCode(c)).join(""));
    expect(head.length).toBe(60);
    expect(s.slice(50, 110)).toBe(head);
    expect(s.slice(60, 350)).toBe(middle);
    expect(middle.slice(0, 5)).toBe("nmlkj");
  });

  test("a prepended string reads, compares and keys as its text does", () => {
    let s = "v".repeat(300);
    for (const _ of Array.from({ length: 40 })) s = "w" + s;
    const flat = "w".repeat(40) + "v".repeat(300);
    expect(s === flat).toBe(true);
    expect(s[0]).toBe("w");
    expect(s[39]).toBe("w");
    expect(s[40]).toBe("v");
    expect(s.at(-1)).toBe("v");
    expect(s.indexOf("v")).toBe(40);
    const o = { [s]: 1 };
    expect(o[flat]).toBe(1);
    expect(new Map([[flat, 2]]).get(s)).toBe(2);
  });
});
