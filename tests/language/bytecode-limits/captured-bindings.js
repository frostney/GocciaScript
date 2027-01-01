/*---
description: A function may capture more than 65,536 bindings of the functions around it
features: [ShadowRealm]
---*/

const realm = new ShadowRealm();
const list = (count, item, separator = " ") =>
  Array.from({ length: count }, (_, i) => item(i)).join(separator);

// inner captures every a<i> of outer (through mid) and every b<i> of mid; outer's and mid's own bindings stay below
// the register limit. It returns their sum, so a capture read from another one's place changes the result
const OUTER = 33000;
const captures = (total) => {
  const mid = total - OUTER;
  return `(() => {
    ${list(OUTER, (i) => `const a${i} = ${i};`)}
    const m = () => {
      ${list(mid, (i) => `const b${i} = ${OUTER + i};`)}
      const inner = () => [${list(OUTER, (i) => `a${i}`, ",")}, ${list(mid, (i) => `b${i}`, ",")}]
        .reduce((sum, value) => sum + value, 0);
      return inner();
    };
    return m();
  })()`;
};
const sumBelow = (total) => (total * (total - 1)) / 2;

// a function whose first captures are the total bindings of the arrow in it, so its own reads and writes name the
// captures after those
const afterCaptures = (total, declarations, body) => {
  const mid = total - OUTER;
  return `(() => {
    ${declarations}
    ${list(OUTER, (i) => `const a${i} = ${i};`)}
    const m = () => {
      ${list(mid, (i) => `const b${i} = ${OUTER + i};`)}
      const f = (n) => {
        const all = () => [${list(OUTER, (i) => `a${i}`, ",")}, ${list(mid, (i) => `b${i}`, ",")}];
        if (n < 0) { return all().length; }
        ${body}
      };
      return [f(0), f(1), f(2), f(-1)].join();
    };
    return m();
  })()`;
};

describe("captured bindings past 65,536", () => {
  test.each([65536, 65537, 66000])("a function that captures %d bindings reads each one", (total) => {
    expect(realm.evaluate(captures(total))).toBe(sumBelow(total));
  });

  test("so does one the Function constructor made", () => {
    expect(new Function(`return ${captures(65537)};`)()).toBe(sumBelow(65537));
  });

  test.each([65535, 65536])("a write to the capture after %d others is read back", (total) => {
    const source = afterCaptures(
      total,
      'let count = 5; let text = "s"; let last = [];',
      "count = count + n; text = text + count; last = [...last, n]; return `${count}${text}${last.length}`;",
    );
    expect(realm.evaluate(source)).toBe(`5s51,6s562,8s5683,${total}`);
  });

  test("super() in an arrow that captures more binds the constructor's this", () => {
    const source = afterCaptures(
      66000,
      "class Base { constructor(...values) { this.values = values; } }",
      `class Derived extends Base {
        constructor(spread) {
          const start = () => {
            const all = () => [${list(OUTER, (i) => `a${i}`, ",")}, ${list(66000 - OUTER, (i) => `b${i}`, ",")}];
            if (n < 0) { return all(); }
            if (spread) { super(...[n, 1, 2]); } else { super(n, 3); }
            return this.values.join("");
          };
          const started = start();
          this.started = started;
        }
      }
      return new Derived(true).started + "|" + new Derived(false).started;`,
    );
    expect(realm.evaluate(source)).toBe("012|03,112|13,212|23,66000");
  });
});
