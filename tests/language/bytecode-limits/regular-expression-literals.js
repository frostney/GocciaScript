/*---
description: A regular expression literal keeps its own pattern and flags after 65,535 and 65,536 constants in its function
features: [ShadowRealm]
---*/

const realm = new ShadowRealm();

// each "s<i>"; statement adds one constant to f ahead of the literals; f runs often enough for compiled tiers to take it
const program = (constants) => {
  const strings = Array.from({ length: constants }, (_, i) => `"s${i}";`).join(" ");
  return `(() => {
    const f = (seed) => {
      if (seed) { ${strings} }
      const plain = /needle/;
      const all = /needle/dgimsuy;
      const unordered = /needle/ymigsd;
      const sets = /needle/iv;
      return [plain.source, plain.flags, all.flags, unordered.flags, sets.flags, sets.test("NEEDLE")].join("|");
    };
    let out = "";
    let i = 0;
    while (i < 200) {
      out = f(false);
      i += 1;
    }
    return out;
  })()`;
};

describe("regular expression literal past 65,535 constants", () => {
  test.each([[65535], [65536]])("with %d constants ahead of it", (constants) => {
    expect(realm.evaluate(program(constants))).toBe("needle||dgimsuy|dgimsy|iv|true");
  });
});
