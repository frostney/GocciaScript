/*---
description: A break without a label passes labelled statements that are not loops or switches, and leaves the loop or switch around them
features: [compat-label, compat-while-loops, switch, for-of]
---*/

describe("break without a label in a labelled block", () => {
  test("leaves the loop around the block", () => {
    const seen = [];
    for (const value of [1, 2, 3]) {
      block: {
        seen.push(value);
        if (value === 2) break;
        if (value === 1) break block;
        seen.push("unreachable");
      }
      seen.push(`after ${value}`);
    }

    expect(seen).toEqual([1, "after 1", 2]);
  });

  test("leaves the switch around the block", () => {
    const seen = [];
    switch (1) {
      case 1:
        block: {
          break;
        }
        seen.push("after block");
      default:
        seen.push("default");
    }

    expect(seen).toEqual([]);
  });

  test("leaves a while loop through nested labelled blocks", () => {
    let rounds = 0;
    while (rounds < 5) {
      rounds++;
      outer: {
        inner: {
          break;
        }
      }
    }

    expect(rounds).toBe(1);
  });

  test("is an early error when no loop or switch encloses the block", () => {
    expect(() => new Function("block: { break; }")).toThrow(SyntaxError);
  });
});
