/*---
description: Labelled jumps that go through one finally block, or several, each go on at their own statement
features: [labels, try-finally, compat-traditional-for-loop, compat-while-loops]
---*/

describe("labelled jumps through finally blocks", () => {
  const walk = (way) => {
    const seen = [];
    a: for (let i = 0; i < 2; i++) {
      b: for (let j = 0; j < 2; j++) {
        c: {
          try {
            d: for (let k = 0; k < 2; k++) {
              try {
                if (way === 1) break a;
                if (way === 2) continue a;
                if (way === 3) break b;
                if (way === 4) continue b;
                if (way === 5) break c;
                if (way === 6) break d;
                if (way === 7) continue d;
                if (way === 8) return "return";
              } finally {
                seen.push(`x${i}${j}${k}`);
              }
              seen.push("d");
            }
            seen.push("try");
          } finally {
            seen.push(`y${i}${j}`);
          }
          seen.push("c");
        }
        seen.push("b");
      }
      seen.push("a");
    }
    return seen.join(" ");
  };

  test("every target is reached through both blocks", () => {
    expect([1, 2, 3, 4, 5, 6, 7, 8].map(walk)).toEqual([
      "x000 y00",
      "x000 y00 x100 y10",
      "x000 y00 a x100 y10 a",
      "x000 y00 x010 y01 a x100 y10 x110 y11 a",
      "x000 y00 b x010 y01 b a x100 y10 b x110 y11 b a",
      "x000 try y00 c b x010 try y01 c b a x100 try y10 c b x110 try y11 c b a",
      "x000 x001 try y00 c b x010 x011 try y01 c b a x100 x101 try y10 c b x110 x111 try y11 c b a",
      "return",
    ]);
  });

  test("and through a finally block that holds another one", () => {
    const run = (way) => {
      const seen = [];
      let rounds = 0;
      a: while (rounds++ < 2) {
        b: for (const item of ["p", "q"]) {
          try {
            try {
              if (way === 1) break a;
              if (way === 2) continue a;
              if (way === 3) break b;
              if (way === 4) continue b;
              if (way === 5) return "return";
              if (way === 6) throw "error";
            } finally {
              try {
                seen.push(`x${item}`);
              } finally {
                seen.push("y");
              }
            }
          } catch (error) {
            seen.push(error);
          } finally {
            try {
              seen.push("z");
            } finally {
              seen.push("w");
            }
          }
          seen.push("b");
        }
        seen.push("a");
      }
      return seen.join(" ");
    };
    const all = (way, item) => `x${item} y${way === 6 ? " error" : ""} z w`;

    expect([1, 2, 3, 4, 5, 6].map(run)).toEqual([
      all(1, "p"),
      `${all(2, "p")} ${all(2, "p")}`,
      `${all(3, "p")} a ${all(3, "p")} a`,
      `${all(4, "p")} ${all(4, "q")} a ${all(4, "p")} ${all(4, "q")} a`,
      "return",
      `${all(6, "p")} b ${all(6, "q")} b a ${all(6, "p")} b ${all(6, "q")} b a`,
    ]);
  });
});

describe("the place of an error thrown after a finally block that labelled jumps share", () => {
  const lineIn = (run, n) => {
    try {
      run(n);
    } catch (error) {
      return Number(error.stack.match(/at run .*?:(\d+):\d+/)[1]);
    }
  };

  test("is the first of the jumps that go on together", () => {
    const unclosable = { [Symbol.iterator]: () => ({ next: () => ({ done: false }), return: () => 1 }) };
    const run = (n) => {
      outer: for (const _ of [1]) {
        try {
          for (const _ of unclosable) {
            try {
              if (n === 0) null.missing;
              if (n === 1) break outer;
              if (n === 2) return n;
              if (n === 3) return n;
              if (n === 4) continue outer;
            } finally {
              try { n += 0; } finally { n += 0; }
            }
          }
        } finally {
          try { n += 0; } finally { n += 0; }
        }
      }
    };
    const first = lineIn(run, 0) + 1;

    expect([1, 2, 3, 4].map((n) => lineIn(run, n))).toEqual([first, first, first, first]);
  });
});
