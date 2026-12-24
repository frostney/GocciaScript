/*---
description: A break in a finally block leaves a while loop with the variables of the try block's closures intact
features: [compat-while-loops, try-catch-finally, for-of]
---*/

describe("break in a finally block with closures in the try block", () => {
  test("keeps the variable when a break started the finally block", () => {
    const readers = [];
    let rounds = 0;
    while (rounds < 2) {
      rounds++;
      try {
        let inner = "inner" + rounds;
        readers.push(() => inner);
        break;
      } finally {
        break;
      }
    }
    {
      let a = "a";
      let b = "b";
      let c = "c";
      let d = "d";
    }

    expect(readers.map((read) => read())).toEqual(["inner1"]);
  });

  test("keeps the variable when a return in a loop started the finally block", () => {
    const run = () => {
      const readers = [];
      let rounds = 0;
      while (rounds < 2) {
        rounds++;
        try {
          let inner = "inner" + rounds;
          readers.push(() => inner);
          for (const value of [1]) {
            return "left";
          }
        } finally {
          break;
        }
      }
      {
        let a = "a";
        let b = "b";
        let c = "c";
        let d = "d";
      }
      return readers.map((read) => read());
    };

    expect(run()).toEqual(["inner1"]);
  });

  test("keeps the variable of a closure that stands after the return", () => {
    const run = () => {
      const readers = [];
      let rounds = 0;
      while (rounds < 2) {
        rounds++;
        try {
          let inner = "inner" + rounds;
          for (const second of [false, true]) {
            if (second) return "left";
            readers.push(() => inner);
          }
        } finally {
          continue;
        }
      }
      {
        let a = "a";
        let b = "b";
        let c = "c";
        let d = "d";
      }
      return readers.map((read) => read());
    };

    expect(run()).toEqual(["inner1", "inner2"]);
  });
});
