/*---
description: A labelled jump out of an inner loop keeps the variables of closures that stand after it in the loop body
features: [compat-label, compat-while-loops, for-of, class-fields]
---*/

describe("labelled jump before the closure in the loop body", () => {
  test("continue gives each iteration of the outer loop its own variable", () => {
    const readers = [];
    let rounds = 0;
    outer: while (rounds < 2) {
      rounds++;
      let own = "own" + rounds;
      for (const second of [false, true]) {
        if (second) continue outer;
        readers.push(() => own);
      }
    }

    expect(readers.map((read) => read())).toEqual(["own1", "own2"]);
  });

  test("break out of a block keeps the block's variable", () => {
    const readers = [];
    block: {
      let own = "own";
      for (const second of [false, true]) {
        if (second) break block;
        readers.push(() => own);
      }
    }
    {
      let a = "a";
      let b = "b";
      let c = "c";
      let d = "d";
    }

    expect(readers.map((read) => read())).toEqual(["own"]);
  });

  test("continue closes a variable captured in the condition after the body", () => {
    const readers = [];
    let rounds = 0;
    outer: while (rounds < 2) {
      rounds++;
      let own = "own" + rounds;
      let turns = 0;
      do {
        if (turns++) continue outer;
      } while (readers.push(() => own));
    }

    expect(readers.map((read) => read())).toEqual(["own1", "own2"]);
  });

  test("continue keeps the variables of class methods and field initializers", () => {
    const makers = [];
    let rounds = 0;
    outer: while (rounds < 2) {
      rounds++;
      let own = "own" + rounds;
      for (const second of [false, true]) {
        if (second) continue outer;
        class Reader {
          field = own;
          read() {
            return own;
          }
        }
        makers.push(Reader);
      }
    }
    const readers = makers.map((Reader) => new Reader());

    expect(readers.map((reader) => reader.read())).toEqual(["own1", "own2"]);
    expect(readers.map((reader) => reader.field)).toEqual(["own1", "own2"]);
  });
});
