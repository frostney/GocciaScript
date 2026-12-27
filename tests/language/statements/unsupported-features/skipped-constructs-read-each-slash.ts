/*---
description: >
  A construct that warning mode skips is read with the goal each token needs,
  as the parser reads it with the construct's option on, in a TypeScript file
  too, with annotations and assertions before a slash.
features: [parser-warnings, unsupported-features, types-as-comments]
---*/

const hasGoccia = typeof Goccia !== "undefined";

describe.runIf(hasGoccia)("each construct that warning mode skips in a TypeScript file", () => {
  test("an annotated function declaration", () => {
    let x = 1;
    function f<T>(s: string, n: number = 4 / 2): number {
      const a: number = (4 as number) / 2;
      let b = 8;
      b /= 2;
      const re: RegExp = /[/{]/;
      const t = `${a / 2}}{${{ a }.a / 2}`;
      // a } and a /
      /* } / */
      x = 2;
      return a;
    }
    const after = 2 / 2;
    expect(x).toBe(1);
    expect(after).toBe(1);
  });

  test("an annotated async function", () => {
    let x = 1;
    async function f(): Promise<number> {
      const a: number = (4 as number) / 2;
      let b = 8;
      b /= 2;
      const re: RegExp = /[/{]/;
      const t = `${a / 2}}{${{ a }.a / 2}`;
      // a } and a /
      /* } / */
      x = 2;
      return (await Promise.resolve(4)) / 2;
    }
    const after = 4 / 2;
    expect(x).toBe(1);
    expect(after).toBe(2);
  });

  test("the body of a for(;;) loop", () => {
    let x = 1;
    for (let i: number = 0; i < 4 / 2; i++) {
      const a: number = (4 as number) / 2;
      let b = 8;
      b /= 2;
      const re: RegExp = /[/{]/;
      const t = `${a / 2}}{${{ a }.a / 2}`;
      // a } and a /
      /* } / */
      x = 2;
    }
    const after = 6 / 2;
    expect(x).toBe(1);
    expect(after).toBe(3);
  });
});
