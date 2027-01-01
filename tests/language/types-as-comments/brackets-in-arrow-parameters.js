/*---
description: Comparisons, regular expressions and divisions in arrow parameter defaults and patterns keep their JavaScript reading
features: [types-as-comments, arrow-function, default-parameters, destructuring]
---*/

describe("brackets in arrow parameters in .js files", () => {
  const a = 1;
  const b = 2;
  const x = 6;
  const async = 5;

  test("a comparison with a regular expression's member", () => {
    expect(((p = (a < b > /x/.lastIndex)) => p)()).toBe(true);
    expect(((p = [a < b > /x/.lastIndex]) => p)()).toEqual([true]);
    expect(((p = `${a < b > /x/.lastIndex}`) => p)()).toBe("true");
    expect((({ k = a < b > /x/.lastIndex } = {}) => k)()).toBe(true);
    expect(((p = [a < b, x > /x/.lastIndex]) => p)()).toEqual([true, true]);
  });

  test("a comparison with a regular expression outside brackets that holds a bracket, a quote or a comma", () => {
    expect(((p = a < b > /[)]/g) => p)()).toBe(false);
    expect(((p = a < b > /"/g, q = 2) => [p, q])()).toEqual([false, 2]);
    expect(((p = a < b > /a, y/.lastIndex) => p)()).toBe(true);
    expect((async (p = a < b > /[(]/g) => p) instanceof Function).toBe(true);
    class C { p = (q = a < b > /[)]/g) => q; }
    expect(new C().p()).toBe(false);
  });

  test("a comparison with a value in parentheses", () => {
    expect(((p = [a < b, x > (7)]) => p)()).toEqual([true, false]);
    expect(((p = async < (x / 2)) => p)()).toBe(false);
  });

  test("divisions and regular expressions side by side", () => {
    expect(((p = (x / 2 / 3)) => p)()).toBe(1);
    expect(((p = [(x) / 2, /[)\]}]/.source, x / 3]) => p)()).toEqual([3, "[)\\]}]", 2]);
    expect(((p = `${x / 2}${/[}`]/.source}${x / 3}`) => p)()).toBe("3[}`]2");
    expect((([k = `${x / 2}`, l = /]/.source] = []) => [k, l])()).toEqual(["3", "]"]);
  });

  test("keywords as property names in a pattern", () => {
    const keyed = ({ class: c, function: f, new: n = x / 2, as }) => [c, f, n, as];

    expect(keyed({ class: 1, function: 2, as: 4 })).toEqual([1, 2, 3, 4]);
  });
});
