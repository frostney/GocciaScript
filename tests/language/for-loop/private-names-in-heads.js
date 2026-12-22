/*---
description: >
  A private name spelled like `in`, `of` or `as` in a for head is a member
  name, not the operator
features: [classes, private-fields, for-of, traditional-for-loop]
---*/

// ES2026 §14.7.4 and §14.7.5, with §12.7 PrivateIdentifier :: # IdentifierName.

describe("private names in for heads", () => {
  class Heads {
    #in = 0;
    #of = 0;
    #as = 0;
    #new = 0;
    #satisfies = 0;

    traditional() {
      const seen = [];
      let x;
      for (x = this.#in; x < 2; x++) seen.push(x);
      for (this.#of = 5; this.#of < 7; this.#of++) seen.push(this.#of);
      for (this.#of; this.#of < 8; this.#of++) seen.push(this.#of);
      for (this.#as; this.#as < 1; this.#as++) seen.push("as");
      for (this.#in; this.#in < 1; this.#in++) seen.push("in");
      for (this.#satisfies; this.#satisfies < 1; this.#satisfies++) seen.push("satisfies");
      return seen;
    }

    targets() {
      const seen = [];
      for (this.#of of [1, 2]) seen.push(this.#of);
      for (this.#as of [3]) seen.push(this.#as);
      for (this.#in of [4]) seen.push(this.#in);
      for (this.#new of [5]) seen.push(this.#new);
      for (this.#satisfies of [6]) seen.push(this.#satisfies);
      return seen;
    }

    divided() {
      const seen = [];
      this.#in = 12;
      for (let x = this.#in / 2 / 3; x < 3; x++) seen.push(x);
      return seen;
    }
  }

  test("a traditional head", () => {
    expect(new Heads().traditional()).toEqual([0, 1, 5, 6, 7, "as", "in", "satisfies"]);
  });

  test("a for-of target", () => {
    expect(new Heads().targets()).toEqual([1, 2, 3, 4, 5, 6]);
  });

  test("a / after the name divides", () => {
    expect(new Heads().divided()).toEqual([2]);
  });
});
