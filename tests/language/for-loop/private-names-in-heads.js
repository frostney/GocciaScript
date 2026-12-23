/*---
description: >
  A private name spelled like `in`, `of` or `as` in a for head is a member
  name, not the operator
features: [classes, private-fields, for-of, traditional-for-loop]
---*/

// ES2026 §14.7.4 and §14.7.5, with §12.7 PrivateIdentifier :: # IdentifierName.

describe("private names in for heads", () => {
  test("#in in a traditional head's initializer", () => {
    class C {
      #in = 0;
      run() { const seen = []; let x; for (x = this.#in; x < 2; x++) seen.push(x); return seen; }
    }
    expect(new C().run()).toEqual([0, 1]);
  });

  test("#of assigned in a traditional head's initializer", () => {
    class C {
      #of = 0;
      run() { const seen = []; for (this.#of = 5; this.#of < 7; this.#of++) seen.push(this.#of); return seen; }
    }
    expect(new C().run()).toEqual([5, 6]);
  });

  test("#of alone in a traditional head", () => {
    class C {
      #of = 0;
      run() { const seen = []; for (this.#of; this.#of < 1; this.#of++) seen.push(this.#of); return seen; }
    }
    expect(new C().run()).toEqual([0]);
  });

  test("#as alone in a traditional head", () => {
    class C {
      #as = 0;
      run() { const seen = []; for (this.#as; this.#as < 1; this.#as++) seen.push(this.#as); return seen; }
    }
    expect(new C().run()).toEqual([0]);
  });

  test("#in alone in a traditional head", () => {
    class C {
      #in = 0;
      run() { const seen = []; for (this.#in; this.#in < 1; this.#in++) seen.push(this.#in); return seen; }
    }
    expect(new C().run()).toEqual([0]);
  });

  test("#satisfies alone in a traditional head", () => {
    class C {
      #satisfies = 0;
      run() {
        const seen = [];
        for (this.#satisfies; this.#satisfies < 1; this.#satisfies++) seen.push(this.#satisfies);
        return seen;
      }
    }
    expect(new C().run()).toEqual([0]);
  });

  test("a / after the name divides in a traditional head", () => {
    class C {
      #in = 12;
      run() { const seen = []; for (let x = this.#in / 2 / 3; x < 3; x++) seen.push(x); return seen; }
    }
    expect(new C().run()).toEqual([2]);
  });

  test("#of as a for-of target", () => {
    class C { #of; run() { const seen = []; for (this.#of of [1, 2]) seen.push(this.#of); return seen; } }
    expect(new C().run()).toEqual([1, 2]);
  });

  test("#as as a for-of target", () => {
    class C { #as; run() { const seen = []; for (this.#as of [1]) seen.push(this.#as); return seen; } }
    expect(new C().run()).toEqual([1]);
  });

  test("#in as a for-of target", () => {
    class C { #in; run() { const seen = []; for (this.#in of [1]) seen.push(this.#in); return seen; } }
    expect(new C().run()).toEqual([1]);
  });

  test("#new as a for-of target", () => {
    class C { #new; run() { const seen = []; for (this.#new of [1]) seen.push(this.#new); return seen; } }
    expect(new C().run()).toEqual([1]);
  });

  test("#satisfies as a for-of target", () => {
    class C {
      #satisfies;
      run() { const seen = []; for (this.#satisfies of [1]) seen.push(this.#satisfies); return seen; }
    }
    expect(new C().run()).toEqual([1]);
  });
});
