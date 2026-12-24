/*---
description: Nested namespaces, exported or not, and dotted names, as TypeScript's emit nests them
features: [namespace-declaration]
---*/

namespace Outer {
  const local = "outer local";
  export const shared = "outer";
  export namespace Inner {
    export const shared = "inner";
    export const readShared = () => shared;
    export const readLocal = () => local;
  }
  namespace Hidden {
    export const value = 7;
  }
  export const readHidden = () => Hidden.value;
  export const readInner = () => Inner.shared;
  export const readShared = () => shared;
}

test("an exported nested namespace is a property of the enclosing namespace's object", () => {
  expect(Outer.Inner.shared).toBe("inner");
  expect(Outer.readInner()).toBe("inner");
});

test("a nested namespace that is not exported is local to the enclosing body", () => {
  expect("Hidden" in Outer).toBe(false);
  expect(Outer.readHidden()).toBe(7);
});

test("an inner namespace's export shadows the outer one's, and the body sees the outer locals", () => {
  expect(Outer.Inner.readShared()).toBe("inner");
  expect(Outer.readShared()).toBe("outer");
  expect(Outer.Inner.readLocal()).toBe("outer local");
});

namespace Reaching {
  export const base = 10;
  export namespace Deeper {
    export const plusOne = () => base + 1;
  }
}

test("an inner namespace reads the outer namespace's export through its object", () => {
  expect(Reaching.Deeper.plusOne()).toBe(11);
  Reaching.base = 20;
  expect(Reaching.Deeper.plusOne()).toBe(21);
});

namespace Company.Team.Members {
  export const lead = "Ada";
}

namespace Company.Team {
  export const size = 3;
  export const leadName = () => Members.lead;
}

test("a dotted name declares a namespace for each part, each exported from the one before", () => {
  expect(Company.Team.Members.lead).toBe("Ada");
  expect(Object.keys(Company)).toEqual(["Team"]);
});

test("a second dotted declaration adds to the same objects", () => {
  expect(Company.Team.size).toBe(3);
  expect(Company.Team.leadName()).toBe("Ada");
});
