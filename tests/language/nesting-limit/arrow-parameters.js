/*---
description: Arrow parameters whose defaults and patterns nest further groups evaluate below the nesting limit and are a SyntaxError past it
features: [ShadowRealm, Goccia, arrow-function, default-parameters, destructuring-binding]
---*/

// At each '(' the parser looks ahead to decide whether it opens an arrow
// function's parameters, passing every group nested in it. A look-ahead at an
// inner '(' steps over the groups an outer one has passed, so these shapes
// parse in time linear in their size; scripts/test-cli-profiling.ts counts
// that work. Each shape returns its innermost value through every level.
const LIMIT_MESSAGE = "Nesting exceeds the supported limit of 1024 levels";
const DEEP = 30000;
const realm = new ShadowRealm();

const errorOf = (source) => {
  try {
    realm.evaluate(source);
  } catch (error) {
    return error;
  }
  return undefined;
};

const shapes = {
  "arrow defaults": (d) => `(${"(a = ".repeat(d)}7${") => a".repeat(d)})${"()".repeat(d)}`,
  "arrow defaults after a parameter": (d) => `${"((a, b = ".repeat(d)}7${") => b)".repeat(d)}${"()".repeat(d)}`,
  "object pattern defaults": (d) => `(${"({a = ".repeat(d)}7${"}) => a".repeat(d)})${"({})".repeat(d)}`,
  "array pattern defaults": (d) => `(${"([a = ".repeat(d)}7${"]) => a".repeat(d)})${"([])".repeat(d)}`,
  "parenthesized object values": (d) => `(${"{a: (".repeat(d)}7${")}".repeat(d)})${".a".repeat(d)}`,
  "parenthesized arrays": (d) => `${"([".repeat(d)}7${"])".repeat(d)}${"[0]".repeat(d)}`,
  "async arrow defaults": (d) => `typeof (${"async (a = ".repeat(d)}7${") => a".repeat(d)})`,
  "arrow defaults in pattern defaults": (d) =>
    `(${"(a = ({b = ".repeat(d)}7${"}) => b) => a".repeat(d)})${"()({})".repeat(d)}`,
};

describe("arrow parameter nesting", () => {
  for (const [name, source] of Object.entries(shapes)) {
    test(`${name} nested 300 deep evaluate`, () => {
      expect(realm.evaluate(source(300))).toBe(name === "async arrow defaults" ? "function" : 7);
    });

    test(`${name} nested ${DEEP} deep are a SyntaxError`, () => {
      const error = errorOf(source(DEEP));
      expect(error instanceof SyntaxError).toBe(true);
      expect(error.message.includes(LIMIT_MESSAGE)).toBe(true);
    });
  }
});
