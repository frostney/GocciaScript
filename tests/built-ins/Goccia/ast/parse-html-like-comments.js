/*---
description: goccia:ast lists an HTML-like comment as a line comment in the annex-b mode
features: [Goccia, experimental-ast]
---*/

import { parse } from "goccia:ast";

describe("ast.parse HTML-like comments", () => {
  const source = "a; <!-- opening\n--> closing\nb; // line\n";
  const options = { module: false, compat: ["annex-b"] };
  const textOf = ({ start, end }) => source.slice(start, end);

  test("each is a comment of kind Line with its mark", () => {
    const { comments } = parse(source, options);
    expect(comments.map((comment) => [comment.kind, textOf(comment)])).toEqual([
      ["Line", "<!-- opening"],
      ["Line", "--> closing"],
      ["Line", "// line"],
    ]);
  });

  test("each is a token of type LineComment", () => {
    const { tokens } = parse(source, { ...options, tokens: true });
    expect(tokens.filter(({ type }) => type === "LineComment").map(textOf)).toEqual([
      "<!-- opening",
      "--> closing",
      "// line",
    ]);
  });
});
