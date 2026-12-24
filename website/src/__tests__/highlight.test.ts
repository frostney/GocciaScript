import { describe, expect, test } from "bun:test";
import { highlightGoccia } from "@/lib/highlight";

/** Concatenate a token stream's raw text. The highlighter must round-trip
 *  the input verbatim — this is the cheap regression check that catches
 *  the OOM-on-`@` infinite loop and any other "scanner doesn't advance"
 *  bug class. */
function joinText<T extends { text: string }>(tokens: T[]): string {
  return tokens.map((t) => t.text).join("");
}

describe("highlightGoccia — JS/TS dispatcher", () => {
  test("never produces an empty token (non-advancing scanner)", () => {
    const src = "const x = 1 + 2;\n@decorator\nclass C {}\n";
    const tokens = highlightGoccia(src);
    for (const t of tokens) expect(t.text.length).toBeGreaterThan(0);
    expect(joinText(tokens)).toBe(src);
  });
});
