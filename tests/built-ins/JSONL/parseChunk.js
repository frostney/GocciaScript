import * as JSONL from "goccia:jsonl";

describe("JSONL.parseChunk", () => {
  test("parses complete records and leaves an incomplete record unread", () => {
    const input = '{"id":1}\n{"id":2}\n{"id":';
    const secondNewline = input.indexOf("\n", input.indexOf("\n") + 1);
    const result = JSONL.parseChunk(input);

    expect(result.values.length).toBe(2);
    expect(result.values[0].id).toBe(1);
    expect(result.values[1].id).toBe(2);
    expect(result.read).toBe(secondNewline);
    expect(result.done).toBe(false);
    expect(result.error).toBe(null);
  });

  test("marks a fully consumed chunk as done", () => {
    const input = '{"id":1}\n{"id":2}';
    const result = JSONL.parseChunk(input);

    expect(result.values.length).toBe(2);
    expect(result.read).toBe(input.length);
    expect(result.done).toBe(true);
    expect(result.error).toBe(null);
  });

  test("returns a SyntaxError object for invalid data lines", () => {
    const input = '{"id":1}\n{invalid}\n{"id":2}\n';
    const firstNewline = input.indexOf("\n");
    const result = JSONL.parseChunk(input);

    expect(result.values.length).toBe(1);
    expect(result.values[0].id).toBe(1);
    expect(result.read).toBe(firstNewline);
    expect(result.done).toBe(false);
    expect(result.error instanceof SyntaxError).toBe(true);
    expect(result.error.message.includes("JSONL line 2")).toBe(true);
  });

  test("supports Uint8Array ranges", () => {
    const bytes = new Uint8Array([
      0x7b, 0x22, 0x61, 0x22, 0x3a, 0x31, 0x7d, 0x0a, 0x7b, 0x22, 0x62, 0x22,
      0x3a, 0x32, 0x7d, 0x0a, 0x7b, 0x22, 0x63, 0x22, 0x3a, 0x33, 0x7d, 0x0a,
    ]);
    const result = JSONL.parseChunk(bytes, 8, 16);

    expect(result.values.length).toBe(1);
    expect(result.values[0].b).toBe(2);
    expect(result.read).toBe(16);
    expect(result.done).toBe(true);
    expect(result.error).toBe(null);
  });

  test("handles NaN and infinities in start/end offsets", () => {
    const input = '{"id":1}\n{"id":2}\n';

    expect(JSONL.parseChunk(input, NaN).values.length).toBe(2);
    expect(JSONL.parseChunk(input, -Infinity).values.length).toBe(2);
    expect(JSONL.parseChunk(input, Infinity).values.length).toBe(0);
    expect(JSONL.parseChunk(input, 0, Infinity).values.length).toBe(2);
    expect(JSONL.parseChunk(input, 0, -Infinity).values.length).toBe(0);
  });

  test("throws TypeError for unsupported typed array input", () => {
    expect(() => JSONL.parseChunk(new Int8Array([123]))).toThrow(TypeError);
  });

  // #2649: the scan that finds where an incomplete final record ends matches no RegExp a script can see
  test("leaves the script's RegExp match state alone", () => {
    /(keep)/.exec("xkeepx");
    const result = JSONL.parseChunk('{"a":-2.5e1}\n{"b":1');
    const seen = [RegExp.$1, RegExp.lastMatch, RegExp.input, result.values[0].a, result.done];
    expect(seen).toEqual(["keep", "keep", "xkeepx", -25, false]);
  });

  test("leaves the script's RegExp match state alone when the final record is malformed", () => {
    /(keep)/.exec("xkeepx");
    const result = JSONL.parseChunk('{"a":1}\n{"b":-1 x');
    const seen = [RegExp.$1, RegExp.lastMatch, RegExp.input, result.values.length, result.error.name];
    expect(seen).toEqual(["keep", "keep", "xkeepx", 1, "SyntaxError"]);
  });
});
