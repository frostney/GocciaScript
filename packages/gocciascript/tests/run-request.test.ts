/** What a run is asked and what its answer becomes, without the engine. */

import { expect, test } from "bun:test";
import { checkedAllowNet, toRequest, toResult } from "../src/run-request";

const nothing = new Uint8Array(0);

test("a cut-off diff loses the files, not the run", () => {
  const result = toResult(
    {
      stdout: new TextEncoder().encode("printed\n"),
      stderr: nothing,
      truncated: false,
      exitCode: 0,
      diff: new TextEncoder().encode('{"changes":[{"kind":"cre'),
      note: null,
    },
    false,
  );
  expect(result).toMatchObject({ exitCode: 1, stdout: "printed\n", files: {} });
  expect(result.stderr).toContain("files could not be read");
});

test("one path cannot be a file and a directory", () => {
  const files = (...paths: string[]) =>
    Object.fromEntries(paths.map((path) => [path, "x"]));
  for (const paths of [["a/b", "a"], ["a", "/work/a/"], ["/work"]])
    expect(() =>
      toRequest("main.ts", { cwd: "/work", files: files(...paths) }),
    ).toThrow("both a file and a directory");
  toRequest("main.ts", {
    cwd: "/work",
    files: files("a", "a.b/c", "d/", "d/e"),
  });
});

test("a name outside ASCII is allowed as a URL has it", () => {
  expect(
    checkedAllowNet([
      "GET bücher.example:8443",
      "*.bücher.example",
      "10.0.0.0/8",
    ]),
  ).toEqual([
    "GET xn--bcher-kva.example:8443",
    "*.xn--bcher-kva.example",
    "10.0.0.0/8",
  ]);
});
