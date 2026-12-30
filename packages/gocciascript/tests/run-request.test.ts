/** What a run is asked and what its answer becomes, without the engine. */

import { expect, test } from "bun:test";
import { checkedAllowNet, toRequest, toResult } from "../src/run-request";
import { toBytes } from "../src/value-copy";

const nothing = new Uint8Array(0);

test("a diff that cannot be read loses the files, not the run", () => {
  for (const diff of [
    '{"changes":[{"kind":"cre',
    "{}",
    '{"changes":[{"kind":"create","path":"/a","contents":"!!"}]}',
  ]) {
    const result = toResult(
      {
        stdout: new TextEncoder().encode("printed\n"),
        stderr: nothing,
        truncated: false,
        exitCode: 0,
        diff: new TextEncoder().encode(diff),
        note: null,
        value: null,
        refusal: null,
      },
      false,
    );
    expect(result).toMatchObject({
      exitCode: 1,
      stdout: "printed\n",
      files: {},
    });
    expect(result.stderr).toContain("files could not be read");
  }
});

test("one path cannot be a file and a directory", () => {
  const files = (...paths: string[]) =>
    Object.fromEntries(
      paths.map((path) => [path, path.endsWith("/") ? "" : "x"]),
    );
  for (const paths of [["a/b", "a"], ["a", "/work/a/"], ["/work"]])
    expect(() =>
      toRequest("main.ts", { cwd: "/work", files: files(...paths) }),
    ).toThrow("both a file and a directory");
  toRequest("main.ts", {
    cwd: "/work",
    files: files("a", "a.b/c", "d/", "d/e"),
  });
});

test("a directory's path cannot have contents", () => {
  for (const path of ["/", "dir/", "", "."])
    expect(() => toRequest("main.ts", { files: { [path]: "x" } })).toThrow(
      "is a directory",
    );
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
  // nothing around the name is dropped, which would allow another host
  expect(checkedAllowNet(["évil@example.com", "a.ü?b.com"])).toEqual([
    "xn--vil-9la@example.com",
    "a.xn--tda?b.com",
  ]);
});

test("a value of a run that was stopped, or that cannot be read, is undefined", () => {
  const output = {
    stdout: nothing,
    stderr: nothing,
    truncated: false,
    exitCode: 0,
    diff: null,
    note: null,
    value: toBytes("s1:x"),
    refusal: null,
  };
  expect(toResult(output, false).value).toBe("x");
  expect(toResult(output, true).value).toBeUndefined();
  for (const value of [null, nothing, toBytes("s9:x")])
    expect(toResult({ ...output, value }, false).value).toBeUndefined();
});
