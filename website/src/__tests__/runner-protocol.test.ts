import { describe, expect, test } from "bun:test";
import {
  buildResponseBody,
  buildRunnerArgs,
  normalizeMemory,
  normalizeTiming,
  parseRunnerReport,
} from "@/lib/runner-protocol";
import type { VendorFeatureSet } from "@/lib/vendor-manifest";

const OPTIONS = { asi: true, compatVar: false, compatFunction: false };

const FEATURES: VendorFeatureSet = {
  loader: [
    "--allow-net",
    "--compat-asi",
    "--deny-read",
    "--ignore-config-permissions",
    "--max-instructions",
    "--max-memory",
    "--max-stack",
    "--output",
    "--timeout",
  ],
  testRunner: [
    "--allow-net",
    "--compat-asi",
    "--deny-read",
    "--ignore-config-permissions",
    "--max-instructions",
    "--max-memory",
    "--max-stack",
    "--no-progress",
    "--no-results",
    "--output",
    "--timeout",
  ],
};

const FILES = {
  testFile: "/tmp/x/inline-test.js",
  resultFile: "/tmp/x/r.json",
};

describe("buildRunnerArgs", () => {
  test("execute reads stdin and asks for a JSON report", () => {
    expect(buildRunnerArgs("execute", OPTIONS, FEATURES, FILES)).toEqual({
      args: [
        "--output=json",
        "--compat-asi",
        "--deny-read",
        "--ignore-config-permissions",
        "--timeout=5000",
        "--max-memory=33554432",
        "--max-instructions=50000000",
        "--max-stack=2000",
        "--allow-net=icanhazdadjoke.com",
      ],
    });
  });

  test("test passes the file first and writes the report to resultFile", () => {
    expect(buildRunnerArgs("test", OPTIONS, FEATURES, FILES)).toEqual({
      args: [
        "/tmp/x/inline-test.js",
        "--no-progress",
        "--no-results",
        "--output=/tmp/x/r.json",
        "--compat-asi",
        "--deny-read",
        "--ignore-config-permissions",
        "--timeout=5000",
        "--max-memory=33554432",
        "--max-instructions=50000000",
        "--max-stack=2000",
        "--allow-net=icanhazdadjoke.com",
      ],
      resultFile: "/tmp/x/r.json",
    });
  });

  test("a test runner without --output leaves the report on stdout", () => {
    const features = {
      ...FEATURES,
      testRunner: FEATURES.testRunner.filter((f) => f !== "--output"),
    };
    const { args, resultFile } = buildRunnerArgs(
      "test",
      OPTIONS,
      features,
      FILES,
    );
    expect(resultFile).toBeUndefined();
    expect(args.some((a) => a.startsWith("--output"))).toBe(false);
  });
});

describe("normalizeTiming and normalizeMemory", () => {
  test("derive milliseconds from nanoseconds and drop junk", () => {
    expect(
      normalizeTiming({ exec_ns: 2_500_000, total_ns: 3_000_000, extra: 1 }),
    ).toEqual({
      exec_ns: 2_500_000,
      total_ns: 3_000_000,
      exec_ms: 2.5,
      total_ms: 3,
    });
    expect(normalizeTiming({ total_ms: Number.NaN })).toBeNull();
    expect(normalizeTiming("x")).toBeNull();
  });

  test("keep the four gc numbers and the heap delta", () => {
    expect(
      normalizeMemory({
        gc: { peakLiveBytes: 10, collections: 2, liveBytes: 99 },
        heap: { deltaAllocatedBytes: 5, startFreeBytes: 1 },
      }),
    ).toEqual({
      gc: { peakLiveBytes: 10, collections: 2 },
      heap: { deltaAllocatedBytes: 5 },
    });
    expect(normalizeMemory({ gc: {}, heap: {} })).toBeNull();
  });
});

describe("buildResponseBody", () => {
  test("execute: lifts the report's fields and the first file's result", () => {
    const report = {
      ok: true,
      output: ["hi 2"],
      error: null,
      timing: { total_ns: 1_000_000 },
      files: [{ fileName: "<stdin>", result: 42 }],
    };
    expect(
      buildResponseBody(
        "execute",
        {},
        report,
        JSON.stringify(report),
        "",
        0,
        null,
        false,
      ),
    ).toEqual({
      ok: true,
      value: 42,
      output: "hi 2",
      error: null,
      timing: { total_ns: 1_000_000, total_ms: 1 },
      memory: null,
      exitCode: 0,
      signal: null,
      truncated: false,
      stderr: undefined,
      rawStdout: undefined,
    });
  });

  test("execute: an unparseable report keeps the raw stdout", () => {
    expect(
      buildResponseBody(
        "execute",
        {},
        null,
        '{"ok":tr',
        "",
        null,
        "SIGKILL",
        true,
      ),
    ).toEqual({
      ok: false,
      value: null,
      output: "",
      error: null,
      timing: null,
      memory: null,
      exitCode: null,
      signal: "SIGKILL",
      truncated: true,
      stderr: undefined,
      rawStdout: '{"ok":tr',
    });
  });

  test("test: hides the private file and directory everywhere", () => {
    const paths = {
      privateDirectory: "/tmp/goccia-test-api-abc",
      privateFileName: "/tmp/goccia-test-api-abc/inline-test.js",
      publicFileName: "<inline-test.js>",
    };
    const body = buildResponseBody(
      "test",
      paths,
      {
        ok: false,
        totalTests: 1,
        files: [
          {
            fileName: "/tmp/goccia-test-api-abc/inline-test.js",
            failedTests: ["in /tmp/goccia-test-api-abc/other.js"],
          },
        ],
      },
      "",
      "warning at /tmp/goccia-test-api-abc/inline-test.js:1",
      1,
      null,
      false,
    );
    expect(body.files).toEqual([
      { fileName: "<inline-test.js>", failedTests: ["in <tmp>/other.js"] },
    ]);
    expect(body.stderr).toBe("warning at <inline-test.js>:1");
    expect(body.stdout).toBe("");
    expect(body.exitCode).toBe(1);
  });

  test("test: no report gives the bare failure shape", () => {
    expect(
      buildResponseBody("test", {}, null, "garbage", "boom", 2, null, false),
    ).toEqual({
      ok: false,
      error: null,
      timing: null,
      memory: null,
      exitCode: 2,
      signal: null,
      truncated: false,
      stderr: "boom",
      rawStdout: "garbage",
    });
  });

  test("parseRunnerReport returns null for non-JSON", () => {
    expect(parseRunnerReport('{"a":1}')).toEqual({ a: 1 });
    expect(parseRunnerReport("nope")).toBeNull();
  });
});
