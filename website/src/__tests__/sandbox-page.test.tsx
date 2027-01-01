import { describe, expect, test } from "bun:test";
import { readFileSync } from "node:fs";
import path from "node:path";
import { renderToStaticMarkup } from "react-dom/server";
import { Sandbox } from "@/components/sandbox";
import { outputLines } from "@/lib/run-sample";
import { PROGRAMS, TASK } from "@/lib/sandbox";
import { LLM_CALL_TOKENS, TOOL_CALL_FLOWS } from "@/lib/tool-call-comparison";

const WEBSITE = path.join(import.meta.dir, "../..");

describe("the page", () => {
  const engine = {
    version: "0.21.0",
    module: { url: "/engine/GocciaRunner.wasm" },
    bytes: 2_300_000,
  };
  const html = renderToStaticMarkup(<Sandbox engine={engine} />);

  test("has one h1 and skips no heading level", () => {
    const levels = [...html.matchAll(/<h([1-6])\b/g)].map((m) => Number(m[1]));
    expect(levels[0]).toBe(1);
    expect(levels.filter((level) => level === 1)).toHaveLength(1);
    for (const [i, level] of levels.slice(1).entries())
      expect(level).toBeLessThanOrEqual(levels[i] + 1);
  });

  test("keeps the anchors that links on other sites use", () => {
    for (const id of [
      "overview",
      "virtual-filesystem",
      "tool-call-comparison",
      "integration",
      "what-to-add-yourself",
    ])
      expect(html).toContain(`id="${id}"`);
  });

  test("shows what the scripts print before anything is downloaded", () => {
    expect(html).toContain("4 checked, 1 unusual");
  });

  test("offers no run without a module", () => {
    const run = /<button\b(?:(?!<\/button>)[\s\S])*>Run</;
    expect(html).toMatch(run);
    expect(renderToStaticMarkup(<Sandbox engine={null} />)).not.toMatch(run);
  });
});

test("output has the colours of a diff, and red for what stopped a run", () => {
  const tones = (stdout: string, stderr: string, exitCode: number) =>
    outputLines({ stdout, stderr, exitCode }).map(({ tone }) => tone);
  expect(tones("a\n--- /a\n+++ /a\n@@ x @@\n-b\n+c\n", "", 0)).toEqual([
    undefined,
    "dimmed",
    "dimmed",
    "dimmed",
    undefined,
    "passed",
  ]);
  expect(tones("", "timed out\n", 1)).toEqual(["failed"]);
  expect(tones("", "write-back: 1 file\n", 0)).toEqual(["dimmed"]);
});

describe("the guide in the docs", () => {
  const guide = readFileSync(path.join(WEBSITE, "../docs/sandbox.md"), "utf8");

  test("has the script and the programs of the page", () => {
    for (const { text } of TASK.files) expect(guide).toContain(text);
    expect(guide).toContain(TASK.options[0].output.stdout);
    for (const { id, code } of PROGRAMS)
      if (id !== "native") expect(guide).toContain(code);
  });

  test("has every call the page counts, and its result", () => {
    for (const { steps } of Object.values(TOOL_CALL_FLOWS))
      for (const { call, result } of steps) {
        expect(guide).toContain(call);
        expect(guide).toContain(result);
      }
  });

  test("has the counts of the page", () => {
    const sum = (counts: number[]) =>
      counts.reduce((a, b) => a + b, 0).toLocaleString("en-US");
    const { bash, goccia } = LLM_CALL_TOKENS;
    expect(guide).toContain(
      `| Tokens the model reads | ${sum(bash.in)} | ${sum(goccia.in)} |`,
    );
    expect(guide).toContain(
      `| Tokens the model writes | ${sum(bash.out)} | ${sum(goccia.out)} |`,
    );
  });
});

test("the Pascal program calls what the sandbox host has", () => {
  const host = readFileSync(
    path.join(WEBSITE, "../source/engine/Goccia.Sandbox.Host.pas"),
    "utf8",
  );
  const { code } = PROGRAMS.find(({ id }) => id === "native") ?? PROGRAMS[0];
  const names = [...code.matchAll(/\b(?:Host|RunResult)\.(\w+)/g)];
  expect(names.length).toBeGreaterThan(5);
  for (const [, name] of names)
    expect(host).toMatch(new RegExp(`\\b${name}\\b`));
});

test("the counts are those of the calls", () => {
  const { exitCode, stderr } = Bun.spawnSync(
    ["bun", "scripts/compute-llm-call-tokens.ts"],
    { cwd: WEBSITE },
  );
  expect({ exitCode, stderr: stderr.toString() }).toEqual({
    exitCode: 0,
    stderr: "",
  });
});
