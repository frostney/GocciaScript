import { expect, test } from "bun:test";
import { codeProblem, MAX_GOCCIA_CODE_BYTES } from "@/lib/goccia-code-limit";
import { registerWebMcpTools } from "@/lib/webmcp";

type Tool = { name: string; execute: (input: unknown) => Promise<unknown> };

test("the tools are there until the page takes them back", () => {
  const offered: string[][] = [];
  let cleared = 0;
  const unregister = registerWebMcpTools({
    provideContext: ({ tools }) => {
      offered.push(tools.map((tool) => tool.name));
    },
    clearContext: () => {
      cleared += 1;
    },
  });
  expect(offered).toEqual([["goccia.execute", "goccia.test"]]);
  expect(cleared).toBe(0);
  unregister();
  expect(cleared).toBe(1);
});

test("a browser that takes one tool at a time gets a signal to drop it", async () => {
  const tools: Tool[] = [];
  const signals: (AbortSignal | undefined)[] = [];
  const unregister = registerWebMcpTools({
    registerTool: (tool, options) => {
      tools.push(tool);
      signals.push(options?.signal);
    },
  });
  expect(tools.map((tool) => tool.name)).toEqual([
    "goccia.execute",
    "goccia.test",
  ]);
  // Refused before any request is made.
  expect(await tools[0].execute({ code: "" })).toMatchObject({
    ok: false,
    status: null,
  });
  unregister();
  expect(signals.map((signal) => signal?.aborted)).toEqual([true, true]);
});

test("code may be as long as the limit, counted in UTF-8", () => {
  expect(codeProblem("")).toBe("code is required");
  expect(codeProblem("x".repeat(MAX_GOCCIA_CODE_BYTES))).toBeNull();
  expect(codeProblem("é".repeat(MAX_GOCCIA_CODE_BYTES / 2))).toBeNull();
  expect(codeProblem("é".repeat(MAX_GOCCIA_CODE_BYTES / 2 + 1))).toContain(
    "exceeds",
  );
});
