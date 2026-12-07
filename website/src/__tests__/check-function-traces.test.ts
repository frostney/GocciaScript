import { describe, expect, test } from "bun:test";
import { traceViolations } from "../../scripts/check-function-traces";

const MB = 1000 * 1000;

describe("traceViolations", () => {
  test("a route that carries only its code and vendored engines passes", () => {
    expect(
      traceViolations([
        {
          route: "/api/execute",
          files: [
            { path: ".next/server/app/api/execute/route.js", bytes: 1 * MB },
            { path: "vendor/0.20.0/GocciaRunner", bytes: 17 * MB },
          ],
        },
      ]),
    ).toEqual([]);
  });

  test("a trace that reaches public/ or the Next.js config is a whole-project trace", () => {
    const problems = traceViolations([
      {
        route: "/api/execute",
        files: [
          { path: "public/engines/nightly/x/GocciaRunner.wasm", bytes: 1 },
          { path: "next.config.mjs", bytes: 1 },
        ],
      },
    ]);
    expect(problems).toHaveLength(1);
    expect(problems[0]).toContain("/api/execute");
    expect(problems[0]).toContain("whole project was traced");
  });

  test("a website/-prefixed config path counts too", () => {
    expect(
      traceViolations([
        {
          route: "/api/test",
          files: [{ path: "website/next.config.mjs", bytes: 1 }],
        },
      ]),
    ).toHaveLength(1);
  });

  test("a route over the budget fails, whatever it traced", () => {
    const problems = traceViolations(
      [{ route: "/api/test", files: [{ path: "vendor/a", bytes: 201 * MB }] }],
      200 * MB,
    );
    expect(problems).toHaveLength(1);
    expect(problems[0]).toContain("201.0 MB");
  });
});
