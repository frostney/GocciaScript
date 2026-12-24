"use client";

import { Button } from "@astryxdesign/core/Button";
import { CheckboxInput } from "@astryxdesign/core/CheckboxInput";
import { Heading } from "@astryxdesign/core/Heading";
import { useCallback, useEffect, useId, useRef, useState } from "react";
import { AnchorH1, AnchorH2 } from "@/components/anchor-heading";
import { AnimatedOutput } from "@/components/animated-output";
import { useRunShortcut } from "@/components/command-tabs";
import { ConsolePanel } from "@/components/console-panel";
import {
  HighlightedCode,
  HighlightedGeneric,
  HighlightedJson,
  HighlightedShell,
} from "@/components/highlighted-code";
import { HighlightedTextarea } from "@/components/highlighted-textarea";
import {
  ArrowIcon,
  BotIcon,
  RunIcon,
  ShieldIcon,
  SparkleIcon,
  TerminalIcon,
} from "@/components/icons";
import { formatMemorySegments, type MemoryJson } from "@/lib/format-memory";
import { scriptDurationMs, type TimingJson } from "@/lib/runner-protocol";
import {
  buildLlmRequest,
  LLM_CALL_TOKENS,
  TOOL_CALL_FLOWS,
  TOOL_CALL_TASK,
  type ToolFlow,
  type ToolFlowKey,
} from "@/lib/tool-call-comparison";
import { DEFAULT_EXECUTION_MODE } from "@/lib/vendor-manifest";

/** When ready to surface the SDK integration snippet, flip to true.
 *  Hidden until the runtime is mature enough to expose a stable
 *  embedding API. */
const SHOW_INTEGRATION = false;

/** The code of a `.code-card`. It takes the focus, since a long line scrolls and
 *  someone without a pointer needs the arrow keys to reach its end. */
function CodeCardBody({
  label,
  children,
}: {
  label: string;
  children: React.ReactNode;
}) {
  return (
    <section
      className="code-card-body"
      aria-label={label}
      // biome-ignore lint/a11y/noNoninteractiveTabindex: a panel that scrolls has to be reachable with the keyboard.
      tabIndex={0}
    >
      <pre>{children}</pre>
    </section>
  );
}

function ToolCallComparison() {
  const ref = useRef<HTMLDivElement>(null);
  const [armed, setArmed] = useState(false);
  const [showPayload, setShowPayload] = useState(false);
  const payloadToggleId = useId();

  useEffect(() => {
    const el = ref.current;
    if (!el) return;
    const timer = setTimeout(() => setArmed(true), 60);
    const obs = new IntersectionObserver(
      (entries) => {
        for (const entry of entries) {
          if (entry.isIntersecting) setArmed(true);
        }
      },
      { threshold: 0.18 },
    );
    obs.observe(el);
    return () => {
      clearTimeout(timer);
      obs.disconnect();
    };
  }, []);

  return (
    <>
      <div className="tcc-toggle">
        <CheckboxInput
          id={payloadToggleId}
          className="tcc-toggle-label"
          label="Show Responses API request body"
          value={showPayload}
          onChange={setShowPayload}
          size="sm"
        />
        <span className="tcc-toggle-note">
          Each step expands to the request body for that turn — instructions,
          tool definitions, prior function calls, and function-call outputs.
          Token counts via{" "}
          <a
            href="https://github.com/niieani/gpt-tokenizer"
            target="_blank"
            rel="noopener noreferrer"
          >
            gpt-tokenizer
          </a>{" "}
          on GPT-5-family <code>o200k_base</code> tokenization.
        </span>
      </div>
      <div className="tcc-grid" ref={ref} data-armed={armed}>
        {(Object.entries(TOOL_CALL_FLOWS) as [string, ToolFlow][]).map(
          ([key, flow]) => {
            const isGoccia = key === "goccia";
            const flowKey = key as ToolFlowKey;
            const stepTokens = LLM_CALL_TOKENS[flowKey];
            const totalIn = stepTokens.in.reduce((s, t) => s + t, 0);
            const totalOut = stepTokens.out.reduce((s, t) => s + t, 0);
            return (
              <div
                key={key}
                className={`tcc-flow${isGoccia ? " tcc-flow-goccia" : ""}`}
              >
                <div className="tcc-head">
                  <div>
                    <div className="tcc-label">{flow.label}</div>
                    <Heading level={3} className="tcc-title">
                      {flow.steps.length} tool call
                      {flow.steps.length === 1 ? "" : "s"}{" "}
                      <span className="tcc-tokens-pair">
                        <span className="tcc-tokens-in">↓ {totalIn} in</span>{" "}
                        <span className="tcc-tokens-out">↑ {totalOut} out</span>
                      </span>
                    </Heading>
                  </div>
                </div>
                <ol className="tcc-steps">
                  {flow.steps.map((s, i) => (
                    <li
                      key={i}
                      className="tcc-step"
                      style={{ animationDelay: `${0.18 + i * 0.22}s` }}
                    >
                      <span className="tcc-step-num">{i + 1}</span>
                      <div className="tcc-step-body">
                        <div className="tcc-step-head">
                          <span className="tcc-tool">{s.tool}</span>
                          <span className="tcc-role">{s.role}</span>
                          <span className="tcc-step-tokens">
                            <span className="tcc-tokens-in">
                              ↓ {stepTokens.in[i]}
                            </span>{" "}
                            <span className="tcc-tokens-out">
                              ↑ {stepTokens.out[i]}
                            </span>
                          </span>
                        </div>
                        <pre
                          className="tcc-call"
                          data-payload={showPayload ? "true" : "false"}
                          // A request body is taller than its box and scrolls.
                          {...(showPayload && {
                            role: "group",
                            "aria-label": `Request body ${i + 1}, ${flow.label}`,
                            tabIndex: 0,
                          })}
                        >
                          <code>
                            {showPayload ? (
                              <HighlightedJson
                                code={JSON.stringify(
                                  buildLlmRequest(flowKey, i),
                                  null,
                                  2,
                                )}
                              />
                            ) : isGoccia ? (
                              <HighlightedCode code={s.call} />
                            ) : (
                              <HighlightedShell code={s.call} />
                            )}
                          </code>
                        </pre>
                      </div>
                    </li>
                  ))}
                </ol>
                <ul
                  className="tcc-risks"
                  style={{
                    animationDelay: `${0.25 + flow.steps.length * 0.22}s`,
                  }}
                >
                  {flow.risks.map((r, i) => (
                    <li
                      key={i}
                      className={isGoccia ? "tcc-risk-good" : "tcc-risk-bad"}
                    >
                      <span className="tcc-risk-mark">
                        {isGoccia ? "✓" : "·"}
                      </span>{" "}
                      {r}
                    </li>
                  ))}
                </ul>
              </div>
            );
          },
        )}
      </div>
    </>
  );
}

type SbLine = { kind: "meta" | "out" | "err"; text: string };

const VERCEL_EXAMPLE = `import { generateText, tool } from "ai";
import { openai } from "@ai-sdk/openai";
import { z } from "zod";
import { Goccia } from "@goccia/runtime";

const sandbox = new Goccia({ timeout: 500, memory: 64 << 20 });

await generateText({
  model: openai("gpt-5"),
  prompt: "Summarize the latest transaction batch and find outliers.",
  tools: {
    run_code: tool({
      description: "Execute GocciaScript in a sandbox",
      inputSchema: z.object({ code: z.string(), globals: z.record(z.any()).optional() }),
      execute: ({ code, globals }) => sandbox.execute(code, { globals }),
    }),
  },
});`;

/** Default sandbox script — keep the output to ~3 short lines so the
 *  host-result panel doesn't dominate the page layout. The runner
 *  doesn't accept top-level `return` (source treated as a module),
 *  so we use `console.log` for the visible output. */
const DEFAULT_CODE = `// Untrusted script from an AI agent.
const active = users.filter((u) => u.active);
const names = active
  .map((u) => u.name.toUpperCase())
  .join(", ");
console.log("active count:", active.length);
console.log("names:", names);
console.log("first id:", active[0]?.id);`;

const DEFAULT_GLOBALS = `{
  "users": [{
    "id": 1, "name": "Alice",
    "active": true
  }, {
    "id": 2, "name": "Bob",
    "active": false
  }, {
    "id": 3, "name": "Charlie",
    "active": true
  }]
}`;

const RUNNER_COMMAND = `# run from the directory holding goccia.json and main.js
# once: review and trust the sandbox section
./build/GocciaRunner --trust goccia.json

./build/GocciaRunner main.js --diff=unified`;

const SANDBOX_CONFIG = `{
  "sandbox": {
    "copy": ["project=/", "tools"],
    "copy-rw": ["out"]
  },
  "max-fs-bytes": "32MiB"
}`;

const VFS_SCRIPT = `import fs from "fs";
import { $, runScript } from "goccia";

fs.mkdirSync("/out", { recursive: true });
fs.writeFileSync("/out/summary.txt", "ready\\n");

const audit = runScript("/tools/audit.js", {
  sandbox: true,
  copy: ["/tools/audit.js", "/out=/input"],
  diff: true,
});

console.log(await $\`cat /out/summary.txt\`.text());
console.log(audit.diff);`;

const MIN_PANE_SIZE = 0.65;
const KEYBOARD_RESIZE_STEP = 0.12;

// Reject globals keys that aren't valid identifiers up front — `const "user-id"
// = …` and `const 123 = …` are both syntax errors that would otherwise blow up
// the runner's parser before any of the user's actual script ran. Matching the
// IdentifierStart / IdentifierPart subset we accept (ASCII only — Unicode
// identifier characters are valid JS but a bigger surface for confusables in
// a sandboxed-paste UI).
const IDENTIFIER_RE = /^[A-Za-z_$][A-Za-z0-9_$]*$/;

// Reserved words that pass the identifier regex above but are still illegal
// as `const` binding names. Covers the unconditionally reserved set plus the
// strict-mode-only future-reserved words (we run user code in module scope,
// which is implicitly strict). `await` is in here because GocciaScript
// modules are top-level-async-aware and binding `await` is a SyntaxError in
// module goal symbol. Keep this in sync with the engine's parser if either
// side adds a keyword.
const RESERVED_BINDING_WORDS = new Set([
  "await",
  "break",
  "case",
  "catch",
  "class",
  "const",
  "continue",
  "debugger",
  "default",
  "delete",
  "do",
  "else",
  "enum",
  "export",
  "extends",
  "false",
  "finally",
  "for",
  "function",
  "if",
  "import",
  "in",
  "instanceof",
  "let",
  "new",
  "null",
  "return",
  "super",
  "switch",
  "this",
  "throw",
  "true",
  "try",
  "typeof",
  "var",
  "void",
  "while",
  "with",
  "yield",
  "static",
  "implements",
  "interface",
  "package",
  "private",
  "protected",
  "public",
]);

/** System prompt prepended to every sandbox execution so the full
 *  source (visible in tool-call logs) explains what GocciaScript is. */
const GOCCIA_SYSTEM_PROMPT = `\
// ─── system ───
// This sandbox host runs GocciaScript with modern recommended ECMAScript defaults.
// No eval, no dynamic import, no ambient fs/env, no ambient globals.
// No var, no function declarations, no loose equality (== / !=).
// Only the injected globals below are available to the script.`;

/** Build the script that actually runs: a system prompt header,
 *  `const` declarations for each globals key, and the user's code.
 *  Throws on globals keys that aren't valid JS identifiers. */
function buildScript(userCode: string, parsedGlobals: Record<string, unknown>) {
  const prelude = Object.entries(parsedGlobals)
    .map(([k, v]) => {
      if (!IDENTIFIER_RE.test(k)) {
        throw new Error(
          `globals key "${k}" is not a valid JavaScript identifier`,
        );
      }
      if (RESERVED_BINDING_WORDS.has(k)) {
        throw new Error(
          `globals key "${k}" is a reserved word and can't be a const name`,
        );
      }
      return `const ${k} = ${JSON.stringify(v)};`;
    })
    .join("\n");
  const globalsBlock = prelude
    ? `\n\n// ─── injected globals ───\n${prelude}`
    : "";
  return `${GOCCIA_SYSTEM_PROMPT}${globalsBlock}\n\n// ─── user script ───\n${userCode}`;
}

type SandboxProps = {
  /** The binary and flags `/api/execute` runs the demo with, resolved from the
   *  default vendored engine. Display-only. */
  apiCommand?: string;
};

export function Sandbox({
  apiCommand = "GocciaRunner --compat-asi --timeout=5000",
}: SandboxProps) {
  // The globals are not passed as a flag: `buildScript` inlines them ahead of
  // the user script, which reaches the engine on stdin.
  const runBanner = `${apiCommand} < main.js  # context.json inlined as globals`;
  const [code, setCode] = useState(DEFAULT_CODE);
  const [globalsText, setGlobalsText] = useState(DEFAULT_GLOBALS);
  const [output, setOutput] = useState<SbLine[]>([]);
  const [running, setRunning] = useState(false);
  // Mirrors `running` for the synchronous re-entry guard inside
  // `execute`. The Run button is `disabled` while running, but the
  // ⌘/Ctrl+Enter shortcut on the editors bypasses that — without
  // this ref a fast double-press could fire two overlapping
  // `/api/execute` requests and race the output panel. State alone
  // isn't enough because the closure captures a stale value across
  // renders; a ref reads the latest value synchronously.
  const runningRef = useRef(false);
  // Bumped on each new execution so `<AnimatedOutput>` re-mounts and
  // re-runs its line-stagger reveal cleanly.
  const [runId, setRunId] = useState(0);
  const runShortcut = useRunShortcut();
  const [paneCols, setPaneCols] = useState<[number, number, number]>([
    1.3, 0.9, 1,
  ]);

  const resizePanePair = useCallback(
    (
      handleIndex: 0 | 1,
      mode:
        | { kind: "set"; value: number }
        | { kind: "step"; direction: -1 | 1 }
        | { kind: "edge"; side: "start" | "end" },
    ) => {
      setPaneCols((current) => {
        const next = [...current] as [number, number, number];
        const leftIndex = handleIndex;
        const rightIndex = handleIndex + 1;
        const combined = current[leftIndex] + current[rightIndex];
        let nextLeft = current[leftIndex];

        if (mode.kind === "set") {
          nextLeft = mode.value;
        } else if (mode.kind === "step") {
          nextLeft += mode.direction * KEYBOARD_RESIZE_STEP;
        } else {
          nextLeft =
            mode.side === "start" ? MIN_PANE_SIZE : combined - MIN_PANE_SIZE;
        }

        nextLeft = Math.min(
          Math.max(nextLeft, MIN_PANE_SIZE),
          combined - MIN_PANE_SIZE,
        );
        next[leftIndex] = nextLeft;
        next[rightIndex] = combined - nextLeft;
        return next;
      });
    },
    [],
  );

  const execute = useCallback(async () => {
    // Bail if a previous run is still in flight — see `runningRef`
    // above for why state alone isn't enough here.
    if (runningRef.current) return;
    // Validate globals JSON up-front so a typo there doesn't cost us a
    // round-trip to the runner.
    let parsedGlobals: Record<string, unknown>;
    try {
      const raw = JSON.parse(globalsText);
      if (!raw || typeof raw !== "object" || Array.isArray(raw)) {
        throw new Error("globals must be a JSON object");
      }
      parsedGlobals = raw as Record<string, unknown>;
    } catch (err) {
      setOutput([
        {
          kind: "meta",
          text: runBanner,
        },
        {
          kind: "err",
          text: `SyntaxError: ${err instanceof Error ? err.message : String(err)}`,
        },
        {
          kind: "meta",
          text: "  fix the JSON in `context.json` and re-run.",
        },
      ]);
      return;
    }

    let fullCode: string;
    try {
      fullCode = buildScript(code, parsedGlobals);
    } catch (err) {
      // `buildScript` throws on globals keys that aren't valid JS
      // identifiers. Surface the message inline rather than 500ing the
      // runner with a parse error.
      setOutput([
        {
          kind: "meta",
          text: runBanner,
        },
        {
          kind: "err",
          text: `SyntaxError: ${err instanceof Error ? err.message : String(err)}`,
        },
      ]);
      return;
    }
    const banner: SbLine = {
      kind: "meta",
      text: runBanner,
    };
    // Set the re-entry flag *after* the synchronous validation guards
    // above have committed to actually running — so a validation
    // failure early-returns without leaving the flag stuck on.
    runningRef.current = true;
    setRunning(true);
    setRunId((r) => r + 1);
    setOutput([banner]);

    try {
      const res = await fetch("/api/execute", {
        method: "POST",
        headers: { "content-type": "application/json" },
        // The demo runs the default backend, which `apiCommand` names.
        body: JSON.stringify({
          code: fullCode,
          mode: DEFAULT_EXECUTION_MODE,
          asi: true,
        }),
      });
      if (res.status === 429) {
        const retry = res.headers.get("Retry-After") ?? "60";
        setOutput([
          banner,
          {
            kind: "err",
            text: `Rate limit exceeded — try again in ${retry}s.`,
          },
        ]);
        return;
      }
      // `.json()` on a non-2xx body that isn't valid JSON (gateway HTML
      // page, empty body) would throw and bounce us into the network-error
      // path with a confusing message — fall back to an empty object so
      // the response-status branch below renders the real story.
      const data = (await res.json().catch(() => ({}))) as {
        ok?: boolean;
        output?: string;
        value?: unknown;
        error?: { message: string; line?: number | null } | null;
        timing?: TimingJson | null;
        memory?: MemoryJson | null;
      };

      // Non-2xx responses from `/api/execute` always include a structured
      // `error`-shape payload (see `transportError` in the route), so we
      // surface that message rather than synthesising a fake `exit 0`.
      if (!res.ok) {
        const where = data.error?.line ? ` (line ${data.error.line})` : "";
        setOutput([
          banner,
          {
            kind: "err",
            text: data.error
              ? `${data.error.message}${where}`
              : `Request failed: HTTP ${res.status} ${res.statusText}`,
          },
        ]);
        return;
      }

      const lines: SbLine[] = [banner];
      if (data.error) {
        const where = data.error.line ? ` (line ${data.error.line})` : "";
        lines.push({
          kind: "err",
          text: `${data.error.message}${where}`,
        });
      } else {
        if (data.output) {
          for (const line of data.output.replace(/\n$/, "").split("\n")) {
            lines.push({ kind: "out", text: line });
          }
        }
        if (data.value !== null && data.value !== undefined) {
          // Pretty-print the structured value the host receives — that's
          // the headline output of the demo.
          const pretty = JSON.stringify(data.value, null, 2);
          for (const line of pretty.split("\n")) {
            lines.push({ kind: "out", text: line });
          }
        }
        const runMs = scriptDurationMs(data.timing);
        lines.push({
          kind: "meta",
          text: `— exit 0${
            runMs !== undefined ? ` · ${runMs.toFixed(2)}ms` : ""
          }${formatMemorySegments(data.memory)}`,
        });
      }
      setOutput(lines);
    } catch (err) {
      setOutput([
        banner,
        {
          kind: "err",
          text: `network error: ${err instanceof Error ? err.message : String(err)}`,
        },
      ]);
    } finally {
      setRunning(false);
      runningRef.current = false;
    }
  }, [code, globalsText, runBanner]);

  const startPaneResize = useCallback(
    (handleIndex: 0 | 1) => (event: React.PointerEvent<HTMLElement>) => {
      event.preventDefault();
      const el = event.currentTarget;
      const pointerId = event.pointerId;
      const container = el.closest(".sb-demo-body") as HTMLElement | null;
      if (!container) return;
      const { left, width } = container.getBoundingClientRect();
      const startColumns = paneCols;
      const total = startColumns[0] + startColumns[1] + startColumns[2];

      el.setPointerCapture(pointerId);
      const move = (moveEvent: PointerEvent) => {
        const x = Math.min(Math.max(moveEvent.clientX - left, 0), width);
        if (handleIndex === 0) {
          const combined = startColumns[0] + startColumns[1];
          resizePanePair(handleIndex, {
            kind: "set",
            value: Math.min(
              Math.max((x / width) * total, MIN_PANE_SIZE),
              combined - MIN_PANE_SIZE,
            ),
          });
          return;
        }

        const beforeThird = Math.min(Math.max((x / width) * total, 0), total);
        const combined = startColumns[1] + startColumns[2];
        resizePanePair(handleIndex, {
          kind: "set",
          value: Math.min(
            Math.max(beforeThird - startColumns[0], MIN_PANE_SIZE),
            combined - MIN_PANE_SIZE,
          ),
        });
      };
      const cleanup = () => {
        window.removeEventListener("pointermove", move);
        window.removeEventListener("pointerup", cleanup);
        window.removeEventListener("pointercancel", cleanup);
        el.removeEventListener("lostpointercapture", cleanup);
        if (el.hasPointerCapture(pointerId)) {
          el.releasePointerCapture(pointerId);
        }
      };
      window.addEventListener("pointermove", move);
      window.addEventListener("pointerup", cleanup, { once: true });
      window.addEventListener("pointercancel", cleanup, { once: true });
      el.addEventListener("lostpointercapture", cleanup, { once: true });
    },
    [paneCols, resizePanePair],
  );

  const handlePaneResizeKeyDown = useCallback(
    (handleIndex: 0 | 1) => (event: React.KeyboardEvent<HTMLElement>) => {
      if (
        event.key !== "ArrowLeft" &&
        event.key !== "ArrowRight" &&
        event.key !== "ArrowUp" &&
        event.key !== "ArrowDown" &&
        event.key !== "Home" &&
        event.key !== "End"
      ) {
        return;
      }

      event.preventDefault();
      if (event.key === "Home") {
        resizePanePair(handleIndex, { kind: "edge", side: "start" });
        return;
      }
      if (event.key === "End") {
        resizePanePair(handleIndex, { kind: "edge", side: "end" });
        return;
      }

      resizePanePair(handleIndex, {
        kind: "step",
        direction:
          event.key === "ArrowLeft" || event.key === "ArrowUp" ? -1 : 1,
      });
    },
    [resizePanePair],
  );

  // biome-ignore lint/correctness/useExhaustiveDependencies: run once on mount
  useEffect(() => {
    execute();
  }, []);

  const vercelLineCount = VERCEL_EXAMPLE.split("\n").length;

  return (
    <div className="pt-16 pb-24">
      <div className="container">
        <div className="section-head">
          <div className="section-kicker">Sandbox · AI agents</div>
          <AnchorH1 id="overview" className="sb-title">
            Agent execution,{" "}
            <span className="wave-under">under host control</span>.
          </AnchorH1>
          <p>
            GocciaRunner&apos;s sandbox mode is a reference host built on the
            engine&apos;s capability model. Provide AI-agent scripts with
            explicit data, modules, capabilities, and limits. In filesystem
            workflows, host paths are copied into a virtual filesystem, sandbox
            writes stay in that filesystem, and the host receives structured
            output plus explicit diffs.
          </p>
        </div>

        <div className="sb-diagram">
          <div className="sb-diagram-inner">
            <div className="sb-node">
              <div className="sb-node-icon">
                <BotIcon size={20} />
              </div>
              <Heading level={2}>AI agent</Heading>
              <p>LLM emits GocciaScript via a tool call</p>
            </div>
            <div className="sb-arrow">
              <ArrowIcon size={22} />
            </div>
            <div className="sb-node center">
              <div className="sb-node-icon">
                <ShieldIcon size={20} />
              </div>
              <Heading level={2}>Goccia sandbox</Heading>
              <p>
                copied inputs · command-line modules · capability gates · limits
              </p>
            </div>
            <div className="sb-arrow">
              <ArrowIcon size={22} />
            </div>
            <div className="sb-node">
              <div className="sb-node-icon">
                <SparkleIcon size={20} />
              </div>
              <Heading level={2}>Structured result</Heading>
              <p>JSON</p>
            </div>
          </div>
          <div className="sb-caplist">
            <span className="sb-cap on">
              <span className="sb-cap-dot" />
              copied inputs
            </span>
            <span className="sb-cap on">
              <span className="sb-cap-dot" />
              sandbox-only fs
            </span>
            <span className="sb-cap on">
              <span className="sb-cap-dot" />
              nested runScript
            </span>
            <span className="sb-cap on">
              <span className="sb-cap-dot" />
              explicit diffs
            </span>
          </div>
        </div>

        <div className="mt-12">
          <div className="section-head">
            <div className="section-kicker">Virtual filesystem runner</div>
            <AnchorH2 id="virtual-filesystem">
              Copied files, not host mounts.
            </AnchorH2>
            <p>
              GocciaRunner&apos;s sandbox mode runs the entry inside an isolated
              virtual filesystem. <code>--copy</code> and the{" "}
              <code>sandbox</code> section of <code>goccia.json</code> copy
              files in before execution; they are snapshots, not live mounts,
              and only <code>--copy-rw</code> inputs are written back after a
              successful run. Source can import <code>&quot;fs&quot;</code> for
              sandbox filesystem operations and <code>&quot;goccia&quot;</code>{" "}
              for shell commands or nested execution.
            </p>
          </div>

          <div className="grid grid-cols-[repeat(auto-fit,minmax(280px,1fr))] gap-6">
            <div className="code-card">
              <div className="code-card-head">
                <TerminalIcon size={14} />
                <span>run sandbox</span>
              </div>
              <CodeCardBody label="run sandbox">
                <code>
                  <HighlightedShell code={RUNNER_COMMAND} />
                </code>
              </CodeCardBody>
            </div>

            <div className="code-card">
              <div className="code-card-head">
                <TerminalIcon size={14} />
                <span>goccia.json</span>
              </div>
              <CodeCardBody label="goccia.json">
                <code>
                  <HighlightedJson code={SANDBOX_CONFIG} />
                </code>
              </CodeCardBody>
            </div>

            <div className="code-card">
              <div className="code-card-head">
                <TerminalIcon size={14} />
                <span>main.js</span>
              </div>
              <CodeCardBody label="main.js">
                <code>
                  <HighlightedCode code={VFS_SCRIPT} />
                </code>
              </CodeCardBody>
            </div>
          </div>
        </div>

        <div className="mt-12">
          <div className="section-head">
            <div className="section-kicker">Tool-call comparison</div>
            <AnchorH2 id="tool-call-comparison">
              One sandboxed call vs five.
            </AnchorH2>
            <p>
              The same agent task —{" "}
              <em className="italic">&ldquo;{TOOL_CALL_TASK}&rdquo;</em> —
              solved with a typical tool stack and again with a single
              GocciaScript call. This comparison assumes each tool call depends
              on data discovered or produced by the previous step, so the calls
              cannot be parallelized without changing the task shape.
            </p>
          </div>
          <ToolCallComparison />
        </div>

        <div className="sb-demo mt-12">
          <div className="sb-demo-head">
            <div>
              <Heading level={2}>Sandbox preview</Heading>
              <p className="m-0 text-ink-2 text-[0.88rem]">
                Edit the script or globals and hit <strong>Run</strong> — the
                code runs in the same sandboxed runtime used by the server
                preview and returns a structured host result.
              </p>
            </div>
            <div className="flex gap-2">
              <Button
                className="pg-run"
                onClick={execute}
                isDisabled={running}
                label={running ? "Running" : "Run"}
                icon={<RunIcon size={14} />}
                tooltip={`Run · ${runShortcut.long}`}
                variant="primary"
                size="sm"
                endContent={
                  <span className="pg-run-kbd" aria-hidden="true">
                    {runShortcut.short}
                  </span>
                }
              />
            </div>
          </div>

          <div
            className="sb-demo-body sb-demo-body-3col"
            style={
              {
                "--sb-col-1": `${paneCols[0]}fr`,
                "--sb-col-2": `${paneCols[1]}fr`,
                "--sb-col-3": `${paneCols[2]}fr`,
              } as React.CSSProperties
            }
          >
            <div className="sb-field">
              <div className="sb-field-label">
                sandboxed script{" "}
                <span className="text-ink-3 font-normal">· script.js</span>
              </div>
              <HighlightedTextarea
                className="sb-textarea-hl"
                value={code}
                onChange={setCode}
                label="Sandboxed script, script.js"
                language="goccia"
                lineNumbers
                onSubmit={execute}
              />
            </div>
            {/* biome-ignore lint/a11y/useSemanticElements: this is an interactive splitter; button keeps pointer dragging reliable while ARIA exposes separator semantics. */}
            <button
              type="button"
              className="sb-resizer"
              role="separator"
              tabIndex={0}
              aria-orientation="vertical"
              aria-label="Resize script and globals panes"
              aria-valuemin={Math.round(
                (MIN_PANE_SIZE / (paneCols[0] + paneCols[1])) * 100,
              )}
              aria-valuemax={Math.round(
                ((paneCols[0] + paneCols[1] - MIN_PANE_SIZE) /
                  (paneCols[0] + paneCols[1])) *
                  100,
              )}
              aria-valuenow={Math.round(
                (paneCols[0] / (paneCols[0] + paneCols[1])) * 100,
              )}
              onPointerDown={startPaneResize(0)}
              onKeyDown={handlePaneResizeKeyDown(0)}
            />
            <div className="sb-field">
              <div className="sb-field-label">
                globals{" "}
                <span className="text-ink-3 font-normal">· context.json</span>
              </div>
              <HighlightedTextarea
                className="sb-textarea-hl"
                value={globalsText}
                onChange={setGlobalsText}
                label="Globals, context.json"
                language="json"
                lineNumbers
                onSubmit={execute}
              />
            </div>
            {/* biome-ignore lint/a11y/useSemanticElements: this is an interactive splitter; button keeps pointer dragging reliable while ARIA exposes separator semantics. */}
            <button
              type="button"
              className="sb-resizer"
              role="separator"
              tabIndex={0}
              aria-orientation="vertical"
              aria-label="Resize globals and result panes"
              aria-valuemin={Math.round(
                (MIN_PANE_SIZE / (paneCols[1] + paneCols[2])) * 100,
              )}
              aria-valuemax={Math.round(
                ((paneCols[1] + paneCols[2] - MIN_PANE_SIZE) /
                  (paneCols[1] + paneCols[2])) *
                  100,
              )}
              aria-valuenow={Math.round(
                (paneCols[1] / (paneCols[1] + paneCols[2])) * 100,
              )}
              onPointerDown={startPaneResize(1)}
              onKeyDown={handlePaneResizeKeyDown(1)}
            />
            <div className="sb-field">
              <div className="sb-field-label">host result</div>
              <ConsolePanel
                label="Host result"
                className="flex-1 rounded-t-none"
              >
                <AnimatedOutput
                  runKey={runId}
                  lines={output.map((l) => ({
                    kind:
                      l.kind === "meta"
                        ? "meta"
                        : l.kind === "err"
                          ? "err"
                          : "out",
                    text: l.text,
                  }))}
                />
              </ConsolePanel>
            </div>
          </div>
        </div>

        {/* Integration is hidden until the embedding API stabilises and the
            `@goccia/runtime` package is published. The snippet stays so
            unhiding is a one-flag flip. */}
        {SHOW_INTEGRATION && (
          <div className="mt-12">
            <div className="section-head">
              <div className="section-kicker">Integration</div>
              <AnchorH2 id="integration">
                Drop it into your agent stack.
              </AnchorH2>
              <p>
                GocciaScript is a Vercel AI SDK tool away — register it once and
                let your agent run code in a sandbox you control.
              </p>
            </div>

            <div className="code-card">
              <div className="code-card-head">
                <TerminalIcon size={14} />
                <span>agent.ts · Vercel AI SDK</span>
                <span className="ml-auto text-[0.7rem] text-ink-3">
                  {vercelLineCount} lines
                </span>
              </div>
              <pre className="code-card-body">
                <code>
                  <HighlightedGeneric code={VERCEL_EXAMPLE} language="ts" />
                </code>
              </pre>
            </div>
          </div>
        )}
      </div>
    </div>
  );
}
