"use client";

import { Button } from "@astryxdesign/core/Button";
import { CheckboxInput } from "@astryxdesign/core/CheckboxInput";
import { IconButton } from "@astryxdesign/core/IconButton";
import { RadioList, RadioListItem } from "@astryxdesign/core/RadioList";
import { VisuallyHidden } from "@astryxdesign/core/VisuallyHidden";
import { useSearchParams } from "next/navigation";
import { useCallback, useEffect, useId, useRef, useState } from "react";
import { captureClientEvent } from "@/components/analytics";
import { AnimatedOutput } from "@/components/animated-output";
import { useRunShortcut } from "@/components/command-tabs";
import { ConsolePanel } from "@/components/console-panel";
import { EditorHint } from "@/components/editor-hint";
import { HighlightedCode } from "@/components/highlighted-code";
import {
  CopyIcon,
  FilePlusIcon,
  FileTestIcon,
  GithubIcon,
  RunIcon,
  SidebarIcon,
  SparkleIcon,
  TerminalIcon,
} from "@/components/icons";
import {
  BrowserEngine,
  type BrowserRunOutcome,
  browserRunFailureOutcome,
  browserRunOutcome,
  createWasmRunnerWorker,
  fetchDeployedBrowserEngine,
  runWithRedeployRetry,
} from "@/lib/browser-engine";
import {
  buildAutocompleteTokens,
  EXAMPLES,
  type OutputLine,
} from "@/lib/examples";
import { formatError } from "@/lib/format-error";
import {
  formatBytes,
  formatMemorySegments,
  type MemoryJson,
} from "@/lib/format-memory";
import { GITHUB_REPO_URL } from "@/lib/github";
import { codeProblem } from "@/lib/goccia-code-limit";
import type { GocciaToolPayload } from "@/lib/goccia-tool-schema";
import {
  browserCanRunModules,
  type EngineChoice,
  fallsBackToServer,
  loadEngineChoice,
  runsInBrowser,
  saveEngineChoice,
  WASM_EXNREF_MIN_BROWSERS,
} from "@/lib/playground-engine";
import { loadCode, saveCode } from "@/lib/playground-storage";
import { runtimeTelemetryProperties } from "@/lib/run-telemetry";
import {
  runnerBinaryKind,
  scriptDurationMs,
  type TimingJson,
} from "@/lib/runner-protocol";
import {
  decodeShare,
  effectiveMode,
  encodeShare,
  isModeSelectable,
  type PlaygroundModeSupport,
} from "@/lib/share";
import { useTabLeaves } from "@/lib/use-tab-leaves";
import {
  type BrowserEngineEntry,
  DEFAULT_EXECUTION_MODE,
  type ExecutionMode,
} from "@/lib/vendor-manifest";

type Backend = ExecutionMode;
type Runner = "execute" | "test";

const MIN_PLAYGROUND_PANE_SIZE = 0.65;
const PLAYGROUND_RESIZE_STEP = 0.12;

function pickExampleId(requested: string | null): string {
  if (requested && EXAMPLES.some((e) => e.id === requested)) return requested;
  return EXAMPLES[0].id;
}

/** Normalize a release tag (`0.6.1` or `v0.6.1`) to the displayed form `v0.6.1`.
 *  `nightly` and any non-semver tag pass through unchanged. */
function displayVersion(tag: string): string {
  if (tag === "nightly") return tag;
  return tag.startsWith("v") ? tag : `v${tag}`;
}

/** Strip the leading `v` so semver tags compare equal regardless of whether
 *  the source used the prefix. `"nightly"` and other non-semver tags pass
 *  through unchanged. */
function canonicalVersion(tag: string): string {
  return tag.startsWith("v") ? tag.slice(1) : tag;
}

/** Find the manifest tag that matches `wanted` ignoring `v`-prefix differences.
 *  Used when restoring a share-link selection: old links encoded `v0.7.0`,
 *  but the manifest now stores the raw form. */
function matchVendoredVersion(
  versions: string[],
  wanted: string,
): string | null {
  const target = canonicalVersion(wanted);
  for (const v of versions) {
    if (canonicalVersion(v) === target) return v;
  }
  return null;
}

type SourceTestCase = {
  name: string;
  suite: string | null;
  status: "only" | "skip" | "todo" | null;
  assertions: number;
};
type SourceTestStatus = SourceTestCase["status"];

function blankOutRange(source: string, start: number, end: number) {
  let result = "";
  for (let i = start; i < end; i++) {
    result += source[i] === "\n" ? "\n" : " ";
  }
  return result;
}

function stripCommentsAndStringLiterals(source: string): string {
  let stripped = "";
  let i = 0;

  while (i < source.length) {
    const char = source[i];
    const next = source[i + 1];

    if (char === "/" && next === "/") {
      const start = i;
      i += 2;
      while (i < source.length && source[i] !== "\n") i++;
      stripped += blankOutRange(source, start, i);
      continue;
    }

    if (char === "/" && next === "*") {
      const start = i;
      i += 2;
      while (
        i < source.length &&
        !(source[i] === "*" && source[i + 1] === "/")
      ) {
        i++;
      }
      i = Math.min(i + 2, source.length);
      stripped += blankOutRange(source, start, i);
      continue;
    }

    if (char === '"' || char === "'" || char === "`") {
      const quote = char;
      const start = i;
      i++;
      while (i < source.length) {
        if (source[i] === "\\") {
          i += 2;
          continue;
        }
        if (source[i] === quote) {
          i++;
          break;
        }
        i++;
      }
      stripped += blankOutRange(source, start, i);
      continue;
    }

    stripped += char;
    i++;
  }

  return stripped;
}

function readStringLiteral(
  source: string,
  cursor: number,
): { value: string; end: number } | null {
  while (/\s/.test(source[cursor] ?? "")) cursor++;
  const quote = source[cursor];
  if (quote !== '"' && quote !== "'" && quote !== "`") return null;

  let value = "";
  cursor++;
  while (cursor < source.length) {
    const char = source[cursor];
    if (char === "\\") {
      value += source.slice(cursor, cursor + 2);
      cursor += 2;
      continue;
    }
    if (char === quote) return { value, end: cursor + 1 };
    value += char;
    cursor++;
  }

  return null;
}

function findCallEnd(source: string, openParen: number): number {
  let depth = 0;
  for (let i = openParen; i < source.length; i++) {
    const char = source[i];
    if (char === "(") depth++;
    if (char === ")") {
      depth--;
      if (depth === 0) return i;
    }
  }
  return source.length - 1;
}

function skipPredicateChains(source: string, cursor: number): number {
  while (true) {
    while (/\s/.test(source[cursor] ?? "")) cursor++;
    const match = source.slice(cursor).match(/^\.(?:runIf|skipIf|each)\s*\(/);
    if (!match) return cursor;
    cursor += match[0].length - 1;
    cursor = findCallEnd(source, cursor) + 1;
    while (/\s/.test(source[cursor] ?? "")) cursor++;
    if (source[cursor] === "(") cursor++;
  }
}

function countExpectCalls(source: string): number {
  return (
    stripCommentsAndStringLiterals(source).match(/\bexpect\s*\(/g)?.length ?? 0
  );
}

function findBlockEnd(source: string, bodyStart: number): number {
  let depth = 0;
  for (let i = bodyStart; i < source.length; i++) {
    const char = source[i];
    if (char === "{") depth++;
    if (char === "}") {
      depth--;
      if (depth === 0) return i;
    }
  }
  return source.length;
}

function findExpressionEnd(source: string, bodyStart: number): number {
  let parenDepth = 0;
  let bracketDepth = 0;
  let braceDepth = 0;
  for (let i = bodyStart; i < source.length; i++) {
    const char = source[i];
    if (char === "(") parenDepth++;
    if (char === ")") {
      if (parenDepth === 0 && bracketDepth === 0 && braceDepth === 0) {
        return Math.max(bodyStart, i - 1);
      }
      parenDepth--;
    }
    if (char === "[") bracketDepth++;
    if (char === "]") bracketDepth--;
    if (char === "{") braceDepth++;
    if (char === "}") {
      if (braceDepth === 0 && parenDepth === 0 && bracketDepth === 0) {
        return Math.max(bodyStart, i - 1);
      }
      braceDepth--;
    }
    if (
      (char === "," || char === ";") &&
      parenDepth === 0 &&
      bracketDepth === 0 &&
      braceDepth === 0
    ) {
      return Math.max(bodyStart, i - 1);
    }
  }
  return source.length - 1;
}

function findCallbackBody(
  source: string,
  cursor: number,
): { start: number; end: number } | null {
  let parenDepth = 1;
  while (cursor < source.length) {
    const char = source[cursor];
    const next = source[cursor + 1];
    if (char === "{") {
      return { start: cursor, end: findBlockEnd(source, cursor) };
    }
    if (char === "=" && next === ">") {
      cursor += 2;
      while (/\s/.test(source[cursor] ?? "")) cursor++;
      if (source[cursor] === "{") {
        return { start: cursor, end: findBlockEnd(source, cursor) };
      }
      return { start: cursor, end: findExpressionEnd(source, cursor) };
    }
    if (char === "(") parenDepth++;
    if (char === ")") {
      parenDepth--;
      if (parenDepth === 0) return null;
    }
    if (char === ";") return null;
    cursor++;
  }
  return null;
}

function extractSourceTests(source: string): SourceTestCase[] {
  const structureSource = stripCommentsAndStringLiterals(source);
  const tests: SourceTestCase[] = [];
  const suites: {
    name: string;
    bodyStart: number;
    bodyEnd: number;
    status: SourceTestStatus;
  }[] = [];
  const suiteStart =
    /\bdescribe(?:\.(?:runIf|skipIf|each)\s*\([^)]*\)|\.(?:only|skip|todo))*\s*\(/g;
  let suiteMatch = suiteStart.exec(structureSource);

  while (suiteMatch) {
    const titleStart = skipPredicateChains(
      structureSource,
      suiteStart.lastIndex,
    );
    const suiteName = readStringLiteral(source, titleStart);
    const status =
      (suiteMatch[0].match(/\.(only|skip|todo)\s*\(/)?.[1] as
        | "only"
        | "skip"
        | "todo"
        | undefined) ?? null;
    const body = findCallbackBody(structureSource, titleStart);
    if (suiteName && body) {
      suites.push({
        name: suiteName.value,
        bodyStart: body.start,
        bodyEnd: body.end,
        status,
      });
    }
    suiteMatch = suiteStart.exec(structureSource);
  }

  const testStart =
    /\b(?:test|it)(?:\.(?:runIf|skipIf|each)\s*\([^)]*\)|\.(?:only|skip|todo))*\s*\(/g;
  let match = testStart.exec(structureSource);
  const findSuite = (start: number, end: number) =>
    suites
      .filter(
        (candidate) => start > candidate.bodyStart && end < candidate.bodyEnd,
      )
      .sort((a, b) => b.bodyStart - a.bodyStart || a.bodyEnd - b.bodyEnd)[0] ??
    null;

  while (match) {
    const titleStart = skipPredicateChains(
      structureSource,
      testStart.lastIndex,
    );
    const testName = readStringLiteral(source, titleStart);
    const status =
      (match[0].match(/\.(only|skip|todo)\s*\(/)?.[1] as
        | "only"
        | "skip"
        | "todo"
        | undefined) ?? null;
    const body = findCallbackBody(structureSource, titleStart);
    if (!testName) {
      match = testStart.exec(structureSource);
      continue;
    }

    if (!body) {
      if (status === "skip" || status === "todo") {
        const suite = findSuite(match.index, match.index);
        tests.push({
          name: testName.value,
          suite: suite?.name ?? null,
          status: status ?? suite?.status ?? null,
          assertions: 0,
        });
      }
      match = testStart.exec(structureSource);
      continue;
    }

    const suite = findSuite(body.start, body.end);
    tests.push({
      name: testName.value,
      suite: suite?.name ?? null,
      status: status ?? suite?.status ?? null,
      assertions: countExpectCalls(source.slice(body.start, body.end + 1)),
    });
    testStart.lastIndex = body.end + 1;
    match = testStart.exec(structureSource);
  }

  return tests;
}

function testStatusKey(test: Pick<SourceTestCase, "name" | "suite">) {
  return `${test.suite ?? ""}\u0000${test.name}`;
}

function failedTestNames(data: {
  files?: unknown[];
  results?: unknown[];
  failedTests?: unknown[];
}) {
  const names = new Set<string>();
  const rows = Array.isArray(data.files)
    ? data.files
    : Array.isArray(data.results)
      ? data.results
      : [];
  const addFailedTest = (failed: unknown) => {
    if (typeof failed !== "string") return;
    const quoted = failed.match(/Test "([^"]+)"(?: in suite "([^"]+)")?/);
    names.add(
      quoted
        ? testStatusKey({ name: quoted[1], suite: quoted[2] ?? null })
        : failed,
    );
  };
  if (Array.isArray(data.failedTests)) {
    for (const failed of data.failedTests) addFailedTest(failed);
  }
  for (const row of rows) {
    if (!row || typeof row !== "object") continue;
    const failedTests = (row as { failedTests?: unknown }).failedTests;
    if (!Array.isArray(failedTests)) continue;
    for (const failed of failedTests) addFailedTest(failed);
  }
  return names;
}

type PlaygroundProps = {
  /** Engine release tags vendored at build time, sourced from
   *  `vendor/manifest.json`. Order matches what the dropdown should
   *  display: newest stable picks first, `nightly` last. */
  versions?: string[];
  /** Tag the API picks when the request omits `version` — used to
   *  initialize the dropdown when no share-link or saved selection
   *  is present. */
  defaultVersion?: string;
  /** Per-runner-kind ASI flag the API sends for each version tag: `--asi` /
   *  `--compat-asi`, or `null` when the binary advertises neither (ASI omitted).
   *  Display-only — the server resolves it the same way, so the banner matches
   *  the real invocation. */
  asiFlags?: Record<
    string,
    { loader: string | null; testRunner: string | null }
  >;
  /** Per-version binary names from the manifest (`GocciaScriptLoader` through
   *  0.13, `GocciaRunner` from 0.14.0), so the banner names the binary the API
   *  spawns. Display-only. */
  runnerNames?: Record<string, { loader: string; testRunner: string }>;
  /** Per-runner-kind `--mode` support for each version tag, probed from the
   *  binaries' help text. The execution-mode toggle is shown only when the
   *  selected version's runner advertises `--mode`; the server makes the same
   *  check before it sends the flag. Only releases up to 0.14 advertise it; an
   *  unknown tag (a locally built engine) does not. */
  modeSupport?: PlaygroundModeSupport;
  /** Versions whose WebAssembly modules were vendored, by tag: their module
   *  URLs and advertised flags. These run in this browser by default instead
   *  of on the server (`src/lib/playground-engine.ts`). */
  browserEngines?: Record<string, BrowserEngineEntry>;
};

/** The file name at the end of a module URL, for the banner. */
function moduleFileName(url: string): string {
  return url.split("/").pop() || url;
}

export function Playground({
  versions: vendoredVersions = [],
  defaultVersion,
  asiFlags,
  runnerNames,
  modeSupport,
  browserEngines,
}: PlaygroundProps) {
  const params = useSearchParams();

  // Stable per-render IDs so `<label htmlFor>` / `aria-labelledby` reliably
  // associate the visible label with each control for screen readers.
  const backendId = useId();
  const asiId = useId();
  const compatVarId = useId();
  const compatFunctionId = useId();
  const versionId = useId();
  const browserRunId = useId();
  const editorId = useId();
  const editorHintId = useId();
  const tabLeaves = useTabLeaves();

  // The dropdown shows whatever `vendor/manifest.json` advertised, in the
  // server's order. Fall back to a single `nightly` entry when the manifest
  // is empty (local dev with no `prebuild`); the API's dev fallback chain
  // resolves it to `../build/<binary>`.
  const versions: string[] =
    vendoredVersions.length > 0 ? vendoredVersions : ["nightly"];

  const [exId, setExId] = useState(() =>
    pickExampleId(params?.get("example") ?? null),
  );
  const example = EXAMPLES.find((e) => e.id === exId) ?? EXAMPLES[0];

  const [code, setCode] = useState(example.code);
  const [output, setOutput] = useState<OutputLine[]>([]);
  const [running, setRunning] = useState(false);
  const [backend, setBackend] = useState<Backend>(DEFAULT_EXECUTION_MODE);
  const [version, setVersion] = useState<string>(
    () => defaultVersion ?? versions[0],
  );
  const [asi, setAsi] = useState(true);
  const [compatVar, setCompatVar] = useState(false);
  const [compatFunction, setCompatFunction] = useState(false);
  const [runner, setRunner] = useState<Runner>(example.runner ?? "execute");
  // Where runs go (src/lib/playground-engine.ts): the browser by default for
  // a version with modules, unless the visitor chose the server with the
  // checkbox, which this browser remembers. The playground renders only on
  // the client (it reads the search params), so storage can seed the state.
  const [engineChoice, setEngineChoice] = useState<EngineChoice | null>(
    loadEngineChoice,
  );
  const [browserSupported] = useState(browserCanRunModules);
  // Versions whose module did not load on a default run; they run on the
  // server for the rest of the page's life.
  const [unavailableEngines, setUnavailableEngines] = useState<
    Record<string, true>
  >({});
  // Engines read again from /api/versions after a redeploy replaced the
  // modules this page was built with.
  const [redeployedEngines, setRedeployedEngines] = useState<
    Record<string, BrowserEngineEntry>
  >({});
  const browserEngineEntry =
    redeployedEngines[version] ?? browserEngines?.[version];
  const binaryKind = runnerBinaryKind(runner);
  // The module this runner would load in the browser, and about how much
  // the first run downloads (brotli-11 transfer size, falling back to gzip).
  const offeredModule = browserEngineEntry
    ? {
        url: browserEngineEntry.modules[binaryKind],
        downloadBytes:
          browserEngineEntry.modules.brotliBytes?.[binaryKind] ??
          browserEngineEntry.modules.gzipBytes?.[binaryKind],
      }
    : null;
  const runInBrowser = runsInBrowser({
    offered: offeredModule !== null,
    supported: browserSupported,
    choice: engineChoice,
    unavailable: unavailableEngines[version] === true,
  });
  const browserModule = runInBrowser ? offeredModule : null;
  const chooseEngine = useCallback((inBrowser: boolean) => {
    const choice: EngineChoice = inBrowser ? "browser" : "server";
    setEngineChoice(choice);
    saveEngineChoice(choice);
  }, []);
  const useBrowserEngine = browserModule !== null;
  const browserEngineRef = useRef<BrowserEngine | null>(null);
  const modeSelectable = isModeSelectable(modeSupport, version, runner);
  const [examplesOpen, setExamplesOpen] = useState(true);
  const [hoveredExampleId, setHoveredExampleId] = useState<string | null>(null);
  const [paneCols, setPaneCols] = useState<[number, number]>([1, 1]);
  const [shareTick, setShareTick] = useState(0);

  // Ghost-text autocomplete: track caret + derive a single suggested
  // completion that's painted faded into the highlight overlay at the
  // caret position. Tab accepts.
  const [caret, setCaret] = useState(0);
  const [ghostDismissed, setGhostDismissed] = useState(false);
  const taRef = useRef<HTMLTextAreaElement>(null);
  const hlRef = useRef<HTMLPreElement>(null);
  const gutterRef = useRef<HTMLPreElement>(null);
  const runningRef = useRef(false);
  const hydratedRef = useRef(false);
  const runShortcut = useRunShortcut();
  // Skip the example-restore effect's first fire so it doesn't clobber the
  // share/saved code that the mount effect just set.
  const initialMountRef = useRef(true);

  /** Suggest a single completion for the word the caret is currently inside. */
  function ghostFor(value: string, pos: number): string {
    const before = value.slice(0, pos);
    const after = value.slice(pos);
    // Only show ghost when the next character isn't part of an identifier —
    // otherwise we'd be inserting in the middle of a word.
    if (after && /^[A-Za-z0-9_$.]/.test(after)) return "";
    const match = before.match(/([A-Za-z_$][\w$.]*)$/);
    if (!match) return "";
    const prefix = match[1];
    if (prefix.length < 2) return "";
    const token = buildAutocompleteTokens({
      runner,
      compatVar,
      compatFunction,
    }).find(
      (t) => t.toLowerCase().startsWith(prefix.toLowerCase()) && t !== prefix,
    );
    if (!token) return "";
    return token.slice(prefix.length);
  }
  const ghost = ghostFor(code, caret);
  const visibleGhost = ghostDismissed ? "" : ghost;

  // On mount: prefer ?share=, then localStorage, then the example's default.
  // biome-ignore lint/correctness/useExhaustiveDependencies: mount-only sync
  useEffect(() => {
    const shareParam = params?.get("share");
    if (shareParam) {
      const payload = decodeShare(shareParam);
      if (payload?.code) {
        setCode(payload.code);
        if (typeof payload.asi === "boolean") setAsi(payload.asi);
        const sharedRunner =
          payload.runner === "execute" || payload.runner === "test"
            ? payload.runner
            : runner;
        setRunner(sharedRunner);
        if (typeof payload.compatVar === "boolean") {
          setCompatVar(payload.compatVar);
        }
        if (typeof payload.compatFunction === "boolean") {
          setCompatFunction(payload.compatFunction);
        }
        const sharedVersion =
          (payload.version
            ? matchVendoredVersion(versions, payload.version)
            : null) ?? version;
        setVersion(sharedVersion);
        // Restore the mode only where the shared version's binary takes
        // `--mode`; otherwise the link's mode is not one it can run.
        const sharedMode = effectiveMode(
          payload.mode,
          isModeSelectable(modeSupport, sharedVersion, sharedRunner),
        );
        if (sharedMode) setBackend(sharedMode);
        hydratedRef.current = true;
        return;
      }
    }
    const saved = loadCode(exId);
    setCode(saved ?? example.code);
    hydratedRef.current = true;
  }, []);

  // Switch examples: clear output, no auto-run, restore saved code if present.
  // Skip the first run on mount — the share/saved load above has already
  // populated `code`, and re-running this would overwrite it with the
  // current example's default.
  useEffect(() => {
    if (initialMountRef.current) {
      initialMountRef.current = false;
      return;
    }
    const saved = loadCode(exId);
    setCode(saved ?? example.code);
    setGhostDismissed(false);
    if (exId !== "blank") {
      setRunner(example.runner ?? "execute");
    }
    setOutput([]);
  }, [exId, example.code, example.runner]);

  // Persist edits per example.
  useEffect(() => {
    if (!hydratedRef.current) return;
    saveCode(exId, code);
  }, [exId, code]);

  // The browser engine's worker goes with the page.
  useEffect(
    () => () => {
      browserEngineRef.current?.dispose();
      browserEngineRef.current = null;
    },
    [],
  );

  const run = useCallback(async () => {
    if (runningRef.current) return;
    runningRef.current = true;
    setRunning(true);
    // Match what the server sends: the ASI flag depends on the engine version
    // AND the runner kind (loader vs test runner), and is omitted when the
    // binary advertises neither name. An unknown tag (e.g. a locally built
    // `nightly`) defaults to the modern name; `null` means ASI is omitted.
    const resolvedAsi = asiFlags?.[version]?.[binaryKind];
    const asiFlag = resolvedAsi === undefined ? "--compat-asi" : resolvedAsi;
    const flagText = [
      asi && asiFlag ? asiFlag : "",
      compatVar ? "--compat-var" : "",
      compatFunction ? "--compat-function" : "",
    ]
      .filter(Boolean)
      .join(" ");
    // An unknown tag is a locally built engine, named as the current binaries.
    // A browser run names the module it loads and says where it ran.
    const serverBinary =
      runnerNames?.[version]?.[binaryKind] ??
      (runner === "test" ? "GocciaTestRunner" : "GocciaRunner");
    const binary = browserModule
      ? moduleFileName(browserModule.url)
      : serverBinary;
    // A binary without `--mode` gets no mode flag, so the banner names none.
    const modeText = modeSelectable ? ` --mode=${backend}` : "";
    const bannerFor = (name: string, inBrowser: boolean) =>
      `${name}${modeText}${flagText ? ` ${flagText}` : ""} ${version}${
        inBrowser ? " · WebAssembly in this browser" : ""
      }`;
    let runnerBanner = bannerFor(binary, browserModule !== null);
    // Lines shown above the run's own output: the banner, and why a default
    // browser run went to the server instead.
    let headLines: OutputLine[] = [{ kind: "meta", text: runnerBanner }];
    setOutput(headLines);

    try {
      const problem = codeProblem(code);
      if (problem) {
        setOutput([
          { kind: "meta", text: runnerBanner },
          { kind: "err", text: problem },
        ]);
        return;
      }
      const payload: GocciaToolPayload = {
        code,
        mode: effectiveMode(backend, modeSelectable) ?? DEFAULT_EXECUTION_MODE,
        asi,
        compatVar,
        compatFunction,
        version,
      };

      // Two error shapes are possible:
      //   • Transport errors (rate limit, bad body, oversize, spawn failed)
      //     short-circuit with `error: { message, code }` and no other fields.
      //   • Successful runner invocations attach the runner's own structured
      //     error (different schema) inside the same `error` slot.
      // Disambiguate by checking for runner-only fields.
      type ResponseBody = {
        ok?: boolean;
        output?: string;
        value?: unknown;
        error?: {
          type?: string;
          name?: string;
          message: string;
          line?: number | null;
          column?: number | null;
          fileName?: string | null;
          code?: string;
        } | null;
        timing?: TimingJson | null;
        memory?: MemoryJson | null;
        exitCode?: number | null;
        truncated?: boolean;
        stderr?: string;
        rawStdout?: string;
        totalTests?: number;
        passed?: number;
        failed?: number;
        skipped?: number;
        assertions?: number;
        stdout?: string;
        files?: unknown[];
        results?: unknown[];
      };
      let data: ResponseBody | null = null;
      let cached = false;
      if (browserModule && browserEngineEntry) {
        // The same arguments and response body as the API route, from the
        // version's WebAssembly module in a worker (src/lib/wasm-runner.ts).
        if (!browserEngineRef.current) {
          browserEngineRef.current = new BrowserEngine(createWasmRunnerWorker);
        }
        // The first run of a version downloads and compiles its module; the
        // line goes once the module runs.
        setOutput([
          { kind: "meta", text: runnerBanner },
          {
            kind: "meta",
            text: `loading ${binary}${
              browserModule.downloadBytes
                ? ` (about ${formatBytes(browserModule.downloadBytes)})`
                : ""
            }…`,
          },
        ]);
        const startedAt = performance.now();
        const telemetry = (
          outcome: BrowserRunOutcome,
          extra: Record<string, unknown> = {},
        ) =>
          captureClientEvent(`browser_${runner}_completed`, {
            outcome,
            elapsedMs: Math.round(performance.now() - startedAt),
            // Whether the run went to the browser by default or because the
            // visitor chose it.
            choice: engineChoice === null ? "default" : "explicit",
            ...extra,
            ...runtimeTelemetryProperties(
              payload,
              payload.asi,
              payload.compatVar,
              payload.compatFunction,
              version,
              new TextEncoder().encode(payload.code).length,
            ),
          });
        try {
          data = (await runWithRedeployRetry(
            browserEngineRef.current,
            {
              url: browserModule.url,
              icuDataUrl: browserEngineEntry.modules.icuData,
            },
            {
              kind: runner,
              code: payload.code,
              options: {
                mode: payload.mode,
                asi: payload.asi,
                compatVar: payload.compatVar,
                compatFunction: payload.compatFunction,
              },
              features: browserEngineEntry.features,
            },
            {
              onStarted: () =>
                setOutput([{ kind: "meta", text: runnerBanner }]),
              currentModuleUrl: async () => {
                const deployed = await fetchDeployedBrowserEngine(version);
                if (!deployed) return null;
                setRedeployedEngines((engines) => ({
                  ...engines,
                  [version]: deployed,
                }));
                return {
                  url: deployed.modules[binaryKind],
                  icuDataUrl: deployed.modules.icuData,
                };
              },
            },
          )) as ResponseBody;
          telemetry(browserRunOutcome(data as Record<string, unknown>));
        } catch (err) {
          const fallBack = fallsBackToServer(err, engineChoice);
          // A run the page stopped (it went away) has no outcome to report.
          const outcome = browserRunFailureOutcome(err);
          if (outcome) {
            telemetry(outcome, fallBack ? { fallback: "server" } : {});
          }
          if (!fallBack) {
            setOutput([
              { kind: "meta", text: runnerBanner },
              {
                kind: "err",
                text: `browser engine error: ${(err as Error).message}`,
              },
              // A visitor who chose the browser keeps it; say how to leave.
              ...(outcome === "loadFailed"
                ? [
                    {
                      kind: "meta" as const,
                      text: "untick Run in browser to run on the server",
                    },
                  ]
                : []),
            ]);
            return;
          }
          // The browser was only the default: this version runs on the server
          // from now on, starting with this run.
          setUnavailableEngines((engines) => ({ ...engines, [version]: true }));
          runnerBanner = bannerFor(serverBinary, false);
          headLines = [
            { kind: "meta", text: runnerBanner },
            {
              kind: "meta",
              text: `the browser engine did not start (${
                (err as Error).message
              }); running on the server`,
            },
          ];
          setOutput(headLines);
        }
      }
      if (data === null) {
        const res = await fetch(
          runner === "test" ? "/api/test" : "/api/execute",
          {
            method: "POST",
            headers: { "content-type": "application/json" },
            body: JSON.stringify(payload),
          },
        );
        // Server tags repeat-input responses with `X-Cache: HIT` so we can
        // surface "(cached)" in the exit line. Anything else (MISS, missing,
        // unexpected value) is treated as a fresh run.
        cached = res.headers.get("X-Cache") === "HIT";
        if (res.status === 429) {
          const retry = res.headers.get("Retry-After") ?? "60";
          setOutput([
            ...headLines,
            {
              kind: "err",
              text: `Rate limit exceeded — try again in ${retry}s.`,
            },
          ]);
          return;
        }
        data = (await res.json()) as ResponseBody;
      }
      const lines: OutputLine[] = [...headLines];
      if (data.output) {
        for (const line of data.output.replace(/\n$/, "").split("\n")) {
          lines.push({ kind: "log", text: line });
        }
      }
      if (runner === "test" && data.stdout) {
        for (const line of data.stdout.replace(/\n$/, "").split("\n")) {
          lines.push({ kind: line.includes("❌") ? "err" : "log", text: line });
        }
      }
      if (data.error) {
        for (const line of formatError(data.error, code)) {
          lines.push(line);
        }
      }
      if (data.value !== null && data.value !== undefined) {
        lines.push({
          kind: "result",
          text: JSON.stringify(data.value),
        });
      }
      if (runner === "test" && typeof data.totalTests === "number") {
        const failures = failedTestNames(data);
        const sourceTests = extractSourceTests(code);
        const statusKeyCounts = new Map<string, number>();
        const hasOnly = sourceTests.some(
          (sourceTest) => sourceTest.status === "only",
        );
        for (const sourceTest of sourceTests) {
          const key = testStatusKey(sourceTest);
          statusKeyCounts.set(key, (statusKeyCounts.get(key) ?? 0) + 1);
        }
        for (const sourceTest of sourceTests) {
          const key = testStatusKey(sourceTest);
          if ((statusKeyCounts.get(key) ?? 0) > 1) continue;
          const failed = failures.has(key);
          const focusedOut = hasOnly && sourceTest.status !== "only";
          const statusText =
            sourceTest.status === "skip"
              ? "SKIP"
              : sourceTest.status === "todo"
                ? "TODO"
                : focusedOut
                  ? "SKIP"
                  : failed
                    ? "FAIL"
                    : "PASS";
          lines.push({
            kind: failed && !focusedOut ? "err" : "log",
            text: `${statusText} ${
              sourceTest.suite ? `${sourceTest.suite} > ` : ""
            }${sourceTest.name}${
              sourceTest.status === "only" ? " [only]" : ""
            } (${sourceTest.assertions} assertions)`,
          });
        }
        lines.push({
          kind: data.ok === false || data.failed ? "err" : "log",
          text: `${data.passed ?? 0}/${data.totalTests} tests passed${
            data.skipped ? ` · ${data.skipped} skipped` : ""
          } · ${data.assertions ?? 0} assertions`,
        });
      }
      if (data.truncated) {
        lines.push({
          kind: "meta",
          text: "⚠ output truncated (limit reached)",
        });
      }
      if (data.stderr) {
        lines.push({ kind: "err", text: data.stderr.trimEnd() });
      }
      if (data.rawStdout) {
        lines.push({ kind: "err", text: data.rawStdout.trimEnd() });
      }
      const runMs = scriptDurationMs(data.timing);
      const tail = `— exit ${data.exitCode ?? "?"}${
        runMs !== undefined ? ` · ${runMs.toFixed(2)}ms` : ""
      }${formatMemorySegments(data.memory)}${cached ? " · (cached)" : ""}`;
      lines.push({ kind: "meta", text: tail });
      setOutput(lines);
    } catch (err) {
      setOutput([
        ...headLines,
        { kind: "err", text: `network error: ${(err as Error).message}` },
      ]);
    } finally {
      setRunning(false);
      runningRef.current = false;
    }
  }, [
    code,
    backend,
    version,
    runner,
    asi,
    compatVar,
    compatFunction,
    asiFlags,
    runnerNames,
    modeSelectable,
    binaryKind,
    browserModule,
    browserEngineEntry,
    engineChoice,
  ]);

  const buildShareLink = useCallback(() => {
    const url = new URL(window.location.href);
    url.search = "";
    url.searchParams.set(
      "share",
      encodeShare({
        code,
        mode: effectiveMode(backend, modeSelectable),
        runner,
        asi,
        compatVar,
        compatFunction,
        version,
      }),
    );
    return url.toString();
  }, [
    code,
    backend,
    modeSelectable,
    runner,
    asi,
    compatVar,
    compatFunction,
    version,
  ]);

  const share = useCallback(async () => {
    const link = buildShareLink();
    let ok = false;
    try {
      if (navigator.clipboard?.writeText) {
        await navigator.clipboard.writeText(link);
        ok = true;
      }
    } catch {}
    if (ok) setShareTick((t) => t + 1);
  }, [buildShareLink]);

  const reportIssue = useCallback(() => {
    const link = buildShareLink();
    const onOff = (b: boolean) => (b ? "on" : "off");
    const body = [
      `[Open in playground](${link})`,
      "",
      "| Setting | Value |",
      "|---|---|",
      `| Backend | ${
        modeSelectable ? `\`${backend}\`` : "engine default (no `--mode`)"
      } |`,
      `| Runner | \`${runner}\` |`,
      `| Version | \`${version}\` |`,
      `| Engine | ${useBrowserEngine ? "WebAssembly in the browser" : "server"} |`,
      `| ASI | ${onOff(asi)} |`,
      `| Compat \`var\` | ${onOff(compatVar)} |`,
      `| Compat \`function\` | ${onOff(compatFunction)} |`,
      "",
      "---",
      "",
      "### What did you expect to happen?",
      "",
      "<!-- Describe the expected behavior -->",
      "",
      "### What actually happened?",
      "",
      "<!-- Describe the actual behavior, paste any error output -->",
      "",
    ].join("\n");
    const issueUrl = new URL(`${GITHUB_REPO_URL}/issues/new`);
    issueUrl.searchParams.set("title", "Playground report: ");
    issueUrl.searchParams.set("body", body);
    window.open(issueUrl.toString(), "_blank", "noopener,noreferrer");
  }, [
    buildShareLink,
    backend,
    modeSelectable,
    runner,
    version,
    asi,
    compatVar,
    compatFunction,
    useBrowserEngine,
  ]);

  useEffect(() => {
    if (shareTick === 0) return;
    const id = setTimeout(() => setShareTick(0), 1500);
    return () => clearTimeout(id);
  }, [shareTick]);

  // Mirror the textarea's scroll onto the highlight overlay AND the line-
  // number gutter. Without the gutter sync, the line numbers stay frozen
  // at line 1 while the user scrolls the source, so the visible gutter
  // labels no longer match the code beside them and clicks "look like"
  // they hit the wrong line. The gutter needs `overflow: hidden` for
  // `scrollTop` to take effect — see `.pg-gutter` in `globals.css`.
  const syncScroll = () => {
    if (taRef.current && hlRef.current) {
      hlRef.current.scrollTop = taRef.current.scrollTop;
      hlRef.current.scrollLeft = taRef.current.scrollLeft;
    }
    if (taRef.current && gutterRef.current) {
      gutterRef.current.scrollTop = taRef.current.scrollTop;
    }
  };

  const lineCount = code.split("\n").length;
  const editorFilename =
    exId === "blank" && runner === "test"
      ? "blank-test.js"
      : `${example.id}.${example.ext ?? "js"}`;
  const gutter = Array.from({ length: lineCount }, (_, i) =>
    String(i + 1),
  ).join("\n");
  const paneTotal = paneCols[0] + paneCols[1];
  const minPanePercent = Math.round(
    (MIN_PLAYGROUND_PANE_SIZE / paneTotal) * 100,
  );

  const acceptGhost = () => {
    if (!visibleGhost) return false;
    const next = code.slice(0, caret) + visibleGhost + code.slice(caret);
    setCode(next);
    setGhostDismissed(false);
    const newCaret = caret + visibleGhost.length;
    setCaret(newCaret);
    requestAnimationFrame(() => {
      if (taRef.current) {
        taRef.current.selectionStart = taRef.current.selectionEnd = newCaret;
        taRef.current.focus();
      }
    });
    return true;
  };

  const selectExample = (id: string) => {
    setExId(id);
    setHoveredExampleId(null);
  };

  const createBlank = () => {
    const blankExample = EXAMPLES.find((e) => e.id === "blank");
    const blankCode = blankExample?.code ?? "";
    saveCode("blank", blankCode);
    setExId("blank");
    setCode(blankCode);
    setGhostDismissed(false);
    setRunner("execute");
    setOutput([]);
    setExamplesOpen(false);
    requestAnimationFrame(() => taRef.current?.focus());
  };

  const createBlankTest = () => {
    const testCode = `describe("new test", () => {
  test("works", () => {
    expect(1 + 1).toBe(2);
  });
});
`;
    saveCode("blank", testCode);
    setExId("blank");
    setCode(testCode);
    setGhostDismissed(false);
    setRunner("test");
    setOutput([]);
    setExamplesOpen(false);
    requestAnimationFrame(() => taRef.current?.focus());
  };

  const resizePanePair = useCallback(
    (
      mode:
        | { kind: "set"; value: number }
        | { kind: "step"; direction: -1 | 1 }
        | { kind: "edge"; side: "start" | "end" },
    ) => {
      setPaneCols((current) => {
        const combined = current[0] + current[1];
        let nextLeft = current[0];

        if (mode.kind === "set") {
          nextLeft = mode.value;
        } else if (mode.kind === "step") {
          nextLeft += mode.direction * PLAYGROUND_RESIZE_STEP;
        } else {
          nextLeft =
            mode.side === "start"
              ? MIN_PLAYGROUND_PANE_SIZE
              : combined - MIN_PLAYGROUND_PANE_SIZE;
        }

        nextLeft = Math.min(
          Math.max(nextLeft, MIN_PLAYGROUND_PANE_SIZE),
          combined - MIN_PLAYGROUND_PANE_SIZE,
        );
        return [nextLeft, combined - nextLeft];
      });
    },
    [],
  );

  const startPaneResize = useCallback(
    (event: React.PointerEvent<HTMLElement>) => {
      event.preventDefault();
      const el = event.currentTarget;
      const pointerId = event.pointerId;
      const container = el.closest(".pg-panes") as HTMLElement | null;
      if (!container) return;
      const { left, width } = container.getBoundingClientRect();
      const startColumns = paneCols;
      const total = startColumns[0] + startColumns[1];

      el.setPointerCapture(pointerId);
      const move = (moveEvent: PointerEvent) => {
        const x = Math.min(Math.max(moveEvent.clientX - left, 0), width);
        resizePanePair({
          kind: "set",
          value: Math.min(
            Math.max((x / width) * total, MIN_PLAYGROUND_PANE_SIZE),
            total - MIN_PLAYGROUND_PANE_SIZE,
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
    (event: React.KeyboardEvent<HTMLElement>) => {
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
        resizePanePair({ kind: "edge", side: "start" });
        return;
      }
      if (event.key === "End") {
        resizePanePair({ kind: "edge", side: "end" });
        return;
      }

      resizePanePair({
        kind: "step",
        direction:
          event.key === "ArrowLeft" || event.key === "ArrowUp" ? -1 : 1,
      });
    },
    [resizePanePair],
  );

  return (
    <div className="pg-shell pg-full">
      <VisuallyHidden as="h1">Playground</VisuallyHidden>
      <div className="pg-toolbar">
        <div className="pg-toolbar-icons">
          <IconButton
            className="pg-icon-button"
            data-active={examplesOpen}
            label={examplesOpen ? "Hide examples" : "Show examples"}
            icon={<SidebarIcon size={16} />}
            variant="ghost"
            size="sm"
            aria-expanded={examplesOpen}
            onClick={() => setExamplesOpen((open) => !open)}
          />
          <IconButton
            className="pg-icon-button"
            label="Create blank code"
            icon={<FilePlusIcon size={16} />}
            variant="ghost"
            size="sm"
            tooltip="Create blank code"
            onClick={createBlank}
          />
          <IconButton
            className="pg-icon-button"
            label="Create blank test file"
            icon={<FileTestIcon size={16} />}
            variant="ghost"
            size="sm"
            tooltip="Create blank test file"
            onClick={createBlankTest}
          />
        </div>

        {/* Only versions whose runner advertises `--mode` can switch backend;
            for the rest the toggle is hidden and no mode flag is sent. */}
        {modeSelectable ? (
          <RadioList
            id={backendId}
            label="Execution mode"
            isLabelHidden
            value={backend}
            onChange={(value: string) => setBackend(value as Backend)}
            orientation="horizontal"
            size="sm"
          >
            <RadioListItem value="interpreted" label="Interpreter" />
            <RadioListItem value="bytecode" label="Bytecode" />
          </RadioList>
        ) : null}

        <fieldset className="pg-flags">
          <legend className="pg-toolbar-label">Flags</legend>
          <CheckboxInput
            className="pg-flag-toggle"
            id={asiId}
            label="ASI"
            value={asi}
            onChange={setAsi}
            size="sm"
          />
          <CheckboxInput
            className="pg-flag-toggle"
            id={compatVarId}
            label="var"
            value={compatVar}
            onChange={setCompatVar}
            size="sm"
          />
          <CheckboxInput
            className="pg-flag-toggle"
            id={compatFunctionId}
            label="function"
            value={compatFunction}
            onChange={setCompatFunction}
            size="sm"
          />
        </fieldset>

        {/* The dropdown enumerates whatever `vendor/manifest.json` advertised
            at build time. The selection rides along to `/api/execute` and
            `/api/test` so the server dispatches to the matching binary; the
            display label adds a `v` prefix for semver tags only. */}
        <label className="pg-toolbar-label ml-3" htmlFor={versionId}>
          Version
        </label>
        <select
          id={versionId}
          className="pg-select min-w-[110px]"
          value={version}
          onChange={(e) => setVersion(e.target.value)}
        >
          {versions.map((v, i) => (
            <option key={v} value={v}>
              {v === "nightly"
                ? "nightly"
                : i === 0
                  ? `${displayVersion(v)} · latest`
                  : displayVersion(v)}
            </option>
          ))}
        </select>

        {/* Only versions whose release published WebAssembly modules can run
            in the browser, and there they do by default (ADR 0247); the
            visitor's choice here is remembered. A browser without WebAssembly
            exnref exceptions or workers runs on the server and sees why. */}
        {offeredModule ? (
          browserSupported ? (
            <CheckboxInput
              className="pg-flag-toggle ml-3"
              id={browserRunId}
              label="Run in browser"
              // Say what opting in costs: the first run downloads the module.
              description={
                offeredModule?.downloadBytes
                  ? `Downloads about ${formatBytes(offeredModule.downloadBytes)} once`
                  : "Downloads the engine once"
              }
              value={runInBrowser}
              onChange={chooseEngine}
              size="sm"
            />
          ) : (
            <span className="ml-3 text-xs text-muted-foreground">
              Runs on server (browser engine requires {WASM_EXNREF_MIN_BROWSERS}
              )
            </span>
          )
        ) : null}

        <div className="ml-auto flex flex-wrap items-center justify-end gap-2">
          <Button
            className="pg-share"
            onClick={reportIssue}
            label="Report issue"
            icon={<GithubIcon size={14} />}
            tooltip="Open a GitHub issue with a link to this playground"
            variant="secondary"
            size="sm"
          />
          <Button
            className="pg-share"
            onClick={share}
            label={shareTick > 0 ? "Link copied" : "Share"}
            icon={<CopyIcon size={14} />}
            tooltip="Copy a sharable URL of the current code"
            variant="secondary"
            size="sm"
          >
            {shareTick > 0 ? (
              <span key={shareTick} className="copied-flash">
                link copied
              </span>
            ) : (
              <span>Share</span>
            )}
          </Button>
          <Button
            className="pg-run"
            isDisabled={running}
            onClick={run}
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
          >
            <span>{running ? "Running…" : "Run"}</span>
          </Button>
        </div>
      </div>

      <div className="pg-workspace" data-examples-open={examplesOpen}>
        <aside
          className="pg-examples"
          aria-label="Playground examples"
          aria-hidden={!examplesOpen}
          inert={examplesOpen ? undefined : true}
        >
          <div className="pg-examples-head">
            <span>Examples</span>
          </div>
          <div className="pg-example-list">
            {EXAMPLES.filter((e) => e.id !== "blank").map((e) => (
              <Button
                key={e.id}
                className="pg-example-button"
                data-active={e.id === exId}
                tabIndex={examplesOpen ? 0 : -1}
                label={e.label}
                onClick={() => selectExample(e.id)}
                onFocus={() => setHoveredExampleId(e.id)}
                onMouseEnter={() => setHoveredExampleId(e.id)}
                onBlur={() => setHoveredExampleId(null)}
                onMouseLeave={() => setHoveredExampleId(null)}
              >
                <span>{e.label}</span>
                <small>{e.desc}</small>
              </Button>
            ))}
          </div>
          {(() => {
            const hoveredExample = EXAMPLES.find(
              (e) => e.id === hoveredExampleId && e.id !== "blank",
            );
            if (!hoveredExample) return null;
            return (
              <div className="pg-example-minimap" aria-hidden="true">
                <div className="pg-example-minimap-head">
                  {hoveredExample.id}.{hoveredExample.ext ?? "js"}
                </div>
                <pre>
                  <code>
                    <HighlightedCode
                      code={hoveredExample.code
                        .split("\n")
                        .slice(0, 26)
                        .join("\n")}
                    />
                  </code>
                </pre>
              </div>
            );
          })()}
        </aside>

        <div
          className="pg-panes pg-panes-full"
          style={
            {
              "--pg-col-1": `${paneCols[0]}fr`,
              "--pg-col-2": `${paneCols[1]}fr`,
            } as React.CSSProperties
          }
        >
          <div className="pg-pane">
            <div className="pg-pane-head">
              <TerminalIcon size={14} /> {editorFilename}
              <span className="ml-auto text-[0.7rem]">{lineCount} lines</span>
            </div>
            <p className="pg-example-desc">{example.desc}</p>
            <div className="pg-editor">
              <pre className="pg-gutter" ref={gutterRef} aria-hidden="true">
                {gutter}
              </pre>
              <div className="pg-editor-body">
                <pre className="pg-hl" ref={hlRef} aria-hidden="true">
                  <code>
                    <HighlightedCode code={code.slice(0, caret)} />
                    {visibleGhost && (
                      <span className="pg-ghost">{visibleGhost}</span>
                    )}
                    <HighlightedCode code={`${code.slice(caret)}\n`} />
                  </code>
                </pre>
                <textarea
                  ref={taRef}
                  id={editorId}
                  aria-label={`GocciaScript editor — ${example.label}`}
                  aria-describedby={editorHintId}
                  spellCheck={false}
                  value={code}
                  onChange={(e) => {
                    setCode(e.target.value);
                    setGhostDismissed(false);
                    setCaret(e.target.selectionStart);
                  }}
                  onSelect={(e) => {
                    setGhostDismissed(false);
                    setCaret(e.currentTarget.selectionStart);
                  }}
                  onScroll={syncScroll}
                  onKeyDown={(e) => {
                    if (tabLeaves(e)) return;
                    const target = e.currentTarget;
                    const s = target.selectionStart;
                    const en = target.selectionEnd;
                    const value = target.value;

                    // Tab accepts the ghost when one is showing.
                    if (e.key === "Tab" && visibleGhost) {
                      e.preventDefault();
                      acceptGhost();
                      return;
                    }
                    // Tab without ghost = indent two spaces.
                    if (e.key === "Tab") {
                      e.preventDefault();
                      const next = `${value.slice(0, s)}  ${value.slice(en)}`;
                      setCode(next);
                      setGhostDismissed(false);
                      requestAnimationFrame(() => {
                        target.selectionStart = target.selectionEnd = s + 2;
                        setCaret(s + 2);
                      });
                      return;
                    }
                    if (e.key === "Escape" && visibleGhost) {
                      setGhostDismissed(true);
                    }
                    if (e.key === "Enter" && (e.metaKey || e.ctrlKey)) {
                      e.preventDefault();
                      run();
                      return;
                    }

                    // ── Auto-indent on Enter ────────────────────────────
                    // Mirrors the leading whitespace of the current line, with
                    // an extra two spaces after an opener (`{`, `[`, `(`).
                    // When the caret sits between a matching opener/closer
                    // (`{|}`, `[|]`, `(|)`), splits into three lines and
                    // places the caret on the indented middle line.
                    if (
                      e.key === "Enter" &&
                      !e.shiftKey &&
                      !e.altKey &&
                      !e.metaKey &&
                      !e.ctrlKey
                    ) {
                      const lineStart = value.lastIndexOf("\n", s - 1) + 1;
                      const indentMatch = value
                        .slice(lineStart, s)
                        .match(/^[ \t]*/);
                      const indent = indentMatch ? indentMatch[0] : "";
                      const prevCh = s > 0 ? value[s - 1] : "";
                      const nextCh = value[s] ?? "";
                      const OPEN_TO_CLOSE: Record<string, string> = {
                        "{": "}",
                        "[": "]",
                        "(": ")",
                      };
                      const opensBlock = prevCh in OPEN_TO_CLOSE;
                      const splitsPair =
                        opensBlock && OPEN_TO_CLOSE[prevCh] === nextCh;
                      const extra = opensBlock ? "  " : "";
                      e.preventDefault();
                      if (splitsPair) {
                        const insert = `\n${indent}${extra}\n${indent}`;
                        const next =
                          value.slice(0, s) + insert + value.slice(en);
                        setCode(next);
                        setGhostDismissed(false);
                        const caretPos = s + 1 + indent.length + extra.length;
                        requestAnimationFrame(() => {
                          target.selectionStart = target.selectionEnd =
                            caretPos;
                          setCaret(caretPos);
                        });
                        return;
                      }
                      const insert = `\n${indent}${extra}`;
                      const next = value.slice(0, s) + insert + value.slice(en);
                      setCode(next);
                      setGhostDismissed(false);
                      const caretPos = s + insert.length;
                      requestAnimationFrame(() => {
                        target.selectionStart = target.selectionEnd = caretPos;
                        setCaret(caretPos);
                      });
                      return;
                    }

                    // ── Smart bracket / quote handling ──────────────────
                    // Skip when modifier keys are held — let normal browser
                    // shortcuts (Cmd+A, Ctrl+C, etc.) through untouched.
                    if (e.metaKey || e.ctrlKey || e.altKey) return;
                    const PAIRS: Record<string, string> = {
                      "(": ")",
                      "[": "]",
                      "{": "}",
                      '"': '"',
                      "'": "'",
                      "`": "`",
                    };
                    const CLOSERS = new Set([")", "]", "}", '"', "'", "`"]);
                    // 1. Auto-close: typing an opener inserts the matching
                    //    closer and leaves the caret between them. With a
                    //    selection, wrap it.
                    if (PAIRS[e.key]) {
                      e.preventDefault();
                      const open = e.key;
                      const close = PAIRS[open];
                      // For symmetric quotes, don't auto-close if we're
                      // already next to one (typing `"` after `"foo` should
                      // just close the string).
                      if (open === close) {
                        if (value[s] === open && s === en) {
                          target.selectionStart = target.selectionEnd = s + 1;
                          setGhostDismissed(false);
                          setCaret(s + 1);
                          return;
                        }
                      }
                      const selected = value.slice(s, en);
                      const next = `${value.slice(0, s)}${open}${selected}${close}${value.slice(en)}`;
                      setCode(next);
                      setGhostDismissed(false);
                      requestAnimationFrame(() => {
                        const newPos = s + 1 + selected.length;
                        target.selectionStart = s + 1;
                        target.selectionEnd = newPos;
                        setCaret(newPos);
                      });
                      return;
                    }
                    // 2. Close-over: typing a closer when the next character
                    //    is already that closer just steps over it.
                    if (CLOSERS.has(e.key) && s === en && value[s] === e.key) {
                      e.preventDefault();
                      setGhostDismissed(false);
                      target.selectionStart = target.selectionEnd = s + 1;
                      setCaret(s + 1);
                      return;
                    }
                    // 3. Backspace over an empty pair removes both halves:
                    //    `(|)` + Backspace → `|`.
                    if (e.key === "Backspace" && s === en && s > 0) {
                      const prev = value[s - 1];
                      const nextCh = value[s];
                      if (PAIRS[prev] && PAIRS[prev] === nextCh) {
                        e.preventDefault();
                        const next = value.slice(0, s - 1) + value.slice(s + 1);
                        setCode(next);
                        setGhostDismissed(false);
                        requestAnimationFrame(() => {
                          target.selectionStart = target.selectionEnd = s - 1;
                          setCaret(s - 1);
                        });
                        return;
                      }
                    }
                  }}
                />
                <EditorHint id={editorHintId} />
              </div>
            </div>
          </div>

          {/* biome-ignore lint/a11y/useSemanticElements: this is an interactive splitter; button keeps pointer dragging reliable while ARIA exposes separator semantics. */}
          <button
            type="button"
            className="pg-resizer"
            role="separator"
            aria-label="Resize editor and output panes"
            aria-orientation="vertical"
            aria-valuemin={minPanePercent}
            aria-valuemax={100 - minPanePercent}
            aria-valuenow={Math.round((paneCols[0] / paneTotal) * 100)}
            onPointerDown={startPaneResize}
            onKeyDown={handlePaneResizeKeyDown}
          />

          <div className="pg-pane">
            <div className="pg-pane-head">
              <SparkleIcon size={14} /> output
              <span className="ml-auto text-[0.7rem]">
                {output.length} lines
              </span>
            </div>
            <ConsolePanel label="Output">
              <AnimatedOutput
                // Run id derived from the output identity — bumping the
                // banner / clearing for a new execution remounts the
                // component and replays the line-stagger reveal.
                runKey={
                  output.length === 0 ? "empty" : (output[0]?.text ?? "x")
                }
                lines={output}
                showCaret={!running ? output.length > 0 : true}
              />
            </ConsolePanel>
          </div>
        </div>
      </div>
    </div>
  );
}
