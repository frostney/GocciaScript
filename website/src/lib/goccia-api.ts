import "server-only";

import { existsSync } from "node:fs";
import { mkdtemp, readFile, rm, writeFile } from "node:fs/promises";
import { tmpdir } from "node:os";
import path, { basename } from "node:path";
import { NextResponse } from "next/server";
import { WALL_CLOCK_LIMIT_MS } from "@/lib/engine-args";
import { MAX_GOCCIA_CODE_BYTES } from "@/lib/goccia-code-limit";
import {
  MAX_GOCCIA_TOOL_REQUEST_BYTES,
  validateGocciaToolInput,
} from "@/lib/goccia-tool-schema";
import {
  captureServerEvent,
  captureServerException,
} from "@/lib/posthog-server";
import { clientIp, rateLimit } from "@/lib/rate-limit";
import {
  isResponseCacheable,
  responseCacheGet,
  responseCacheKey,
  responseCacheSet,
} from "@/lib/response-cache";
import { runtimeTelemetryProperties } from "@/lib/run-telemetry";
import {
  asRecord,
  buildResponseBody,
  buildRunnerArgs,
  errorName,
  MAX_OUTPUT_BYTES,
  normalizeTiming,
  numericProperty,
  PUBLIC_TEST_FILE_NAME,
  parseRunnerReport,
  runnerBinaryKind,
  TEST_FILE_NAME,
  TEST_RESULT_FILE_NAME,
} from "@/lib/runner-protocol";
import {
  type ExecutionMode,
  effectiveExecutionMode,
  findVersion,
  hostFilesystemBoundaryFlag,
  isPublicExecutionSafe,
  parseAdvertisedFlags,
  resolvePublicDefaultVersion,
  type VendorFeatureSet,
} from "@/lib/vendor-manifest";
import { getVendorManifest } from "@/lib/vendor-manifest-server";

// Turbopack traces a `spawn` imported from `node:child_process` as a file
// reference, and a binary path chosen at request time makes it trace the
// whole project into the function, `public/` included (#2661); it ignores
// `turbopackIgnore` on child_process calls (vercel/next.js#95125). The
// binaries reach the function through `outputFileTracingIncludes` instead, so
// the tracer is kept away.
const { spawn } = process.getBuiltinModule("node:child_process");

const MAX_BODY_BYTES = MAX_GOCCIA_TOOL_REQUEST_BYTES;
const FEATURE_PROBE_TIMEOUT_MS = 2_000;
const MAX_FEATURE_PROBE_OUTPUT_BYTES = 64 * 1024;
const ALLOWED_CHILD_ENV = [
  "PATH",
  "HOME",
  "TMPDIR",
  "LANG",
  "LC_ALL",
  "TZ",
  "NODE_ENV",
];

type GocciaRequestBody = {
  code: string;
  mode?: ExecutionMode;
  // Keep this public request field as `asi` while the playground targets
  // released GocciaScript versions whose website API used the short name.
  // Do not rename it to `compatAsi` until version support no longer needs it.
  asi?: boolean;
  compatVar?: boolean;
  compatFunction?: boolean;
  version?: string;
};

type EndpointConfig = {
  kind: "execute" | "test";
  path: "/api/execute" | "/api/test";
  eventPrefix: "api_execute" | "api_test";
  rateLimitPrefix: "execute" | "test";
  binaryEnvVar: "GOCCIA_BINARY" | "GOCCIA_TEST_BINARY";
};

const EXECUTE_ENDPOINT: EndpointConfig = {
  kind: "execute",
  path: "/api/execute",
  eventPrefix: "api_execute",
  rateLimitPrefix: "execute",
  binaryEnvVar: "GOCCIA_BINARY",
};

const TEST_ENDPOINT: EndpointConfig = {
  kind: "test",
  path: "/api/test",
  eventPrefix: "api_test",
  rateLimitPrefix: "test",
  binaryEnvVar: "GOCCIA_TEST_BINARY",
};

/** All early-error responses (rate limit, bad body, oversize) follow this
 *  same shape, so the client only ever has to read `error.message` /
 *  `error.code`. The runner's own structured `error` (different schema)
 *  lives on the success-path body alongside runner fields and is not affected.
 */
type TransportError = {
  message: string;
  code:
    | "RATE_LIMIT"
    | "INVALID_INPUT"
    | "INVALID_JSON"
    | "MISSING_CODE"
    | "CODE_TOO_LARGE"
    | "SPAWN_FAILED"
    | "ABORTED"
    | "UNKNOWN_VERSION"
    | "UNSAFE_ENGINE";
};

type Invocation = {
  binary: string;
  args: string[];
  stdin?: string;
  resultFile?: string;
  privateDirectory?: string;
  privateFileName?: string;
  publicFileName?: string;
  cleanup?: () => Promise<void>;
};

function transportError(
  err: TransportError,
  init?: ResponseInit & { extra?: Record<string, unknown> },
): Response {
  const { extra, ...rest } = init ?? {};
  return NextResponse.json({ error: err, ...(extra ?? {}) }, rest);
}

/** Read `req.body` as a UTF-8 string, rejecting once the cumulative byte
 *  count exceeds `cap`. Used in place of `req.text()` / `req.json()` so
 *  oversized payloads are short-circuited mid-stream rather than fully
 *  buffered. Returns `null` on overflow.
 */
async function readBodyWithCap(
  req: Request,
  cap: number,
): Promise<string | null> {
  if (!req.body) return "";
  const reader = req.body.getReader();
  const chunks: Uint8Array[] = [];
  let total = 0;
  while (true) {
    const { value, done } = await reader.read();
    if (done) break;
    if (!value) continue;
    total += value.byteLength;
    if (total > cap) {
      try {
        await reader.cancel();
      } catch {}
      return null;
    }
    chunks.push(value);
  }
  return Buffer.concat(chunks).toString("utf8");
}

type ResolvedBinary =
  | {
      ok: true;
      path: string;
      resolvedVersion: string;
      features: VendorFeatureSet | undefined;
    }
  | { ok: false; error: TransportError };

function childEnvironment(): NodeJS.ProcessEnv {
  const childEnv: Record<string, string | undefined> = { NO_COLOR: "1" };
  for (const key of ALLOWED_CHILD_ENV) {
    const value = process.env[key];
    if (typeof value === "string") childEnv[key] = value;
  }
  return childEnv as NodeJS.ProcessEnv;
}

async function probeBinaryFeatures(
  binary: string,
  kind: "loader" | "testRunner",
): Promise<VendorFeatureSet | null> {
  return await new Promise((resolve) => {
    const chunks: Buffer[] = [];
    let outputBytes = 0;
    let settled = false;
    const child = spawn(binary, ["--help"], {
      stdio: ["ignore", "pipe", "pipe"],
      env: childEnvironment(),
    });
    const finish = (features: VendorFeatureSet | null) => {
      if (settled) return;
      settled = true;
      clearTimeout(killTimer);
      resolve(features);
    };
    const append = (chunk: Buffer) => {
      if (outputBytes + chunk.length > MAX_FEATURE_PROBE_OUTPUT_BYTES) {
        child.kill("SIGKILL");
        finish(null);
        return;
      }
      chunks.push(chunk);
      outputBytes += chunk.length;
    };
    const killTimer = setTimeout(() => {
      child.kill("SIGKILL");
      finish(null);
    }, FEATURE_PROBE_TIMEOUT_MS);

    child.stdout.on("data", append);
    child.stderr.on("data", append);
    child.on("error", () => finish(null));
    child.on("close", () => {
      const flags = parseAdvertisedFlags(
        Buffer.concat(chunks).toString("utf8"),
      );
      if (hostFilesystemBoundaryFlag(flags) === null) {
        finish(null);
        return;
      }
      finish({
        loader: kind === "loader" ? flags : [],
        testRunner: kind === "testRunner" ? flags : [],
      });
    });
  });
}

// Resolution order, first existing path wins:
//   1. endpoint-specific env var (deploy / debug override)
//   2. `vendor/<entry.binaries.*>` for the requested release tag — populated
//      at `prebuild` time by `scripts/fetch-binaries.ts` and described in
//      `vendor/manifest.json`. Per-version paths preserve archive-side
//      filenames so pre-0.7.0's `ScriptLoader`/`TestRunner`, 0.7.0-0.13's
//      `GocciaScriptLoader`, and 0.14+'s `GocciaRunner` all resolve cleanly.
//   3. dev-only fallback to `../build/<binary>` — the locally compiled engine
//      `./build.pas` produced. Disabled in production so an unknown version
//      can't silently fall through to the wrong binary on Vercel.
function resolveBinaryPath(
  config: EndpointConfig,
  requestedVersion: string,
): ResolvedBinary {
  const override = process.env[config.binaryEnvVar];
  if (override) {
    // Override paths bypass the manifest, so runHandler probes their actual
    // help output before they may receive untrusted source.
    return {
      ok: true,
      path: override,
      resolvedVersion: requestedVersion,
      features: undefined,
    };
  }

  const manifest = getVendorManifest();
  const entry = findVersion(manifest, requestedVersion);
  if (entry) {
    if (!isPublicExecutionSafe(entry)) {
      return {
        ok: false,
        error: {
          message: `version ${entry.tag} cannot safely run untrusted modules`,
          code: "UNSAFE_ENGINE",
        },
      };
    }
    const rel =
      config.kind === "execute"
        ? entry.binaries.loader
        : entry.binaries.testRunner;
    const abs = path.join(
      /* turbopackIgnore: true */ process.cwd(),
      "vendor",
      rel,
    );
    if (existsSync(/* turbopackIgnore: true */ abs)) {
      return {
        ok: true,
        path: abs,
        resolvedVersion: entry.tag,
        features: entry.features,
      };
    }
  }

  if (process.env.NODE_ENV !== "production") {
    const localName =
      config.kind === "execute" ? "GocciaRunner" : "GocciaTestRunner";
    const localPath = path.join(
      /* turbopackIgnore: true */ process.cwd(),
      "..",
      "build",
      localName,
    );
    if (existsSync(/* turbopackIgnore: true */ localPath)) {
      // Locally compiled engines are not manifested; runHandler probes the
      // selected binary before constructing its sandbox flags.
      return {
        ok: true,
        path: localPath,
        resolvedVersion: "local",
        features: undefined,
      };
    }
  }

  return {
    ok: false,
    error: {
      message: `unknown version: ${requestedVersion}`,
      code: "UNKNOWN_VERSION",
    },
  };
}

async function prepareInvocation(
  config: EndpointConfig,
  body: GocciaRequestBody,
  code: string,
  asi: boolean,
  compatVar: boolean,
  compatFunction: boolean,
  binary: string,
  features: VendorFeatureSet | undefined,
): Promise<Invocation> {
  const options = { mode: body.mode, asi, compatVar, compatFunction };

  if (config.kind === "execute") {
    const { args } = buildRunnerArgs("execute", options, features, {
      testFile: "",
      resultFile: "",
    });
    return { binary, args, stdin: code };
  }

  const dir = await mkdtemp(
    path.join(/* turbopackIgnore: true */ tmpdir(), "goccia-test-api-"),
  );
  const testFile = path.join(/* turbopackIgnore: true */ dir, TEST_FILE_NAME);
  const resultFile = path.join(
    /* turbopackIgnore: true */ dir,
    TEST_RESULT_FILE_NAME,
  );
  await writeFile(/* turbopackIgnore: true */ testFile, code, "utf8");

  // Without `--output=<path>` support `resultFile` comes back undefined and
  // `readInvocationResult` parses stdout instead.
  const { args, resultFile: resolvedResultFile } = buildRunnerArgs(
    "test",
    options,
    features,
    { testFile, resultFile },
  );

  return {
    binary,
    args,
    resultFile: resolvedResultFile,
    privateDirectory: dir,
    privateFileName: testFile,
    publicFileName: PUBLIC_TEST_FILE_NAME,
    cleanup: () =>
      rm(/* turbopackIgnore: true */ dir, { recursive: true, force: true }),
  };
}

async function readInvocationResult(
  invocation: Invocation,
  stdoutText: string,
): Promise<unknown | null> {
  const payload = invocation.resultFile
    ? await readFile(/* turbopackIgnore: true */ invocation.resultFile, "utf8")
    : stdoutText;
  return parseRunnerReport(payload);
}

async function runHandler(
  req: Request,
  ip: string,
  distinctId: string,
  config: EndpointConfig,
): Promise<Response> {
  const rl = rateLimit(`${config.rateLimitPrefix}:${ip}`);
  if (!rl.ok) {
    const retryAfter = Math.max(1, Math.ceil((rl.resetAt - Date.now()) / 1000));
    captureServerEvent(`${config.eventPrefix}_rate_limited`, {
      distinctId,
      path: config.path,
      properties: { retryAfter, limit: rl.limit },
    });
    return transportError(
      { message: "rate limit exceeded", code: "RATE_LIMIT" },
      {
        status: 429,
        headers: {
          "Retry-After": String(retryAfter),
          "X-RateLimit-Limit": String(rl.limit),
          "X-RateLimit-Remaining": "0",
          "X-RateLimit-Reset": String(Math.ceil(rl.resetAt / 1000)),
        },
        extra: { retryAfter },
      },
    );
  }

  // Reject oversized payloads BEFORE parsing. `req.json()` would buffer the
  // entire body first, which is a DoS vector for arbitrarily large requests.
  const contentLength = req.headers.get("content-length");
  if (contentLength !== null) {
    const declared = Number(contentLength);
    if (Number.isFinite(declared) && declared > MAX_BODY_BYTES) {
      captureServerEvent(`${config.eventPrefix}_body_too_large`, {
        distinctId,
        path: config.path,
        properties: { declared, source: "content-length" },
      });
      return transportError(
        {
          message: `request body exceeds ${MAX_BODY_BYTES} bytes`,
          code: "CODE_TOO_LARGE",
        },
        { status: 413 },
      );
    }
  }

  const rawBody = await readBodyWithCap(req, MAX_BODY_BYTES);
  if (rawBody === null) {
    captureServerEvent(`${config.eventPrefix}_body_too_large`, {
      distinctId,
      path: config.path,
      properties: { source: "stream" },
    });
    return transportError(
      {
        message: `request body exceeds ${MAX_BODY_BYTES} bytes`,
        code: "CODE_TOO_LARGE",
      },
      { status: 413 },
    );
  }

  let rawPayload: unknown;
  try {
    rawPayload = JSON.parse(rawBody);
  } catch {
    captureServerEvent(`${config.eventPrefix}_invalid_json`, {
      distinctId,
      path: config.path,
    });
    return transportError(
      { message: "invalid JSON body", code: "INVALID_JSON" },
      { status: 400 },
    );
  }

  const payload = validateGocciaToolInput(rawPayload);
  if (!payload.ok) {
    const status = payload.error.code === "CODE_TOO_LARGE" ? 413 : 400;
    if (payload.error.code === "CODE_TOO_LARGE") {
      captureServerEvent(`${config.eventPrefix}_code_too_large`, {
        distinctId,
        path: config.path,
        properties: { source: "schema" },
      });
    }
    return transportError(
      {
        message: payload.error.message,
        code: payload.error.code,
      },
      { status },
    );
  }

  const body = payload.value;
  const code = body.code;
  // UTF-16 code-unit count (`code.length`) under-counts for non-BMP source;
  // measure the actual bytes that will hit stdin or the temp test file.
  const codeBytes = Buffer.byteLength(code, "utf8");
  if (codeBytes > MAX_GOCCIA_CODE_BYTES) {
    captureServerEvent(`${config.eventPrefix}_code_too_large`, {
      distinctId,
      path: config.path,
      properties: { codeBytes },
    });
    return transportError(
      {
        message: `code exceeds ${MAX_GOCCIA_CODE_BYTES} bytes`,
        code: "CODE_TOO_LARGE",
      },
      { status: 413 },
    );
  }

  const { asi, compatVar, compatFunction } = body;
  const manifest = getVendorManifest();
  const requestedVersion =
    body.version ?? resolvePublicDefaultVersion(manifest);
  const resolved = resolveBinaryPath(config, requestedVersion);
  if (!resolved.ok) {
    captureServerEvent(`${config.eventPrefix}_unknown_version`, {
      distinctId,
      path: config.path,
      properties: { requestedVersion },
    });
    return transportError(resolved.error, { status: 400 });
  }
  const resolvedVersion = resolved.resolvedVersion;
  let features = resolved.features;
  if (!features) {
    const kind = runnerBinaryKind(config.kind);
    const probedFeatures = await probeBinaryFeatures(resolved.path, kind);
    if (!probedFeatures) {
      captureServerEvent(`${config.eventPrefix}_unsafe_engine`, {
        distinctId,
        path: config.path,
        properties: {
          binaryName: basename(resolved.path),
          requestedVersion,
        },
      });
      return transportError(
        {
          message: `version ${resolvedVersion} cannot safely run untrusted modules`,
          code: "UNSAFE_ENGINE",
        },
        { status: 400 },
      );
    }
    features = probedFeatures;
  }

  // Same input -> same response within the cache TTL. A client mashing the
  // "Run" button on the playground can short-circuit here without spawning
  // a fresh runner subprocess. Rate limiting still ran above, so cache hits
  // continue to count against the per-IP budget — the cache only avoids
  // server CPU, not bandwidth abuse.
  //
  // The cache key uses `resolvedVersion`, not the request's `version`, so a
  // request that omits `version` (defaulting to `manifest.defaultVersion`)
  // and a request that names that same version explicitly share a single
  // cache entry. Different versions get isolated entries — switching the
  // dropdown to nightly or v0.6.1 always re-spawns until that version's
  // cache fills. The key carries the mode the binary actually runs: a binary
  // without `--mode` (any 0.15+ release) ignores the request's mode, so both
  // values share one entry for it.
  const mode: ExecutionMode = effectiveExecutionMode(
    body.mode,
    features,
    runnerBinaryKind(config.kind),
  );
  const cacheKey = responseCacheKey({
    kind: config.kind,
    code,
    mode,
    asi,
    compatVar,
    compatFunction,
    version: resolvedVersion,
  });
  const cached = responseCacheGet(cacheKey);
  if (cached !== null) {
    captureServerEvent(`${config.eventPrefix}_cache_hit`, {
      distinctId,
      path: config.path,
      properties: runtimeTelemetryProperties(
        body,
        asi,
        compatVar,
        compatFunction,
        resolvedVersion,
        codeBytes,
      ),
    });
    return NextResponse.json(cached, {
      headers: {
        "X-Cache": "HIT",
        "X-RateLimit-Limit": String(rl.limit),
        "X-RateLimit-Remaining": String(rl.remaining),
        "X-RateLimit-Reset": String(Math.ceil(rl.resetAt / 1000)),
      },
    });
  }

  const invocation = await prepareInvocation(
    config,
    body,
    code,
    asi,
    compatVar,
    compatFunction,
    resolved.path,
    features,
  );
  const startedAt = Date.now();

  return await new Promise<Response>((resolve) => {
    // Renamed from `resolved` to avoid shadowing the outer
    // `const resolved = resolveBinaryPath(...)` from `runHandler`.
    let responseSent = false;
    let cleaned = false;
    let abortHandler: (() => void) | null = null;

    const cleanup = async () => {
      if (cleaned) return;
      cleaned = true;
      await invocation.cleanup?.();
    };

    const finish = (res: Response) => {
      if (responseSent) return;
      responseSent = true;
      if (abortHandler) {
        try {
          req.signal.removeEventListener("abort", abortHandler);
        } catch {}
        abortHandler = null;
      }
      resolve(res);
    };

    const child = spawn(invocation.binary, invocation.args, {
      stdio: ["pipe", "pipe", "pipe"],
      env: childEnvironment(),
    });

    abortHandler = () => {
      child.kill("SIGKILL");
      captureServerEvent(`${config.eventPrefix}_aborted`, {
        distinctId,
        path: config.path,
        properties: {
          elapsedMs: Date.now() - startedAt,
          ...runtimeTelemetryProperties(
            body,
            asi,
            compatVar,
            compatFunction,
            resolvedVersion,
            codeBytes,
          ),
        },
      });
      finish(
        transportError(
          { message: "client disconnected", code: "ABORTED" },
          { status: 499 },
        ),
      );
    };
    if (req.signal.aborted) {
      abortHandler();
      return;
    }
    req.signal.addEventListener("abort", abortHandler, { once: true });

    // Accumulate raw bytes per stream. Counting `string.length` would count
    // UTF-16 code units, not bytes, so multibyte UTF-8 output could exceed
    // MAX_OUTPUT_BYTES before we noticed.
    const stdoutChunks: Buffer[] = [];
    const stderrChunks: Buffer[] = [];
    let stdoutBytes = 0;
    let stderrBytes = 0;
    let truncated = false;

    const killTimer = setTimeout(() => {
      truncated = true;
      child.kill("SIGKILL");
    }, WALL_CLOCK_LIMIT_MS);

    child.stdout.on("data", (chunk: Buffer) => {
      if (stdoutBytes + chunk.length > MAX_OUTPUT_BYTES) {
        const remaining = MAX_OUTPUT_BYTES - stdoutBytes;
        if (remaining > 0) {
          stdoutChunks.push(chunk.subarray(0, remaining));
          stdoutBytes += remaining;
        }
        truncated = true;
        child.kill("SIGKILL");
      } else {
        stdoutChunks.push(chunk);
        stdoutBytes += chunk.length;
      }
    });

    child.stderr.on("data", (chunk: Buffer) => {
      if (stderrBytes + chunk.length > MAX_OUTPUT_BYTES) {
        const remaining = MAX_OUTPUT_BYTES - stderrBytes;
        if (remaining > 0) {
          stderrChunks.push(chunk.subarray(0, remaining));
          stderrBytes += remaining;
        }
      } else {
        stderrChunks.push(chunk);
        stderrBytes += chunk.length;
      }
    });

    child.on("error", async (err) => {
      clearTimeout(killTimer);
      console.error(
        `[${config.path}] spawn failed for binary: ${invocation.binary} - ${err.message}`,
      );
      captureServerException(err, {
        distinctId,
        path: config.path,
        extra: {
          stage: "spawn",
          binary: invocation.binary,
          binaryName: basename(invocation.binary),
          ...runtimeTelemetryProperties(
            body,
            asi,
            compatVar,
            compatFunction,
            resolvedVersion,
          ),
        },
      });
      captureServerEvent(`${config.eventPrefix}_spawn_failed`, {
        distinctId,
        path: config.path,
        properties: {
          binaryName: basename(invocation.binary),
          message: err.message,
          ...runtimeTelemetryProperties(
            body,
            asi,
            compatVar,
            compatFunction,
            resolvedVersion,
          ),
        },
      });
      await cleanup();
      finish(
        transportError(
          {
            message: `spawn failed: ${err.message}`,
            code: "SPAWN_FAILED",
          },
          { status: 500, extra: { binary: basename(invocation.binary) } },
        ),
      );
    });

    child.on("close", async (exitCode, signal) => {
      clearTimeout(killTimer);
      const stdoutText = Buffer.concat(stdoutChunks).toString("utf8");
      const stderrText = Buffer.concat(stderrChunks).toString("utf8");
      let parsed: unknown | null = null;
      try {
        parsed = await readInvocationResult(invocation, stdoutText);
      } catch {
        parsed = null;
      }
      await cleanup();

      const record = asRecord(parsed);
      const timing = normalizeTiming(record?.timing);
      captureServerEvent(`${config.eventPrefix}_completed`, {
        distinctId,
        path: config.path,
        properties: {
          ok: typeof record?.ok === "boolean" ? record.ok : false,
          parsed: parsed !== null,
          exitCode,
          signal,
          truncated,
          ...runtimeTelemetryProperties(
            body,
            asi,
            compatVar,
            compatFunction,
            resolvedVersion,
            codeBytes,
          ),
          stdoutBytes,
          stderrBytes,
          elapsedMs: Date.now() - startedAt,
          runnerTotalMs: timing?.total_ms ?? null,
          errorName: errorName(record?.error),
          totalFiles: numericProperty(record, "totalFiles"),
          totalTests: numericProperty(record, "totalTests"),
          failed: numericProperty(record, "failed"),
        },
      });

      const responseBody = buildResponseBody(
        config.kind,
        invocation,
        parsed,
        stdoutText,
        stderrText,
        exitCode,
        signal,
        truncated,
      );

      // Cache only deterministic outcomes — truncated outputs are
      // incomplete, and a non-null signal / null exitCode means the runner
      // hit a resource limit (timeout, memory, instructions) rather than
      // producing a stable answer. JS runtime errors with a normal exit
      // are still cached: same source, same exception.
      if (isResponseCacheable({ truncated, signal, exitCode })) {
        responseCacheSet(cacheKey, responseBody);
      }

      finish(
        NextResponse.json(responseBody, {
          headers: {
            "X-Cache": "MISS",
            "X-RateLimit-Limit": String(rl.limit),
            "X-RateLimit-Remaining": String(rl.remaining),
            "X-RateLimit-Reset": String(Math.ceil(rl.resetAt / 1000)),
          },
        }),
      );
    });

    // The child can close stdin before we finish writing (early exit on parse
    // error, OOM, killed by our timeout, etc.). Without a listener Node treats
    // the EPIPE as unhandled and crashes the request worker.
    child.stdin.on("error", (err: NodeJS.ErrnoException) => {
      if (err && err.code !== "EPIPE") {
        console.error(`[${config.path}] stdin error:`, err);
      }
    });

    if (invocation.stdin !== undefined) {
      child.stdin.write(invocation.stdin);
    }
    child.stdin.end();
  });
}

async function handleGocciaRequest(
  req: Request,
  config: EndpointConfig,
): Promise<Response> {
  const ip = clientIp(req.headers);
  const distinctId = `ip:${ip}`;
  try {
    return await runHandler(req, ip, distinctId, config);
  } catch (err) {
    console.error(`[${config.path}] unhandled exception:`, err);
    captureServerException(err, {
      distinctId,
      path: config.path,
      extra: {
        ua: req.headers.get("user-agent") ?? undefined,
        method: req.method,
      },
    });
    return transportError(
      { message: "internal error", code: "SPAWN_FAILED" },
      { status: 500 },
    );
  }
}

export function handleExecuteRequest(req: Request): Promise<Response> {
  return handleGocciaRequest(req, EXECUTE_ENDPOINT);
}

export function handleTestRequest(req: Request): Promise<Response> {
  return handleGocciaRequest(req, TEST_ENDPOINT);
}
