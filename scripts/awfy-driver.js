#!/usr/bin/env node

const fs = require('fs');
const os = require('os');
const path = require('path');
const { spawnSync } = require('child_process');
const crossEngine = require('./cross-engine-report.js');
const { makeOwnedTempDir } = require('./lib/owned-temp-dir.js');

// Version 2 times AWFY warm (ADR 0178): each process runs warm-up iterations
// and then measured iterations of the benchmark, and engines alternate their
// order from one repetition to the next. Version 1 timed one cold iteration per
// process with Goccia first in every repetition.
const DRIVER_VERSION = 2;
const RESULT_MARKER = 'GOCCIA_AWFY_RESULT ';
const DEFAULT_MANIFEST = path.join('perf', 'awfy', 'manifest.json');
const DEFAULT_TIMEOUT_MS = 120000;
const DEFAULT_REPETITIONS = 3;
const DEFAULT_INNER_ITERATIONS = 1;
// Without a manifest protocol or an option, a target runs one cold iteration.
const DEFAULT_WARMUP_ITERATIONS = 0;
const DEFAULT_MEASURED_ITERATIONS = 1;
// A bundle's portable output line: console.log where the shell has it, the
// JavaScriptCore shell's print otherwise.
const PORTABLE_OUTPUT_SHIM = 'const __awfyLog = typeof console !== "undefined" && console && typeof console.log === "function" ? (text) => console.log(text) : (text) => print(text);';
// Microseconds. The JavaScriptCore shell coarsens performance.now() to 20
// microseconds, so its own preciseTime() (seconds) is read where it exists.
// preciseTime() is wall-clock time, not monotonic: a clock step during a
// window spoils that one sample, which the median over repetitions absorbs.
const PORTABLE_CLOCK = '(typeof preciseTime === "function" ? preciseTime() * 1000000 : typeof performance !== "undefined" && performance.now ? performance.now() * 1000 : Date.now() * 1000)';

function usage() {
  return [
    'Usage: node scripts/awfy-driver.js [options]',
    '',
    'Targets:',
    '  --benchmark <AWFY name>       Run an upstream AWFY JavaScript benchmark from --awfy-dir',
    '  --probe <probe name>          Run a Goccia diagnostic probe from perf/probes',
    '  --list                       List known AWFY benchmark names and probes',
    '',
    'Inputs and engines:',
    '  --awfy-dir <path>             Path to are-we-fast-yet/benchmarks/JavaScript',
    '  --manifest <path>             Manifest path (default: perf/awfy/manifest.json)',
    '  --engines <csv>               Engines and their order (default: goccia,qjs,node,node-jitless);',
    '                                kinds: goccia, goccia-interpreter (the Goccia binary with',
    '                                GOCCIA_JIT=0), qjs, node, node-jitless, jsc, jsc-jit',
    '  --goccia <path>               GocciaRunner path (default: build/GocciaRunner)',
    '  --goccia-baseline <path>      Optional baseline Goccia binary, interleaved as goccia-baseline',
    '                                (and goccia-interpreter-baseline when goccia-interpreter runs)',
    '  --goccia-candidate <path>     Optional candidate Goccia binary, interleaved as goccia-candidate',
    '                                (and goccia-interpreter-candidate when goccia-interpreter runs)',
    '  --qjs <path>                  QuickJS shell path (default: qjs)',
    '  --node <path>                 Node.js path for node and node-jitless (default: current node)',
    '  --jsc <path>                  JavaScriptCore shell path for jsc (--useJIT=false) and jsc-jit (default: jsc)',
    '  --goccia-flag <flag>          Extra Goccia flag; repeatable',
    '',
    'Measurement:',
    '  --repetitions <n>             Raw samples (processes) per engine/target (default: 3)',
    '  --warmup <n>                  Unrecorded whole-process repetitions before them (default: 0)',
    '  --inner-iterations <n>        Override the inner iterations of one timed iteration',
    '  --warmup-iterations <n>       Override the untimed iterations each process runs first',
    '  --measured-iterations <n>     Override the timed iterations each process averages',
    '                                (defaults for all three: the manifest\'s warm protocol, else 1/0/1)',
    '  --engine-order <mode>         alternate (default): reverse the engine order on every other',
    '                                repetition; fixed: the --engines order in every repetition',
    '  --timeout-ms <n>              Per-sample process timeout (default: 120000)',
    '  --profile <mode>              Add Goccia --profile=opcodes|functions|all for diagnostic runs',
    '  --profile-dir <path>          Directory for Goccia profile outputs',
    '  --output <path>               Write normalized JSON report',
    '  --keep-temp                   Keep generated portable JS bundles',
    '',
    'Work and placement (see docs/benchmarks.md, "Judging a change by work and placement"):',
    '  --counters                    Record perf_event counters per Goccia sample: instructions,',
    '                                cycles, branch, L1i and iTLB misses (Linux; skipped elsewhere)',
    '  --cpu <n>                     Pin every sample to CPU n with taskset (Linux)',
    '  --fresh-copies                Run each repetition from a fresh copy of each Goccia binary,',
    '                                so that its pages land somewhere new in memory',
    '  --alternate-order             Same as --engine-order alternate',
  ].join('\n');
}

function parseArgs(argv) {
  const options = {
    manifestPath: DEFAULT_MANIFEST,
    awfyDir: '',
    benchmarks: [],
    probes: [],
    engines: null,
    goccia: path.join('build', 'GocciaRunner'),
    gocciaBaseline: '',
    gocciaCandidate: '',
    qjs: 'qjs',
    node: process.execPath,
    jsc: 'jsc',
    gocciaFlags: [],
    repetitions: DEFAULT_REPETITIONS,
    innerIterations: null,
    warmupIterations: null,
    measuredIterations: null,
    timeoutMs: DEFAULT_TIMEOUT_MS,
    output: '',
    profile: '',
    profileDir: '',
    keepTemp: false,
    list: false,
    counters: false,
    cpu: null,
    freshCopies: false,
    engineOrder: crossEngine.DEFAULT_ENGINE_ORDER,
    warmup: 0,
  };

  for (let i = 0; i < argv.length; i += 1) {
    const arg = argv[i];
    const nextValue = () => {
      if (arg.includes('=')) return arg.slice(arg.indexOf('=') + 1);
      i += 1;
      if (i >= argv.length) throw new Error(`Missing value for ${arg}`);
      return argv[i];
    };

    if (arg === '--help' || arg === '-h') {
      options.help = true;
    } else if (arg === '--list') {
      options.list = true;
    } else if (arg === '--keep-temp') {
      options.keepTemp = true;
    } else if (arg === '--counters') {
      options.counters = true;
    } else if (arg === '--fresh-copies') {
      options.freshCopies = true;
    } else if (arg === '--alternate-order') {
      options.engineOrder = 'alternate';
    } else if (arg === '--engine-order' || arg.startsWith('--engine-order=')) {
      options.engineOrder = crossEngine.parseEngineOrder(nextValue());
    } else if (arg === '--warmup-iterations' || arg.startsWith('--warmup-iterations=')) {
      options.warmupIterations = parseNonNegativeInteger(nextValue(), '--warmup-iterations');
    } else if (arg === '--measured-iterations' || arg.startsWith('--measured-iterations=')) {
      options.measuredIterations = parsePositiveInteger(nextValue(), '--measured-iterations');
    } else if (arg === '--jsc' || arg.startsWith('--jsc=')) {
      options.jsc = nextValue();
    } else if (arg === '--cpu' || arg.startsWith('--cpu=')) {
      options.cpu = parseNonNegativeInteger(nextValue(), '--cpu');
    } else if (arg === '--warmup' || arg.startsWith('--warmup=')) {
      options.warmup = parseNonNegativeInteger(nextValue(), '--warmup');
    } else if (arg === '--manifest' || arg.startsWith('--manifest=')) {
      options.manifestPath = nextValue();
    } else if (arg === '--awfy-dir' || arg.startsWith('--awfy-dir=')) {
      options.awfyDir = nextValue();
    } else if (arg === '--benchmark' || arg.startsWith('--benchmark=')) {
      options.benchmarks.push(nextValue());
    } else if (arg === '--probe' || arg.startsWith('--probe=')) {
      options.probes.push(nextValue());
    } else if (arg === '--engines' || arg.startsWith('--engines=')) {
      options.engines = nextValue().split(',').map((engine) => engine.trim()).filter(Boolean);
    } else if (arg === '--goccia' || arg.startsWith('--goccia=')) {
      options.goccia = nextValue();
    } else if (arg === '--goccia-baseline' || arg.startsWith('--goccia-baseline=')) {
      options.gocciaBaseline = nextValue();
    } else if (arg === '--goccia-candidate' || arg.startsWith('--goccia-candidate=')) {
      options.gocciaCandidate = nextValue();
    } else if (arg === '--qjs' || arg.startsWith('--qjs=')) {
      options.qjs = nextValue();
    } else if (arg === '--node' || arg.startsWith('--node=')) {
      options.node = nextValue();
    } else if (arg === '--goccia-flag' || arg.startsWith('--goccia-flag=')) {
      options.gocciaFlags.push(nextValue());
    } else if (arg === '--repetitions' || arg.startsWith('--repetitions=')) {
      options.repetitions = parsePositiveInteger(nextValue(), '--repetitions');
    } else if (arg === '--inner-iterations' || arg.startsWith('--inner-iterations=')) {
      options.innerIterations = parsePositiveInteger(nextValue(), '--inner-iterations');
    } else if (arg === '--timeout-ms' || arg.startsWith('--timeout-ms=')) {
      options.timeoutMs = parsePositiveInteger(nextValue(), '--timeout-ms');
    } else if (arg === '--profile' || arg.startsWith('--profile=')) {
      options.profile = nextValue();
    } else if (arg === '--profile-dir' || arg.startsWith('--profile-dir=')) {
      options.profileDir = nextValue();
    } else if (arg === '--output' || arg.startsWith('--output=')) {
      options.output = nextValue();
    } else {
      throw new Error(`Unknown option: ${arg}`);
    }
  }

  return options;
}

function parsePositiveInteger(value, optionName) {
  const parsed = Number.parseInt(value, 10);
  if (!Number.isFinite(parsed) || parsed < 1) {
    throw new Error(`${optionName} must be a positive integer, got ${value}`);
  }
  return parsed;
}

function parseNonNegativeInteger(value, optionName) {
  const parsed = Number.parseInt(value, 10);
  if (!/^[0-9]+$/.test(String(value)) || !Number.isFinite(parsed)) {
    throw new Error(`${optionName} must be a non-negative integer, got ${value}`);
  }
  return parsed;
}

function parseTargetSpec(value, optionName) {
  const marker = value.lastIndexOf(':');
  if (marker <= 0) return { name: value, innerIterations: null };
  const suffix = value.slice(marker + 1);
  if (!/^[0-9]+$/.test(suffix)) return { name: value, innerIterations: null };
  return {
    name: value.slice(0, marker),
    innerIterations: parsePositiveInteger(suffix, optionName),
  };
}

function readJSON(fileName) {
  return JSON.parse(fs.readFileSync(fileName, 'utf8'));
}

function normalizeModuleId(request) {
  let normalized = request;
  if (!normalized.startsWith('./')) normalized = `./${normalized}`;
  normalized = path.posix.normalize(normalized);
  if (!normalized.startsWith('./')) normalized = `./${normalized}`;
  if (normalized.endsWith('.js')) normalized = normalized.slice(0, -3);
  return normalized;
}

function collectAwfyModules(awfyDir, entryId) {
  const modules = new Map();
  const visit = (id) => {
    const normalized = normalizeModuleId(id);
    if (modules.has(normalized)) return;
    const fileName = path.join(awfyDir, `${normalized.slice(2)}.js`);
    const source = fs.readFileSync(fileName, 'utf8');
    modules.set(normalized, source);

    const requirePattern = /\brequire\(['"](\.\/[^'"]+)['"]\)/g;
    let match = requirePattern.exec(source);
    while (match) {
      visit(match[1]);
      match = requirePattern.exec(source);
    }
  };
  visit(entryId);
  return modules;
}

// The warm timing loop of a bundle (ADR 0178). One instance runs
// `warmupIterations` iterations, each timed on its own, and then
// `measuredIterations` iterations timed as one window. The headline
// durationMicros is the window divided by its iteration count: the window has
// two clock reads however many iterations it holds, so a short iteration adds
// no timer cost and still adds up to a window well above the timer's
// resolution. The first warm-up iteration is the cold figure. Verification
// runs on every iteration, inside the timing as in upstream AWFY's harness, and
// the first failure stops the loop.
// `runStatement` is timed. `verifyStatement`, when given, checks a result
// outside the timed spans: after each warm-up iteration and after the measured
// window, on the window's last result.
function warmLoopSource({ configName, nowName, runStatement, verifyStatement = '' }) {
  return [
    'const __warmupMicros = [];',
    'let __passed = true;',
    'let __checksum = null;',
    `for (let __iteration = 0; __passed && __iteration < ${configName}.warmupIterations; __iteration += 1) {`,
    `  const __iterationStarted = ${nowName}();`,
    `  ${runStatement}`,
    `  __warmupMicros.push(${nowName}() - __iterationStarted);`,
    `  ${verifyStatement}`,
    '}',
    'let __measuredTotalMicros = null;',
    'if (__passed) {',
    `  const __windowStarted = ${nowName}();`,
    `  for (let __iteration = 0; __passed && __iteration < ${configName}.measuredIterations; __iteration += 1) {`,
    `    ${runStatement}`,
    '  }',
    `  __measuredTotalMicros = ${nowName}() - __windowStarted;`,
    `  ${verifyStatement}`,
    '}',
    'const __verificationPassed = __passed;',
    `const __durationMicros = __passed ? __measuredTotalMicros / ${configName}.measuredIterations : null;`,
    `const __firstIterationMicros = __warmupMicros.length > 0 ? __warmupMicros[0] : (__passed && ${configName}.measuredIterations === 1 ? __measuredTotalMicros : null);`,
  ].join('\n');
}

function warmResultFields(configName) {
  return 'durationMicros: __durationMicros, firstIterationMicros: __firstIterationMicros, ' +
    'measuredTotalMicros: __measuredTotalMicros, warmupMicros: __warmupMicros, ' +
    `innerIterations: ${configName}.innerIterations, warmupIterations: ${configName}.warmupIterations, ` +
    `measuredIterations: ${configName}.measuredIterations`;
}

function buildAwfyBundle({
  awfyDir,
  benchmarkName,
  moduleName,
  innerIterations,
  warmupIterations = DEFAULT_WARMUP_ITERATIONS,
  measuredIterations = DEFAULT_MEASURED_ITERATIONS,
}) {
  const entryId = normalizeModuleId(moduleName);
  const modules = collectAwfyModules(awfyDir, entryId);
  const chunks = [
    '"use strict";',
    `const __awfyConfig = ${JSON.stringify({ benchmarkName, innerIterations, warmupIterations, measuredIterations })};`,
    `const __awfyNowMicros = () => ${PORTABLE_CLOCK};`,
    PORTABLE_OUTPUT_SHIM,
    'const process = { stdout: { write: (value) => { const text = String(value); if (text.length > 0) { const lines = text.split("\\n"); for (let i = 0; i < lines.length; i += 1) { if (lines[i].length > 0) __awfyLog(lines[i]); } } } } };',
    'const __modules = Object.create(null);',
    'const __cache = Object.create(null);',
    'const __define = (id, factory) => { __modules[id] = factory; };',
    'const __awfyRequire = (id) => { const normalized = id.endsWith(".js") ? id.slice(0, -3) : id; const key = normalized.startsWith("./") ? normalized : "./" + normalized; if (__cache[key]) return __cache[key].exports; if (!__modules[key]) throw new Error("Missing AWFY module " + key); const module = { exports: {} }; __cache[key] = module; __modules[key](module, module.exports, __awfyRequire); return module.exports; };',
  ];

  for (const [id, source] of modules) {
    chunks.push(`__define(${JSON.stringify(id)}, (module, exports, require) => {\n${source}\n});`);
  }

  chunks.push([
    `const __suite = __awfyRequire(${JSON.stringify(entryId)});`,
    'const __bench = __suite.newInstance();',
    warmLoopSource({
      configName: '__awfyConfig',
      nowName: '__awfyNowMicros',
      runStatement: '__passed = __bench.innerBenchmarkLoop(__awfyConfig.innerIterations) === true;',
    }),
    `const __result = { kind: "awfy", name: __awfyConfig.benchmarkName, ${warmResultFields('__awfyConfig')}, checksum: __verificationPassed ? "verified" : "failed", verificationPassed: __verificationPassed };`,
    `__awfyLog(${JSON.stringify(RESULT_MARKER)} + JSON.stringify(__result));`,
    'if (!__verificationPassed) throw new Error("AWFY verification failed for " + __awfyConfig.benchmarkName);',
  ].join('\n'));

  return `${chunks.join('\n\n')}\n`;
}

function buildProbeBundle({
  probe,
  innerIterations,
  warmupIterations = DEFAULT_WARMUP_ITERATIONS,
  measuredIterations = DEFAULT_MEASURED_ITERATIONS,
}) {
  const source = fs.readFileSync(probe.file, 'utf8');
  return [
    '"use strict";',
    `const __probeConfig = ${JSON.stringify({ name: probe.name, innerIterations, warmupIterations, measuredIterations })};`,
    `const __probeNowMicros = () => ${PORTABLE_CLOCK};`,
    PORTABLE_OUTPUT_SHIM,
    'let __probe = null;',
    'const __gocciaRegisterProbe = (probe) => { __probe = probe; };',
    source,
    'if (__probe === null) throw new Error("Probe did not register itself: " + __probeConfig.name);',
    warmLoopSource({
      configName: '__probeConfig',
      nowName: '__probeNowMicros',
      runStatement: '__checksum = __probe.run(__probeConfig.innerIterations);',
      verifyStatement: '__passed = __probe.verify ? (__probe.verify(__checksum, __probeConfig.innerIterations) === true) : true;',
    }),
    `const __result = { kind: "probe", name: __probeConfig.name, ${warmResultFields('__probeConfig')}, checksum: String(__checksum), verificationPassed: __verificationPassed };`,
    `__awfyLog(${JSON.stringify(RESULT_MARKER)} + JSON.stringify(__result));`,
    'if (!__verificationPassed) throw new Error("Probe verification failed for " + __probeConfig.name);',
    '',
  ].join('\n');
}

function writeBundle(tempDir, target, source) {
  const fileName = path.join(tempDir, `${target.kind}-${target.name}.js`);
  fs.writeFileSync(fileName, source);
  return fileName;
}

// A target's iteration counts. An option overrides a `Name:inner` suffix,
// which overrides the manifest's warm protocol for the benchmark (or a probe's
// default inner count), which overrides one cold iteration.
function iterationCounts(options, parsed, protocol) {
  const pick = (optionValue, ...fallbacks) => {
    if (optionValue !== null && optionValue !== undefined) return optionValue;
    return fallbacks.find((value) => value !== null && value !== undefined);
  };
  return {
    innerIterations: pick(options.innerIterations, parsed.innerIterations, protocol.innerIterations, DEFAULT_INNER_ITERATIONS),
    warmupIterations: pick(options.warmupIterations, protocol.warmupIterations, DEFAULT_WARMUP_ITERATIONS),
    measuredIterations: pick(options.measuredIterations, protocol.measuredIterations, DEFAULT_MEASURED_ITERATIONS),
  };
}

function validateProtocolEntry(name, entry) {
  for (const [field, minimum] of [['innerIterations', 1], ['warmupIterations', 0], ['measuredIterations', 1]]) {
    if (entry[field] === undefined) continue;
    if (!Number.isSafeInteger(entry[field]) || entry[field] < minimum) {
      throw new Error(`Manifest warmProtocol ${name}.${field} must be an integer >= ${minimum}, got ${JSON.stringify(entry[field])}`);
    }
  }
  return entry;
}

function resolveTargets(options, manifest) {
  const targets = [];
  const benchmarkMap = manifest.awfy?.benchmarks || {};
  const warmProtocol = manifest.warmProtocol || {};
  const probes = new Map((manifest.diagnosticProbes || []).map((probe) => [probe.name, probe]));

  for (const benchmarkSpec of options.benchmarks) {
    const parsed = parseTargetSpec(benchmarkSpec, '--benchmark');
    const benchmarkName = parsed.name;
    const moduleName = benchmarkMap[benchmarkName];
    if (!moduleName) throw new Error(`Unknown AWFY benchmark: ${benchmarkName}`);
    if (!options.awfyDir) throw new Error('--awfy-dir is required when --benchmark is used');
    const protocol = validateProtocolEntry(benchmarkName, warmProtocol[benchmarkName] || {});
    targets.push({
      kind: 'awfy',
      name: benchmarkName,
      moduleName,
      ...iterationCounts(options, parsed, protocol),
      focusAreas: ['awfy'],
      tags: ['awfy'],
      source: `${options.awfyDir}/${moduleName}.js`,
    });
  }

  for (const probeSpec of options.probes) {
    const parsed = parseTargetSpec(probeSpec, '--probe');
    const probeName = parsed.name;
    const probe = probes.get(probeName);
    if (!probe) throw new Error(`Unknown diagnostic probe: ${probeName}`);
    targets.push({
      kind: 'probe',
      name: probe.name,
      probe,
      ...iterationCounts(options, parsed, { innerIterations: probe.defaultInnerIterations }),
      focusAreas: probe.focusAreas || [],
      tags: probe.tags || [],
      source: probe.file,
      engines: probe.engines || null,
      gocciaFlags: probe.gocciaFlags || [],
    });
  }

  return targets;
}

function resolveEngines(options) {
  return crossEngine.resolveEngines(options);
}

function expandGocciaEngines(requested, options) {
  return crossEngine.expandGocciaEngines(requested, options);
}

function engineAllowedForTarget(engine, target) {
  return crossEngine.engineAllowedForTarget(engine, target);
}

function runEngineSample({ engine, target, fileName, repetition, position = null, options }) {
  return crossEngine.runEngineSample({
    engine,
    target,
    fileName,
    repetition,
    position,
    options,
    marker: RESULT_MARKER,
    normalizeResult: (parsed) => normalizeAwfyResult(parsed, target),
  });
}

function roundMicros(value) {
  return typeof value === 'number' && Number.isFinite(value) ? Math.round(value * 1000) / 1000 : null;
}

// A sample's timing fields: the steady-state headline, the measured window it
// comes from, the cold first iteration and each warm-up iteration's time.
function normalizeAwfyResult(parsed, target) {
  return {
    durationMicros: parsed?.durationMicros ?? null,
    firstIterationMicros: parsed?.firstIterationMicros ?? null,
    measuredTotalMicros: parsed?.measuredTotalMicros ?? null,
    warmupMicros: Array.isArray(parsed?.warmupMicros) ? parsed.warmupMicros.map(roundMicros) : null,
    checksum: parsed?.checksum ?? null,
    verificationPassed: parsed?.verificationPassed ?? false,
    innerIterations: target.innerIterations,
    warmupIterations: target.warmupIterations,
    measuredIterations: target.measuredIterations,
  };
}

function parseResult(stdout) {
  return crossEngine.parseMarkedResult(stdout, RESULT_MARKER);
}

function classifyProcessOutcome(proc, parsed, stdout, stderr) {
  return crossEngine.classifyProcessOutcome(proc, parsed, stdout, stderr);
}

function median(values) {
  return crossEngine.median(values);
}

function iqrFiltered(values) {
  return crossEngine.iqrFiltered(values);
}

function coefficientOfVariation(values) {
  return crossEngine.coefficientOfVariation(values);
}

function summarizeSamples(samples) {
  return crossEngine.summarizeMetric(samples, 'durationMicros', 'Micros');
}

function checksumAgreement(samples) {
  return crossEngine.checksumAgreement(samples);
}

// The headline summary is of the steady-state time. Each engine's stats also
// carry the median cold first iteration, which no ratio uses.
function buildTargetSummary(samples) {
  const summary = crossEngine.buildMetricTargetSummary(samples, {
    field: 'durationMicros',
    outputPrefix: 'Micros',
    ratioDirection: 'lower-is-better',
  });
  for (const [engine, stats] of Object.entries(summary.engineStats)) {
    const firstIterations = samples
      .filter((sample) => sample.engine === engine && sample.outcome === 'ok' && typeof sample.firstIterationMicros === 'number')
      .map((sample) => sample.firstIterationMicros);
    stats.medianFirstIterationMicros = median(firstIterations);
  }
  return summary;
}

function buildGeomeanRatios(targetReports) {
  return crossEngine.buildGeomeanRatios(targetReports);
}

// A fresh copy of each Goccia binary for the next repetition. The kernel
// places a file's pages when it reads or writes them, and one copy's placement
// can make it run several percent slower or faster than another copy of the
// same bytes (#1917); a new copy per repetition samples placements instead of
// measuring one. The copies of a target stay until it is done
// (releaseBinaryCopies): a copy written over the pages of one just deleted
// would often take the same pages, and the repetitions would alternate between
// two placements.
function refreshBinaryCopies(engines, tempDir, round) {
  for (const engine of engines) {
    if (engine.kind !== 'goccia') continue;
    const copy = path.join(tempDir, `${engine.name}-${round}${path.extname(engine.command)}`);
    fs.copyFileSync(engine.command, copy);
    fs.chmodSync(copy, 0o755);
    engine.copies = (engine.copies || []).concat(copy);
    engine.sampleCommand = copy;
  }
}

function releaseBinaryCopies(engines) {
  for (const engine of engines) {
    for (const copy of engine.copies || []) fs.rmSync(copy, { force: true });
    engine.copies = [];
    engine.sampleCommand = null;
  }
}

function collectMetadata(options, manifest, engines) {
  return {
    driver: {
      version: DRIVER_VERSION,
      script: 'scripts/awfy-driver.js',
    },
    goccia: {
      commit: commandText('git', ['rev-parse', 'HEAD']),
      shortCommit: commandText('git', ['rev-parse', '--short', 'HEAD']),
      status: commandText('git', ['status', '--short']),
      buildMode: 'external-binary',
      fpcVersion: commandText('fpc', ['-iV']),
    },
    protocol: {
      timing: 'warm',
      headline: 'mean of the measured iterations per process; median over processes',
      engineOrder: options.engineOrder,
    },
    platform: {
      os: os.platform(),
      release: os.release(),
      arch: os.arch(),
      cpus: os.cpus().length,
    },
    corpus: {
      awfy: manifest.awfy || null,
    },
    engines: engines.map((engine) => ({
      name: engine.name,
      kind: engine.kind,
      command: engine.command,
      ...(engine.env && Object.keys(engine.env).length > 0 ? { env: engine.env } : {}),
      version: engineVersion(engine),
    })),
    counters: options.counterSetup
      ? {
        available: options.counterSetup.available,
        reason: options.counterSetup.reason,
        events: options.counterSetup.events.map((entry) => entry.event),
      }
      : null,
    options: {
      repetitions: options.repetitions,
      warmup: options.warmup,
      cpu: options.cpu,
      freshCopies: options.freshCopies,
      engineOrder: options.engineOrder,
      engineOrderBase: engines.map((engine) => engine.name),
      timeoutMs: options.timeoutMs,
      profile: options.profile || null,
      profileDir: options.profileDir || null,
    },
  };
}

function commandText(command, args) {
  const proc = spawnSync(command, args, { encoding: 'utf8' });
  if (proc.status !== 0) return '';
  return (proc.stdout || '').trim();
}

function engineVersion(engine) {
  return crossEngine.engineVersion(engine);
}

function listTargets(manifest) {
  const benchmarks = Object.keys(manifest.awfy?.benchmarks || {}).sort();
  const probes = (manifest.diagnosticProbes || []).map((probe) => probe.name).sort();
  console.log('AWFY benchmarks:');
  for (const benchmark of benchmarks) console.log(`  ${benchmark}`);
  console.log('\nDiagnostic probes:');
  for (const probe of probes) console.log(`  ${probe}`);
}

function main(argv = process.argv.slice(2)) {
  const options = parseArgs(argv);
  if (options.help) {
    console.log(usage());
    return 0;
  }

  const manifest = readJSON(options.manifestPath);
  if (options.list) {
    listTargets(manifest);
    return 0;
  }

  const targets = resolveTargets(options, manifest);
  if (targets.length === 0) {
    throw new Error('No targets selected. Use --benchmark, --probe, or --list.');
  }

  const engines = resolveEngines(options);
  if (options.counters) {
    options.counterSetup = crossEngine.probeCounters();
    if (!options.counterSetup.available) {
      console.error(`counters unavailable: ${options.counterSetup.reason}`);
    }
  }
  // Removed when the driver ends, a signal included, unless --keep-temp
  // (scripts/lib/owned-temp-dir.js).
  const temp = makeOwnedTempDir('goccia-awfy-', { keep: options.keepTemp });
  const tempDir = temp.dir;
  if (options.keepTemp) console.error(`keeping generated files in ${tempDir}`);
  options.counterDir = tempDir;
  const targetReports = [];

  try {
    for (const target of targets) {
      const bundle = target.kind === 'awfy'
        ? buildAwfyBundle({
          awfyDir: options.awfyDir,
          benchmarkName: target.name,
          moduleName: target.moduleName,
          innerIterations: target.innerIterations,
          warmupIterations: target.warmupIterations,
          measuredIterations: target.measuredIterations,
        })
        : buildProbeBundle({
          probe: target.probe,
          innerIterations: target.innerIterations,
          warmupIterations: target.warmupIterations,
          measuredIterations: target.measuredIterations,
        });
      const bundleFile = writeBundle(tempDir, target, bundle);
      const samples = [];
      const executionOrder = [];

      const total = options.warmup + options.repetitions;
      for (let round = 0; round < total; round += 1) {
        const warmup = round < options.warmup;
        const repetition = round - options.warmup;
        if (options.freshCopies) refreshBinaryCopies(engines, tempDir, round);
        // The order alternates over every round, warm-up rounds included, so
        // that each round runs the reverse of the one before it. Each target's
        // executionOrder records the recorded rounds' orders.
        const order = crossEngine.engineOrderForRepetition(
          engines.filter((engine) => engineAllowedForTarget(engine, target)),
          round,
          options.engineOrder,
        );
        if (!warmup) executionOrder.push(order.map((engine) => engine.name));
        for (const [position, engine] of order.entries()) {
          const sample = runEngineSample({
            engine,
            target,
            fileName: bundleFile,
            repetition,
            position,
            // A warm-up sample is not recorded, so it writes no profile.
            options: warmup ? { ...options, profile: '' } : options,
          });
          const label = warmup ? `warm-up ${round + 1}/${options.warmup}` : `rep ${repetition + 1}/${options.repetitions}`;
          console.error(`${target.name} ${engine.name} ${label}: ${sample.outcome}${sample.durationMicros ? ` ${sample.durationMicros}us` : ''}${sample.counters ? ` ${sample.counters.instructions} instructions` : ''}`);
          if (!warmup) samples.push(sample);
        }
      }

      if (options.freshCopies) releaseBinaryCopies(engines);
      targetReports.push({
        kind: target.kind,
        name: target.name,
        source: target.source,
        generatedBundle: options.keepTemp ? bundleFile : null,
        focusAreas: target.focusAreas,
        tags: target.tags,
        innerIterations: target.innerIterations,
        warmupIterations: target.warmupIterations,
        measuredIterations: target.measuredIterations,
        executionOrder,
        samples,
        summary: buildTargetSummary(samples),
      });
    }
  } finally {
    if (!options.keepTemp) temp.release();
  }

  const report = {
    schemaVersion: 1,
    generatedAt: new Date().toISOString(),
    metadata: collectMetadata(options, manifest, engines),
    targets: targetReports,
    geomeanRatios: buildGeomeanRatios(targetReports),
  };

  const json = `${JSON.stringify(report, null, 2)}\n`;
  if (options.output) {
    const outputDir = path.dirname(options.output);
    if (outputDir && outputDir !== '.') fs.mkdirSync(outputDir, { recursive: true });
    fs.writeFileSync(options.output, json);
  } else {
    process.stdout.write(json);
  }

  return 0;
}

if (require.main === module) {
  try {
    process.exitCode = main();
  } catch (error) {
    console.error(error.message);
    process.exitCode = 1;
  }
}

module.exports = {
  DRIVER_VERSION,
  RESULT_MARKER,
  buildAwfyBundle,
  buildGeomeanRatios,
  buildProbeBundle,
  classifyProcessOutcome,
  checksumAgreement,
  collectAwfyModules,
  coefficientOfVariation,
  expandGocciaEngines,
  iqrFiltered,
  median,
  normalizeAwfyResult,
  parseArgs,
  parseResult,
  resolveTargets,
  refreshBinaryCopies,
  releaseBinaryCopies,
  summarizeSamples,
  buildTargetSummary,
};
