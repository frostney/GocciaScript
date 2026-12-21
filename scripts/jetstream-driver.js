#!/usr/bin/env node

const fs = require('fs');
const path = require('path');
const { spawnSync } = require('child_process');
const { makeOwnedTempDir } = require('./lib/owned-temp-dir.js');
const {
  DEFAULT_ENGINE_ORDER,
  buildGeomeanRatios,
  buildMetricTargetSummary,
  collectPlatformMetadata,
  engineAllowedForTarget,
  engineOrderForRepetition,
  engineVersion,
  parseEngineOrder,
  resolveEngines,
  runEngineSample,
} = require('./cross-engine-report.js');

// Version 2 alternates the engine order from one repetition to the next and
// records each sample's place in it (ADR 0178). Version 1 ran Goccia first in
// every repetition.
const DRIVER_VERSION = 2;
const RESULT_MARKER = 'GOCCIA_JETSTREAM_RESULT ';
const DEFAULT_MANIFEST = path.join('perf', 'jetstream', 'manifest.json');
const DEFAULT_TIMEOUT_MS = 300000;
const DEFAULT_REPETITIONS = 3;
const JETSTREAM_GOCCIA_FLAGS = [
  '--compat-var',
  '--compat-loose-equality',
  '--compat-non-strict-mode',
  '--compat-asi',
  '--compat-label',
  '--compat-arguments-object',
];

function usage() {
  return [
    'Usage: node scripts/jetstream-driver.js [options]',
    '',
    'Targets:',
    '  --benchmark <name>           Run a pinned JetStream 3 workload; repeatable',
    '  --list                       List pinned JetStream workloads',
    '',
    'Inputs and engines:',
    '  --jetstream-dir <path>       Path to the pinned WebKit/JetStream checkout',
    '  --manifest <path>            Manifest path (default: perf/jetstream/manifest.json)',
    '  --engines <csv>              Engines and their order (default: goccia,qjs,node,node-jitless);',
    '                               kinds: goccia, goccia-interpreter (the Goccia binary with',
    '                               GOCCIA_JIT=0), qjs, node, node-jitless, jsc, jsc-jit',
    '  --goccia <path>              GocciaRunner path (default: build/GocciaRunner)',
    '  --goccia-baseline <path>     Optional baseline Goccia binary, interleaved as goccia-baseline',
    '                               (and goccia-interpreter-baseline when goccia-interpreter runs)',
    '  --goccia-candidate <path>    Optional candidate Goccia binary, interleaved as goccia-candidate',
    '                               (and goccia-interpreter-candidate when goccia-interpreter runs)',
    '  --goccia-commit <sha>         Source revision for the Goccia binary',
    '  --goccia-baseline-commit <sha> Source revision for the baseline binary',
    '  --goccia-candidate-commit <sha> Source revision for the candidate binary',
    '  --qjs <path>                 QuickJS shell path (default: qjs)',
    '  --node <path>                Node.js path for node and node-jitless (default: current node)',
    '  --jsc <path>                 JavaScriptCore shell path for jsc (--useJIT=false) and jsc-jit (default: jsc)',
    '  --goccia-flag <flag>         Extra Goccia flag; repeatable',
    '',
    'Measurement:',
    '  --repetitions <n>            Process samples per engine/workload (default: 3)',
    '  --iterations <n>             Override upstream iteration count for diagnostics',
    '  --cpu <n>                    Pin every sample to CPU n with taskset (Linux)',
    '  --engine-order <mode>        alternate (default): reverse the engine order on every other',
    '                               repetition; fixed: the --engines order in every repetition',
    '  --timeout-ms <n>             Per-sample timeout (default: 300000)',
    '  --output <path>              Write normalized JSON report',
    '  --keep-temp                  Keep generated shell bundles',
  ].join('\n');
}

function parsePositiveInteger(value, optionName) {
  const parsed = Number.parseInt(value, 10);
  if (!Number.isSafeInteger(parsed) || parsed < 1) {
    throw new Error(`${optionName} must be a positive integer, got ${value}`);
  }
  return parsed;
}

function parseNonNegativeInteger(value, optionName) {
  const parsed = Number.parseInt(value, 10);
  if (!/^[0-9]+$/.test(String(value)) || !Number.isSafeInteger(parsed)) {
    throw new Error(`${optionName} must be a non-negative integer, got ${value}`);
  }
  return parsed;
}

function parseArgs(argv) {
  const options = {
    manifestPath: DEFAULT_MANIFEST,
    jetStreamDir: '',
    benchmarks: [],
    engines: null,
    goccia: path.join('build', 'GocciaRunner'),
    gocciaBaseline: '',
    gocciaCandidate: '',
    gocciaCommit: '',
    gocciaBaselineCommit: '',
    gocciaCandidateCommit: '',
    qjs: 'qjs',
    node: process.execPath,
    jsc: 'jsc',
    engineOrder: DEFAULT_ENGINE_ORDER,
    gocciaFlags: [...JETSTREAM_GOCCIA_FLAGS],
    repetitions: DEFAULT_REPETITIONS,
    iterations: null,
    cpu: null,
    timeoutMs: DEFAULT_TIMEOUT_MS,
    output: '',
    profile: '',
    profileDir: '',
    keepTemp: false,
    list: false,
  };
  for (let index = 0; index < argv.length; index += 1) {
    const arg = argv[index];
    const nextValue = () => {
      if (arg.includes('=')) return arg.slice(arg.indexOf('=') + 1);
      index += 1;
      if (index >= argv.length) throw new Error(`Missing value for ${arg}`);
      return argv[index];
    };
    if (arg === '--help' || arg === '-h') options.help = true;
    else if (arg === '--list') options.list = true;
    else if (arg === '--keep-temp') options.keepTemp = true;
    else if (arg === '--manifest' || arg.startsWith('--manifest=')) options.manifestPath = nextValue();
    else if (arg === '--jetstream-dir' || arg.startsWith('--jetstream-dir=')) options.jetStreamDir = nextValue();
    else if (arg === '--benchmark' || arg.startsWith('--benchmark=')) options.benchmarks.push(nextValue());
    else if (arg === '--engines' || arg.startsWith('--engines=')) options.engines = nextValue().split(',').map((value) => value.trim()).filter(Boolean);
    else if (arg === '--goccia' || arg.startsWith('--goccia=')) options.goccia = nextValue();
    else if (arg === '--goccia-baseline' || arg.startsWith('--goccia-baseline=')) options.gocciaBaseline = nextValue();
    else if (arg === '--goccia-candidate' || arg.startsWith('--goccia-candidate=')) options.gocciaCandidate = nextValue();
    else if (arg === '--goccia-commit' || arg.startsWith('--goccia-commit=')) options.gocciaCommit = nextValue();
    else if (arg === '--goccia-baseline-commit' || arg.startsWith('--goccia-baseline-commit=')) options.gocciaBaselineCommit = nextValue();
    else if (arg === '--goccia-candidate-commit' || arg.startsWith('--goccia-candidate-commit=')) options.gocciaCandidateCommit = nextValue();
    else if (arg === '--qjs' || arg.startsWith('--qjs=')) options.qjs = nextValue();
    else if (arg === '--node' || arg.startsWith('--node=')) options.node = nextValue();
    else if (arg === '--jsc' || arg.startsWith('--jsc=')) options.jsc = nextValue();
    else if (arg === '--engine-order' || arg.startsWith('--engine-order=')) options.engineOrder = parseEngineOrder(nextValue());
    else if (arg === '--goccia-flag' || arg.startsWith('--goccia-flag=')) options.gocciaFlags.push(nextValue());
    else if (arg === '--repetitions' || arg.startsWith('--repetitions=')) options.repetitions = parsePositiveInteger(nextValue(), '--repetitions');
    else if (arg === '--iterations' || arg.startsWith('--iterations=')) options.iterations = parsePositiveInteger(nextValue(), '--iterations');
    else if (arg === '--cpu' || arg.startsWith('--cpu=')) options.cpu = parseNonNegativeInteger(nextValue(), '--cpu');
    else if (arg === '--timeout-ms' || arg.startsWith('--timeout-ms=')) options.timeoutMs = parsePositiveInteger(nextValue(), '--timeout-ms');
    else if (arg === '--output' || arg.startsWith('--output=')) options.output = nextValue();
    else throw new Error(`Unknown option: ${arg}`);
  }
  return options;
}

function readManifest(fileName) {
  return JSON.parse(fs.readFileSync(fileName, 'utf8'));
}

function deterministicRandomSource() {
  return `
(() => {
  const initialSeed = 49734321;
  let seed = initialSeed;
  Math.random = () => {
    seed = ((seed + 0x7ed55d16) + (seed << 12)) & 0xffffffff;
    seed = ((seed ^ 0xc761c23c) ^ (seed >>> 19)) & 0xffffffff;
    seed = ((seed + 0x165667b1) + (seed << 5)) & 0xffffffff;
    seed = ((seed + 0xd3a2646c) ^ (seed << 9)) & 0xffffffff;
    seed = ((seed + 0xfd7046c5) + (seed << 3)) & 0xffffffff;
    seed = ((seed ^ 0xb55a4f09) ^ (seed >>> 16)) & 0xffffffff;
    return (seed >>> 0) / 0x100000000;
  };
  Math.random.__resetSeed = () => { seed = initialSeed; };
})();`;
}

function buildJetStreamBundle({ jetStreamDir, name, benchmark }) {
  const config = {
    name,
    iterations: benchmark.iterations,
    worstCaseCount: benchmark.worstCaseCount,
    deterministicRandom: Boolean(benchmark.deterministicRandom),
  };
  const chunks = [
    `const __jetStreamConfig = ${JSON.stringify(config)};`,
    // Milliseconds. The JavaScriptCore shell coarsens performance.now() to 20
    // microseconds, so its own preciseTime() (seconds) is read where it exists.
    'const __jetStreamNow = () => (typeof preciseTime === "function" ? preciseTime() * 1000 : typeof performance !== "undefined" && performance.now ? performance.now() : Date.now());',
    // The JavaScriptCore shell has print but no console.
    'const __jetStreamLog = typeof console !== "undefined" && console && typeof console.log === "function" ? (text) => console.log(text) : (text) => print(text);',
  ];
  if (config.deterministicRandom) chunks.push(deterministicRandomSource());
  for (const relativeFile of benchmark.files) {
    const fileName = path.join(jetStreamDir, relativeFile);
    chunks.push(`// Upstream JetStream 3: ${relativeFile}\n${fs.readFileSync(fileName, 'utf8')}`);
  }
  chunks.push(`
const __benchmark = new Benchmark();
const __times = [];
for (let index = 0; index < __jetStreamConfig.iterations; index += 1) {
  if (__jetStreamConfig.deterministicRandom) Math.random.__resetSeed();
  if (__benchmark.prepareForNextIteration) __benchmark.prepareForNextIteration();
  const started = __jetStreamNow();
  __benchmark.runIteration(index);
  __times.push(Math.max(1, __jetStreamNow() - started));
}
const __hasExplicitValidation = typeof __benchmark.validate === "function";
if (__hasExplicitValidation) __benchmark.validate(__jetStreamConfig.iterations);
const __firstTime = __times[0];
const __remaining = __times.slice(1).sort((left, right) => right - left);
const __mean = (values) => values.reduce((sum, value) => sum + value, 0) / values.length;
const __toScore = (time) => 5000 / Math.max(time, 1);
const __subScores = { First: __toScore(__firstTime) };
if (__jetStreamConfig.worstCaseCount > 0 && __remaining.length > 0) {
  __subScores.Worst = __toScore(__mean(__remaining.slice(0, __jetStreamConfig.worstCaseCount)));
}
if (__jetStreamConfig.iterations > 1) __subScores.Average = __toScore(__mean(__remaining));
const __scoreValues = Object.values(__subScores);
const __score = __scoreValues.reduce((product, value) => product * value, 1) ** (1 / __scoreValues.length);
const __result = {
  kind: "jetstream",
  name: __jetStreamConfig.name,
  score: __score,
  subScores: __subScores,
  checksum: __hasExplicitValidation ? "validated" : null,
  verificationPassed: __hasExplicitValidation ? true : null,
  verificationKind: __hasExplicitValidation ? "explicit" : "execution-only",
  iterations: __jetStreamConfig.iterations,
};
__jetStreamLog(${JSON.stringify(RESULT_MARKER)} + JSON.stringify(__result));
`);
  return `${chunks.join('\n\n')}\n`;
}

function resolveTargets(options, manifest) {
  const benchmarkMap = manifest.jetStream?.benchmarks || {};
  return options.benchmarks.map((name) => {
    const benchmark = benchmarkMap[name];
    if (!benchmark) throw new Error(`Unknown JetStream benchmark: ${name}`);
    if (!options.jetStreamDir) throw new Error('--jetstream-dir is required when --benchmark is used');
    return {
      kind: 'jetstream',
      name,
      benchmark: options.iterations ? { ...benchmark, iterations: options.iterations } : benchmark,
      focusAreas: benchmark.focusAreas || [],
      tags: ['jetstream', ...(benchmark.focusAreas || [])],
      source: benchmark.files.map((file) => `${options.jetStreamDir}/${file}`),
    };
  });
}

function normalizeJetStreamResult(parsed, target) {
  return {
    score: parsed?.score ?? null,
    subScores: parsed?.subScores ?? null,
    checksum: parsed?.checksum ?? null,
    verificationPassed: parsed?.verificationPassed === undefined ? false : parsed.verificationPassed,
    verificationKind: parsed?.verificationKind ?? 'unknown',
    iterations: target.benchmark.iterations,
  };
}

function commandText(command, args) {
  const proc = spawnSync(command, args, { encoding: 'utf8' });
  return proc.status === 0 ? (proc.stdout || proc.stderr || '').trim() : '';
}

function collectMetadata(options, manifest, engines) {
  return {
    driver: { version: DRIVER_VERSION, script: 'scripts/jetstream-driver.js' },
    goccia: {
      checkoutCommit: commandText('git', ['rev-parse', 'HEAD']),
      checkoutShortCommit: commandText('git', ['rev-parse', '--short', 'HEAD']),
      status: commandText('git', ['status', '--short']),
      buildMode: 'external-binary',
      fpcVersion: commandText('fpc', ['-iV']),
    },
    platform: collectPlatformMetadata(),
    corpus: { jetStream: manifest.jetStream || null },
    engines: engines.map((engine) => ({
      name: engine.name,
      kind: engine.kind,
      command: engine.command,
      ...(engine.env && Object.keys(engine.env).length > 0 ? { env: engine.env } : {}),
      version: engineVersion(engine),
      sourceCommit: engine.sourceCommit,
    })),
    protocol: { engineOrder: options.engineOrder },
    options: {
      repetitions: options.repetitions,
      cpu: options.cpu,
      timeoutMs: options.timeoutMs,
      engineOrder: options.engineOrder,
      engineOrderBase: engines.map((engine) => engine.name),
    },
  };
}

// The engine order of each repetition, read back from the samples' recorded
// positions, so that a checkpointed report shows the order of the samples it
// holds.
function executionOrderFromSamples(samples) {
  const byRepetition = new Map();
  for (const sample of samples) {
    if (!byRepetition.has(sample.repetition)) byRepetition.set(sample.repetition, []);
    byRepetition.get(sample.repetition).push(sample);
  }
  return [...byRepetition.keys()].sort((left, right) => left - right).map((repetition) => byRepetition.get(repetition)
    .slice()
    .sort((left, right) => (left.position ?? 0) - (right.position ?? 0))
    .map((sample) => sample.engine));
}

function buildTargetReport(target, samples, generatedBundle = null) {
  return {
    kind: target.kind,
    name: target.name,
    source: target.source,
    generatedBundle,
    focusAreas: target.focusAreas,
    tags: target.tags,
    iterations: target.benchmark.iterations,
    executionOrder: executionOrderFromSamples(samples),
    samples,
    summary: buildMetricTargetSummary(samples, {
      field: 'score',
      outputPrefix: 'Score',
      ratioDirection: 'higher-is-better',
    }),
  };
}

function buildReport(metadata, targetReports) {
  return {
    schemaVersion: 1,
    generatedAt: new Date().toISOString(),
    metadata,
    targets: targetReports,
    geomeanRatios: buildGeomeanRatios(targetReports),
  };
}

function writeReport(fileName, report) {
  const outputDirectory = path.dirname(fileName);
  if (outputDirectory && outputDirectory !== '.') fs.mkdirSync(outputDirectory, { recursive: true });
  const temporaryFile = `${fileName}.tmp`;
  fs.writeFileSync(temporaryFile, `${JSON.stringify(report, null, 2)}\n`);
  fs.renameSync(temporaryFile, fileName);
}

function main(argv = process.argv.slice(2)) {
  const options = parseArgs(argv);
  if (options.help) {
    console.log(usage());
    return 0;
  }
  const manifest = readManifest(options.manifestPath);
  if (options.list) {
    for (const name of Object.keys(manifest.jetStream?.benchmarks || {}).sort()) console.log(name);
    return 0;
  }
  const targets = resolveTargets(options, manifest);
  if (targets.length === 0) throw new Error('No targets selected. Use --benchmark or --list.');
  const engines = resolveEngines(options);
  const metadata = collectMetadata(options, manifest, engines);
  // Removed when the driver ends, a signal included, unless --keep-temp
  // (scripts/lib/owned-temp-dir.js).
  const temporary = makeOwnedTempDir('goccia-jetstream-', { keep: options.keepTemp });
  const temporaryDirectory = temporary.dir;
  if (options.keepTemp) console.error(`keeping generated files in ${temporaryDirectory}`);
  const targetReports = [];
  try {
    for (const target of targets) {
      const bundle = buildJetStreamBundle({
        jetStreamDir: options.jetStreamDir,
        name: target.name,
        benchmark: target.benchmark,
      });
      const bundleFile = path.join(temporaryDirectory, `jetstream-${target.name}.js`);
      fs.writeFileSync(bundleFile, bundle);
      const samples = [];
      const generatedBundle = options.keepTemp ? bundleFile : null;
      if (options.output) {
        writeReport(options.output, buildReport(metadata, [
          ...targetReports,
          buildTargetReport(target, samples, generatedBundle),
        ]));
      }
      for (let repetition = 0; repetition < options.repetitions; repetition += 1) {
        const order = engineOrderForRepetition(
          engines.filter((engine) => engineAllowedForTarget(engine, target)),
          repetition,
          options.engineOrder,
        );
        for (const [position, engine] of order.entries()) {
          const sample = runEngineSample({
            engine,
            target,
            fileName: bundleFile,
            repetition,
            position,
            options,
            marker: RESULT_MARKER,
            normalizeResult: normalizeJetStreamResult,
          });
          samples.push(sample);
          console.error(`${target.name} ${engine.name} rep ${repetition + 1}/${options.repetitions}: ${sample.outcome}${sample.score ? ` ${sample.score.toFixed(2)} pts` : ''}`);
          if (options.output) {
            writeReport(options.output, buildReport(metadata, [
              ...targetReports,
              buildTargetReport(target, samples, generatedBundle),
            ]));
          }
        }
      }
      targetReports.push(buildTargetReport(target, samples, generatedBundle));
    }
  } finally {
    if (!options.keepTemp) temporary.release();
  }
  const report = buildReport(metadata, targetReports);
  if (options.output) writeReport(options.output, report);
  else process.stdout.write(`${JSON.stringify(report, null, 2)}\n`);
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
  executionOrderFromSamples,
  buildReport,
  buildJetStreamBundle,
  buildTargetReport,
  normalizeJetStreamResult,
  parseArgs,
  resolveTargets,
  writeReport,
};
