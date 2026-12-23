#!/usr/bin/env node

const fs = require('fs');
const os = require('os');
const path = require('path');
const { spawnSync } = require('child_process');
const { makeOwnedTempDir } = require('./lib/owned-temp-dir.js');
const { diagnosticText, isMemoryFailure } = require('./lib/process-outcome.js');

const DEFAULT_GOCCIA_FLAGS = [
  '--compat-traditional-for-loop',
  '--compat-while-loops',
  '--compat-for-in-loop',
  '--compat-function',
];

// The Goccia engines a run can name. `goccia` is the default production build
// as it runs with no JIT or optimizer setting (the driver's own GOCCIA_JIT* and
// GOCCIA_OPT* variables are not passed on): on Linux x86-64 that includes the JIT
// (`GOCCIA_JIT` in Goccia.Checks.inc). `goccia-interpreter` is the same binary
// with `GOCCIA_JIT=0`, the bytecode interpreter alone (ADR 0226).
const GOCCIA_ENGINES = ['goccia', 'goccia-interpreter'];
const GOCCIA_ENGINE_ENV = {
  goccia: {},
  'goccia-interpreter': { GOCCIA_JIT: '0' },
};

// With --goccia-baseline or --goccia-candidate, each Goccia engine runs once
// for each binary given: `goccia` as goccia-baseline and goccia-candidate,
// `goccia-interpreter` as goccia-interpreter-baseline and
// goccia-interpreter-candidate.
function expandGocciaEngines(requested, options) {
  const engines = [];
  for (const name of requested) {
    if (GOCCIA_ENGINES.includes(name) && (options.gocciaBaseline || options.gocciaCandidate)) {
      if (options.gocciaBaseline) engines.push(`${name}-baseline`);
      if (options.gocciaCandidate) engines.push(`${name}-candidate`);
    } else {
      engines.push(name);
    }
  }
  return engines;
}

// The Goccia engine a name runs as (`goccia` or `goccia-interpreter`) and the
// binary it takes (`goccia`, `baseline` or `candidate`). Null for any other
// engine.
function gocciaEngineParts(name) {
  for (const base of GOCCIA_ENGINES) {
    if (name === base) return { base, binary: 'goccia' };
    if (name === `${base}-baseline`) return { base, binary: 'baseline' };
    if (name === `${base}-candidate`) return { base, binary: 'candidate' };
  }
  return null;
}

// The name a report or comment shows for a Goccia engine: "Goccia", with
// " main" or " PR" for a baseline or candidate binary and " interpreter" for
// the GOCCIA_JIT=0 engine. Null for any other engine.
function gocciaEngineLabel(name) {
  const parts = gocciaEngineParts(name);
  if (!parts) return null;
  const binary = { goccia: '', baseline: ' main', candidate: ' PR' }[parts.binary];
  return `Goccia${binary}${parts.base === 'goccia-interpreter' ? ' interpreter' : ''}`;
}

// The reference engines a Goccia ratio is taken against, in the order the PR
// comments show them: QuickJS (the main reference),
// the interpreter-class context engines, then the JIT-enabled engines shown
// for scale, Node.js (ADR 0178) and JSC (ADR 0234), and the name each comment
// gives them.
const REFERENCE_ENGINES = ['qjs', 'node-jitless', 'jsc', 'node', 'jsc-jit'];
const REFERENCE_ENGINE_LABELS = {
  qjs: 'QuickJS',
  'node-jitless': 'Node.js --jitless',
  jsc: 'JSC (no JIT)',
  node: 'Node.js',
  'jsc-jit': 'JSC (JIT)',
};

// The engines that run the JavaScriptCore shell: `jsc` with its JIT off and
// `jsc-jit` with it on. Each records the shell's package version.
const JSC_ENGINES = ['jsc', 'jsc-jit'];

// The name a PR comment gives any engine.
function engineLabel(name) {
  return gocciaEngineLabel(name) || REFERENCE_ENGINE_LABELS[name] || name;
}

// Whether an engine name is a Goccia interpreter engine (GOCCIA_JIT=0).
function isGocciaInterpreterEngine(name) {
  return gocciaEngineParts(name)?.base === 'goccia-interpreter';
}

// The engines a run measures when --engines is not given. QuickJS is the main
// reference; `node-jitless` is Node.js with V8's JIT tiers off, an
// interpreter-class context comparator; and `node` is the JIT-enabled outside
// reference (ADR 0178). `jsc` and `jsc-jit` are opt-in, because a local machine
// may have no JavaScriptCore shell.
const DEFAULT_ENGINES = ['goccia', 'qjs', 'node', 'node-jitless'];

// Engine kinds and how each is started. `node-jitless` and `jsc` keep the
// interpreter tier only: V8's Ignition with `--jitless`, and JavaScriptCore's
// LLInt with `--useJIT=false` (the same option as JSC_useJIT=false). `jsc-jit`
// is the same shell with `--useJIT=true`, its default. Each flag is an argument
// rather than an environment variable so that every sample's recorded command
// shows it, and the JSC engines start without the driver's JSC_* options
// (`withoutJscOptions`), so that no inherited JSC_useJIT or tier option such as
// JSC_useFTLJIT changes what the command says.
const NODE_JITLESS_ARGS = ['--jitless'];
const JSC_JITLESS_ARGS = ['--useJIT=false'];
const JSC_JIT_ARGS = ['--useJIT=true'];

// Engine orders within a repetition (ADR 0178). `alternate` runs the given
// order on even repetitions and its reverse on odd ones, so every pair of
// engines swaps places from one repetition to the next; `fixed` runs the given
// order every time.
const ENGINE_ORDERS = ['alternate', 'fixed'];
const DEFAULT_ENGINE_ORDER = 'alternate';

function parseEngineOrder(value) {
  if (!ENGINE_ORDERS.includes(value)) {
    throw new Error(`--engine-order must be one of ${ENGINE_ORDERS.join(', ')}, got ${value}`);
  }
  return value;
}

function engineOrderForRepetition(engines, repetition, mode = DEFAULT_ENGINE_ORDER) {
  if (mode === 'alternate' && repetition % 2 === 1) return [...engines].reverse();
  return engines;
}

// The engines a CI report runs: those its manifest config lists, which add
// JSC with its JIT off to the defaults (ADR 0178), or the defaults when it
// lists none. ADR 0234 adds JSC with its JIT on, for scale.
function ciReportEngines(config) {
  const configured = config?.engines;
  return Array.isArray(configured) && configured.length > 0 ? configured : DEFAULT_ENGINES;
}

// What the PR comments say the two Goccia engines ran.
const GOCCIA_ENGINES_NOTE = 'Goccia is the default build, which on Linux x86-64 runs hot code through its JIT; '
  + 'Goccia interpreter is the same binary run with GOCCIA_JIT=0. ';

// What the PR comments say about the reference engines.
const REFERENCE_ENGINES_NOTE = 'QuickJS is the main reference engine; Node.js --jitless and JSC (no JIT) run without '
  + 'their JITs, Node.js and JSC (JIT) with them. ';

// The protocol checks every CI report makes before it reads any target: the
// repetition count and driver version its manifest names, the alternate engine
// order, GOCCIA_JIT=0 recorded for each Goccia interpreter engine, and, for
// each JSC engine it measured, a recorded JavaScriptCore version. The
// shell comes from a distribution package whose version moves with the runner
// image, so the report must say which one ran (ADR 0178).
function ciProtocolFailures(report, { repetitions, driverVersion }, engines) {
  const failures = [];
  if (report.metadata?.options?.repetitions !== repetitions) {
    failures.push(`expected ${repetitions} repetitions, report recorded ${report.metadata?.options?.repetitions}`);
  }
  if (driverVersion !== undefined && report.metadata?.driver?.version !== driverVersion) {
    failures.push(`expected driver version ${driverVersion}, report recorded ${report.metadata?.driver?.version}`);
  }
  if (report.metadata?.options?.engineOrder !== 'alternate') {
    failures.push(`expected the alternate engine order, report recorded ${report.metadata?.options?.engineOrder}`);
  }
  // An interpreter engine that ran with the JIT allowed would measure the JIT
  // under the interpreter's name.
  for (const name of engines.filter(isGocciaInterpreterEngine)) {
    const entry = (report.metadata?.engines || []).find((engine) => engine.name === name);
    if (entry?.env?.GOCCIA_JIT !== GOCCIA_ENGINE_ENV['goccia-interpreter'].GOCCIA_JIT) {
      failures.push(`${name}: the report does not record GOCCIA_JIT=0 for it`);
    }
  }
  for (const name of JSC_ENGINES.filter((engine) => engines.includes(engine))) {
    const entry = (report.metadata?.engines || []).find((engine) => engine.name === name);
    if (!(entry && typeof entry.version === 'string' && entry.version.trim() !== '')) {
      failures.push(`${name}: the report records no JavaScriptCore version`);
    }
  }
  return failures;
}

function resolveEngines(options) {
  const requested = options.engines || DEFAULT_ENGINES;
  const engines = [];
  const binaries = {
    goccia: { command: options.goccia, commit: options.gocciaCommit, option: '--goccia' },
    baseline: { command: options.gocciaBaseline, commit: options.gocciaBaselineCommit, option: '--goccia-baseline' },
    candidate: { command: options.gocciaCandidate, commit: options.gocciaCandidateCommit, option: '--goccia-candidate' },
  };

  for (const name of expandGocciaEngines(requested, options)) {
    const goccia = gocciaEngineParts(name);
    if (goccia) {
      const binary = binaries[goccia.binary];
      if (!binary.command) throw new Error(`${binary.option} is required for engine ${name}`);
      engines.push({
        name,
        kind: 'goccia',
        command: binary.command,
        env: { ...GOCCIA_ENGINE_ENV[goccia.base] },
        sourceCommit: binary.commit || null,
        baseArgs: DEFAULT_GOCCIA_FLAGS.concat(options.gocciaFlags || []),
      });
    } else if (name === 'qjs') {
      engines.push({ name: 'qjs', kind: 'qjs', command: options.qjs, baseArgs: [] });
    } else if (name === 'node') {
      engines.push({ name: 'node', kind: 'node', command: options.node, baseArgs: [] });
    } else if (name === 'node-jitless') {
      engines.push({ name: 'node-jitless', kind: 'node-jitless', command: options.node, baseArgs: [...NODE_JITLESS_ARGS] });
    } else if (name === 'jsc') {
      engines.push({ name: 'jsc', kind: 'jsc', command: options.jsc || 'jsc', baseArgs: [...JSC_JITLESS_ARGS] });
    } else if (name === 'jsc-jit') {
      engines.push({ name: 'jsc-jit', kind: 'jsc-jit', command: options.jsc || 'jsc', baseArgs: [...JSC_JIT_ARGS] });
    } else {
      throw new Error(`Unknown engine: ${name}`);
    }
  }
  return engines;
}

function commandText(command, args, spawn = spawnSync, extraOptions = {}) {
  const proc = spawn(command, args, { encoding: 'utf8', ...extraOptions });
  if (proc.error || proc.status !== 0) return '';
  return (proc.stdout || proc.stderr || '').trim();
}

const GENERIC_DMI_VALUES = new Set([
  '',
  'default string',
  'none',
  'not applicable',
  'not specified',
  'oem',
  'system manufacturer',
  'system product name',
  'to be filled by o.e.m.',
  'unknown',
]);

const GENERIC_MACHINE_PRODUCTS = new Set([
  ...GENERIC_DMI_VALUES,
  'virtual machine',
]);

function cleanMetadataText(value) {
  if (typeof value !== 'string') return null;
  const cleaned = value.replace(/\s+/g, ' ').trim();
  return cleaned.length > 0 ? cleaned : null;
}

function cleanDmiText(value) {
  const cleaned = cleanMetadataText(value);
  if (!cleaned) return null;
  return GENERIC_DMI_VALUES.has(cleaned.toLowerCase()) ? null : cleaned;
}

function specificMachineProduct(value) {
  const cleaned = cleanMetadataText(value);
  if (!cleaned) return null;
  return GENERIC_MACHINE_PRODUCTS.has(cleaned.toLowerCase()) ? null : cleaned;
}

function parseNonNegativeInt(value) {
  if (typeof value === 'number') {
    return Number.isSafeInteger(value) && value >= 0 ? value : null;
  }
  if (typeof value !== 'string') return null;
  const trimmed = value.trim();
  if (!/^[0-9]+$/.test(trimmed)) return null;
  const parsed = Number.parseInt(trimmed, 10);
  return Number.isSafeInteger(parsed) ? parsed : null;
}

function parseProcCpuinfo(text) {
  const fields = new Map();
  for (const line of String(text || '').split(/\r?\n/)) {
    if (line.trim() === '' && fields.size > 0) break;
    const colon = line.indexOf(':');
    if (colon <= 0) continue;
    const key = line.slice(0, colon).trim().toLowerCase();
    const value = cleanMetadataText(line.slice(colon + 1));
    if (value && !fields.has(key)) fields.set(key, value);
  }
  const processorText = fields.get('processor');
  const nonNumericProcessor = processorText && !/^[0-9]+$/.test(processorText) ? processorText : null;
  return {
    cpuModel: fields.get('model name') || fields.get('hardware') || nonNumericProcessor || null,
    cpuVendor: fields.get('vendor_id') || null,
    cpuFamily: parseNonNegativeInt(fields.get('cpu family')),
    cpuModelId: parseNonNegativeInt(fields.get('model')),
    cpuStepping: parseNonNegativeInt(fields.get('stepping')),
  };
}

function parseLscpu(text) {
  const fields = new Map();
  for (const line of String(text || '').split(/\r?\n/)) {
    const colon = line.indexOf(':');
    if (colon <= 0) continue;
    const key = line.slice(0, colon).trim().toLowerCase();
    const value = cleanMetadataText(line.slice(colon + 1));
    if (value && !fields.has(key)) fields.set(key, value);
  }
  return {
    cpuModel: fields.get('model name') || null,
    cpuVendor: fields.get('vendor id') || null,
    cpuFamily: parseNonNegativeInt(fields.get('cpu family')),
    cpuModelId: parseNonNegativeInt(fields.get('model')),
    cpuStepping: parseNonNegativeInt(fields.get('stepping')),
    hypervisor: fields.get('hypervisor vendor') || null,
  };
}

function detectCloudProvider({ machineVendor, hypervisor, release }) {
  const vendor = String(machineVendor || '');
  const hv = String(hypervisor || '');
  const rel = String(release || '');
  if (/microsoft/i.test(vendor) || /^microsoft$/i.test(hv) || /-azure\b/i.test(rel)) return 'azure';
  if (/amazon/i.test(vendor) || /-aws\b/i.test(rel)) return 'aws';
  if (/google/i.test(vendor) || /-gcp\b/i.test(rel)) return 'gcp';
  return null;
}

function readOptionalText(fileName, readFile) {
  try {
    return readFile(fileName, 'utf8');
  } catch {
    return '';
  }
}

// Hardware and host-class metadata recorded on every benchmark report. Keeps
// hostnames, runner instance names, serial numbers and private paths out of
// reports so the public Performance Barometer can compare runs within the same
// CPU/machine class without exposing machine identity.
function collectPlatformMetadata({
  platform = os.platform(),
  release = os.release(),
  arch = os.arch(),
  cpus = os.cpus(),
  readFile = fs.readFileSync,
  spawn = spawnSync,
} = {}) {
  const cpuList = Array.isArray(cpus) ? cpus : [];
  let cpuModel = cleanMetadataText(cpuList[0]?.model);
  if (cpuModel && cpuModel.toLowerCase() === 'unknown') cpuModel = null;
  let cpuVendor = null;
  let cpuFamily = null;
  let cpuModelId = null;
  let cpuStepping = null;
  let hypervisor = null;
  let machineVendor = null;
  let machineProduct = null;

  if (platform === 'linux') {
    const cpuinfo = parseProcCpuinfo(readOptionalText('/proc/cpuinfo', readFile));
    cpuModel = cpuModel || cpuinfo.cpuModel;
    cpuVendor = cpuinfo.cpuVendor;
    cpuFamily = cpuinfo.cpuFamily;
    cpuModelId = cpuinfo.cpuModelId;
    cpuStepping = cpuinfo.cpuStepping;

    const lscpu = parseLscpu(commandText('lscpu', [], spawn, {
      env: { ...process.env, LC_ALL: 'C' },
    }));
    cpuModel = cpuModel || lscpu.cpuModel;
    cpuVendor = cpuVendor || lscpu.cpuVendor;
    if (cpuFamily === null) cpuFamily = lscpu.cpuFamily;
    if (cpuModelId === null) cpuModelId = lscpu.cpuModelId;
    if (cpuStepping === null) cpuStepping = lscpu.cpuStepping;
    hypervisor = lscpu.hypervisor || cleanMetadataText(readOptionalText('/sys/hypervisor/type', readFile));
    machineVendor = cleanDmiText(readOptionalText('/sys/devices/virtual/dmi/id/sys_vendor', readFile));
    machineProduct = cleanDmiText(readOptionalText('/sys/devices/virtual/dmi/id/product_name', readFile));
  } else if (platform === 'darwin') {
    cpuModel = cpuModel || cleanMetadataText(commandText('sysctl', ['-n', 'machdep.cpu.brand_string'], spawn));
    if (cpuModel && /^apple\b/i.test(cpuModel)) cpuVendor = 'Apple';
  }

  const cloud = detectCloudProvider({ machineVendor, hypervisor, release });
  return {
    os: platform,
    release,
    arch,
    cpus: cpuList.length,
    cpuModel,
    cpuVendor,
    cpuFamily,
    cpuModelId,
    cpuStepping,
    hypervisor,
    machineVendor,
    machineProduct,
    cloud,
  };
}

function platformHardwareSignature(platform) {
  if (!platform || typeof platform !== 'object') return 'unknown';
  const cloud = cleanMetadataText(platform.cloud);
  return JSON.stringify({
    os: cleanMetadataText(platform.os),
    arch: cleanMetadataText(platform.arch),
    cpus: parseNonNegativeInt(platform.cpus),
    cpuModel: cleanMetadataText(platform.cpuModel),
    cpuFamily: parseNonNegativeInt(platform.cpuFamily),
    cpuModelId: parseNonNegativeInt(platform.cpuModelId),
    cloud: cloud ? cloud.toLowerCase() : null,
    machineProduct: specificMachineProduct(platform.machineProduct),
  });
}

function formatCloudHost(platform) {
  const cloud = cleanMetadataText(platform?.cloud)?.toLowerCase() ?? null;
  const product = specificMachineProduct(platform?.machineProduct);
  const cloudLabel = cloud === 'azure' ? 'Azure' : cloud === 'aws' ? 'AWS' : cloud === 'gcp' ? 'GCP' : null;
  if (cloudLabel && product) return `${cloudLabel} ${product}`;
  if (cloudLabel) return cloudLabel;
  if (product) return product;
  return null;
}

// Concise human-readable runner hardware description for PR comments and logs.
function formatPlatformSummary(platform) {
  if (!platform || typeof platform !== 'object') return '';
  if (platform.mixed) {
    const models = Array.isArray(platform.cpuModels)
      ? platform.cpuModels.map(cleanMetadataText).filter(Boolean)
      : [];
    return models.length > 0 ? `mixed runner CPUs (${models.join('; ')})` : 'mixed runner CPUs';
  }
  const cpuModel = cleanMetadataText(platform.cpuModel);
  const details = [];
  const cpus = parseNonNegativeInt(platform.cpus);
  if (cpus !== null && cpus > 0) details.push(`${cpus} vCPU`);
  const osName = cleanMetadataText(platform.os);
  const arch = cleanMetadataText(platform.arch);
  if (osName && arch) details.push(`${osName}/${arch}`);
  const host = formatCloudHost(platform);
  if (host) details.push(host);
  if (cpuModel) return details.length > 0 ? `${cpuModel} (${details.join(', ')})` : cpuModel;
  return details.join(', ');
}

// The JavaScriptCore shell has no version option. The version is the one of
// the package or framework that provides the shell: the Debian package on
// Linux, the system framework's bundle version on macOS, otherwise unknown.
function jscVersion(command, platform = process.platform) {
  let resolved = command;
  if (!command.includes(path.sep)) {
    const located = commandText('sh', ['-c', 'command -v "$1"', 'sh', command]);
    if (!located) return '';
    resolved = located;
  }
  try {
    resolved = fs.realpathSync(resolved);
  } catch {
    return '';
  }
  if (platform === 'darwin') {
    const marker = resolved.indexOf('JavaScriptCore.framework');
    if (marker < 0) return '';
    const plist = path.join(resolved.slice(0, marker), 'JavaScriptCore.framework', 'Resources', 'Info.plist');
    const version = commandText('/usr/libexec/PlistBuddy', ['-c', 'Print :CFBundleVersion', plist]);
    return version ? `JavaScriptCore ${version}` : '';
  }
  const owner = commandText('dpkg-query', ['-S', resolved]).split(/\r?\n/)[0] || '';
  const packageName = owner.includes(':') ? owner.slice(0, owner.lastIndexOf(':')).trim() : '';
  if (!packageName) return '';
  const version = commandText('dpkg-query', ['-W', '-f=${Version}', packageName]);
  return version ? `${packageName} ${version}` : '';
}

// The version string a report records for an engine.
function engineVersion(engine) {
  if (engine.kind === 'node' || engine.kind === 'node-jitless') return commandText(engine.command, ['--version']);
  if (engine.kind === 'qjs') {
    const proc = spawnSync(engine.command, ['-h'], { encoding: 'utf8' });
    return `${proc.stdout || ''}${proc.stderr || ''}`.split(/\r?\n/)[0].trim();
  }
  if (JSC_ENGINES.includes(engine.kind)) return jscVersion(engine.command);
  return commandText(engine.command, ['--version']);
}

function engineAllowedForTarget(engine, target) {
  if (!target.engines) return true;
  return target.engines.includes(engine.name) || target.engines.includes(engine.kind);
}

function profileArgs(options, target, engine, repetition) {
  if (!options.profile || engine.kind !== 'goccia') return [];
  const args = [`--profile=${options.profile}`];
  if (options.profileDir) {
    fs.mkdirSync(options.profileDir, { recursive: true });
    args.push(`--profile-output=${path.join(options.profileDir, `${target.name}-${engine.name}-${repetition}.json`)}`);
  }
  return args;
}

// Hardware counters for Goccia samples (issue #1917). Instructions retired do
// not depend on where the code lands in memory, so they separate work from
// placement; the instruction-cache, iTLB and branch-miss counts show placement.
// Linux perf_event only, counted in user space, five events so that no event
// is multiplexed on a core with six counters (a multiplexed count is scaled
// and stops being exact).
const COUNTER_EVENTS = [
  { key: 'instructions', event: 'instructions:u' },
  { key: 'cycles', event: 'cycles:u' },
  { key: 'branchMisses', event: 'branch-misses:u' },
  { key: 'icacheMisses', event: 'L1-icache-load-misses:u' },
  { key: 'itlbMisses', event: 'iTLB-load-misses:u' },
];
const COUNTER_KEYS = COUNTER_EVENTS.map((entry) => entry.key);

// Parses `perf stat -x,` output: value, unit, event, running time, percentage.
// On a hybrid CPU perf reports an event once per core type, as
// `cpu_core/instructions:u/` and `cpu_atom/instructions:u/`; those lines add
// up to the process's count.
function parsePerfStat(text, events = COUNTER_EVENTS) {
  const byEvent = new Map(events.map((entry) => [entry.event, entry.key]));
  const counters = {};
  let multiplexed = false;
  for (const line of text.split(/\r?\n/)) {
    const fields = line.split(',');
    if (fields.length < 3) continue;
    const name = fields[2].replace(/^[a-z_]+\/(.+)\/$/, '$1');
    const key = byEvent.get(name);
    if (!key) continue;
    const value = Number(fields[0]);
    if (fields[0] === '' || !Number.isFinite(value)) {
      if (!(key in counters)) counters[key] = null;
      continue;
    }
    counters[key] = (typeof counters[key] === 'number' ? counters[key] : 0) + value;
    const percentage = Number(fields[4]);
    if (Number.isFinite(percentage) && percentage < 100) multiplexed = true;
  }
  return { counters, multiplexed };
}

// Whether perf can count the events here, and which of them. Unavailable on
// other systems, without perf, or where perf_event_paranoid forbids it; the
// report records why and the run goes on without counters.
function probeCounters({ perf = 'perf', platform = process.platform, spawn = spawnSync } = {}) {
  if (platform !== 'linux') {
    return { available: false, reason: `hardware counters need Linux perf_event (platform ${platform})`, events: [] };
  }
  const proc = spawn(perf, ['stat', '-x,', '-e', COUNTER_EVENTS.map((entry) => entry.event).join(','), '--', 'timeout', '60', process.execPath, '-e', ''], {
    encoding: 'utf8',
  });
  if (proc.error) {
    return { available: false, reason: `${perf} could not be run (${proc.error.code || proc.error.message})`, events: [] };
  }
  if (proc.status !== 0) {
    // perf's first line is often just `Error:`; the next one says why.
    const message = (proc.stderr || '').split(/\r?\n/).map((line) => line.trim()).filter(Boolean)
      .slice(0, 2).join(' ').slice(0, 240) || `exit ${proc.status}`;
    return { available: false, reason: `${perf} stat failed: ${message}`, events: [] };
  }
  const { counters } = parsePerfStat(proc.stderr || '');
  const events = COUNTER_EVENTS.filter((entry) => typeof counters[entry.key] === 'number');
  if (!events.some((entry) => entry.key === 'instructions')) {
    return { available: false, reason: 'perf cannot count instructions:u here', events: [] };
  }
  return { available: true, reason: null, events, perf };
}

// perf runs the sample as its child and does not end it when it is killed
// itself, so the time limit is enforced under perf by coreutils `timeout`:
// TERM at the limit (exit 124), KILL a second later. Its own few instructions
// are counted with the sample's, the same in every sample.
const KILL_AFTER_MS = 1000;
function counterCommand(command, args, counterSetup, outputFile, timeoutMs) {
  const seconds = Math.max(0.001, timeoutMs / 1000).toFixed(3).replace(/\.?0+$/, '');
  return {
    command: counterSetup.perf || 'perf',
    args: ['stat', '-x,', '-o', outputFile, '-e', counterSetup.events.map((entry) => entry.event).join(','), '--',
      'timeout', `--kill-after=${KILL_AFTER_MS / 1000}`, String(seconds), command, ...args],
  };
}

// The process result of a sample run under perf and `timeout`, as if the
// sample had run alone: `timeout` exits 124 when its TERM stopped the sample,
// and a sample killed by a signal makes them exit 128 + its number. A sample
// that outlived the TERM is killed a second later and exits 137, as one the
// kernel's OOM killer ended does; only the elapsed time tells the two apart.
function uncountedProcess(proc, elapsedMs = 0, timeoutMs = Infinity) {
  if (proc.error || typeof proc.status !== 'number') return proc;
  if (proc.status === 124 || (proc.status === 128 + os.constants.signals.SIGKILL && elapsedMs >= timeoutMs + KILL_AFTER_MS)) {
    return { ...proc, error: Object.assign(new Error('sample timed out'), { code: 'ETIMEDOUT' }) };
  }
  if (proc.status > 128) {
    const signal = Object.entries(os.constants.signals).find(([, number]) => number === proc.status - 128);
    if (signal) return { ...proc, status: null, signal: signal[0] };
  }
  return proc;
}

function readCounters(outputFile, counterSetup) {
  let text = '';
  try {
    text = fs.readFileSync(outputFile, 'utf8');
  } catch {
    return null;
  } finally {
    fs.rmSync(outputFile, { force: true });
  }
  const { counters, multiplexed } = parsePerfStat(text, counterSetup.events);
  if (typeof counters.instructions !== 'number') return null;
  return { ...counters, multiplexed };
}

// Pins a sample to one CPU with taskset (Linux), so that every sample runs on
// the same core.
function pinnedCommand(command, args, cpu) {
  if (cpu === null || cpu === undefined) return { command, args };
  return { command: 'taskset', args: ['-c', String(cpu), command, ...args] };
}

function parseMarkedResult(stdout, marker) {
  const lines = stdout.split(/\r?\n/);
  for (let index = lines.length - 1; index >= 0; index -= 1) {
    if (lines[index].startsWith(marker)) {
      return JSON.parse(lines[index].slice(marker.length));
    }
  }
  return null;
}

function classifyProcessOutcome(proc, parsed, stdout, stderr) {
  if (proc.error && proc.error.code === 'ETIMEDOUT') return 'timeout';
  const text = diagnosticText(stdout, stderr);
  if (isMemoryFailure(proc, text)) return 'oom';
  if (!parsed) return proc.status === 0 ? 'missing-result' : 'crash';
  if (parsed.verificationPassed === false) return 'verification-failed';
  if (proc.status !== 0) return 'crash';
  return 'ok';
}

function withoutTierSettings(environment) {
  return Object.fromEntries(Object.entries(environment).filter(([key]) => !/^GOCCIA_(JIT|OPT)/.test(key)));
}

// The JavaScriptCore shell reads every option from a JSC_<option> variable as
// well as from its arguments.
function withoutJscOptions(environment) {
  return Object.fromEntries(Object.entries(environment).filter(([key]) => !/^JSC_/.test(key)));
}

// The environment a sample runs in, when it is not the driver's own.
function sampleEnvironment(engine) {
  if (engine.kind === 'goccia') return withoutTierSettings(process.env);
  if (JSC_ENGINES.includes(engine.kind)) return withoutJscOptions(process.env);
  return null;
}

// One process sample. `position` is the sample's place in its repetition's
// engine order (0 is first), recorded with the engine's name so that a report
// shows the order every sample ran in.
function runEngineSample({ engine, target, fileName, repetition, position = null, options, marker, normalizeResult }) {
  const args = [];
  if (engine.kind === 'goccia') {
    args.push(fileName, ...engine.baseArgs, ...(target.gocciaFlags || []), ...profileArgs(options, target, engine, repetition));
  } else {
    args.push(...engine.baseArgs, fileName);
  }
  let executable = engine.sampleCommand || engine.command;
  // An engine's environment (GOCCIA_JIT=0 for goccia-interpreter) is set
  // through env(1), so every sample's recorded command shows it.
  const envAssignments = Object.entries(engine.env || {}).map(([key, value]) => `${key}=${value}`);
  if (envAssignments.length > 0) {
    args.unshift(...envAssignments, executable);
    executable = 'env';
  }
  const counting = engine.kind === 'goccia' && options.counterSetup?.available;
  const ownCounterDir = counting && !options.counterDir
    ? makeOwnedTempDir('goccia-counters-')
    : null;
  const counterFile = counting
    ? path.join(options.counterDir || ownCounterDir.dir, `${engine.name}-${repetition}.csv`)
    : null;
  let invocation = counting
    ? counterCommand(executable, args, options.counterSetup, counterFile, options.timeoutMs)
    : { command: executable, args };
  invocation = pinnedCommand(invocation.command, invocation.args, options.cpu);
  const started = Date.now();
  const startedAt = new Date(started).toISOString();
  const env = sampleEnvironment(engine);
  const spawned = spawnSync(invocation.command, invocation.args, {
    encoding: 'utf8',
    // A Goccia engine's JIT and optimizer settings come from the engine
    // alone: GOCCIA_JIT=0 inherited from the driver would make `goccia`
    // measure the interpreter, and GOCCIA_JIT_HOT or GOCCIA_OPT a tuned JIT.
    // Likewise JSC_* options would change a JSC engine's tiers unseen.
    ...(env ? { env } : {}),
    // Under perf, `timeout` ends the sample; this only catches perf itself.
    timeout: counting ? options.timeoutMs + 5000 : options.timeoutMs,
    maxBuffer: 16 * 1024 * 1024,
  });
  const proc = counting ? uncountedProcess(spawned, Date.now() - started, options.timeoutMs) : spawned;
  const stdout = proc.stdout || '';
  const stderr = proc.stderr || '';
  const parsed = parseMarkedResult(stdout, marker);
  const outcome = classifyProcessOutcome(proc, parsed, stdout, stderr);
  const counters = counting ? readCounters(counterFile, options.counterSetup) : null;
  if (ownCounterDir) ownCounterDir.release();
  return {
    engine: engine.name,
    repetition,
    position,
    startedAt,
    outcome,
    ...(normalizeResult(parsed, target)),
    ...(counting ? { counters } : {}),
    exitCode: proc.status,
    signal: proc.signal || null,
    command: [invocation.command, ...invocation.args],
    stdout: outcome === 'ok' ? '' : stdout.slice(0, 4000),
    stderr: outcome === 'ok' ? '' : stderr.slice(0, 4000),
  };
}

function median(values) {
  if (values.length === 0) return null;
  const sorted = [...values].sort((a, b) => a - b);
  const middle = Math.floor(sorted.length / 2);
  return sorted.length % 2 === 1 ? sorted[middle] : (sorted[middle - 1] + sorted[middle]) / 2;
}

function iqrFiltered(values) {
  if (values.length < 4) return [...values];
  const sorted = [...values].sort((a, b) => a - b);
  const firstQuartile = sorted[Math.floor(sorted.length / 4)];
  const thirdQuartile = sorted[Math.floor((sorted.length * 3) / 4)];
  const interquartileRange = thirdQuartile - firstQuartile;
  if (interquartileRange <= 0) return sorted;
  const lower = firstQuartile - 1.5 * interquartileRange;
  const upper = thirdQuartile + 1.5 * interquartileRange;
  return sorted.filter((value) => value >= lower && value <= upper);
}

function coefficientOfVariation(values) {
  if (values.length === 0) return null;
  const mean = values.reduce((sum, value) => sum + value, 0) / values.length;
  if (mean === 0) return null;
  const variance = values.reduce((sum, value) => sum + ((value - mean) * (value - mean)), 0) / values.length;
  return (Math.sqrt(variance) / mean) * 100;
}

function outcomeCounts(samples) {
  return {
    ok: samples.filter((sample) => sample.outcome === 'ok').length,
    timeout: samples.filter((sample) => sample.outcome === 'timeout').length,
    crash: samples.filter((sample) => sample.outcome === 'crash').length,
    oom: samples.filter((sample) => sample.outcome === 'oom').length,
    verificationFailed: samples.filter((sample) => sample.outcome === 'verification-failed').length,
    missingResult: samples.filter((sample) => sample.outcome === 'missing-result').length,
  };
}

function summarizeMetric(samples, field, outputPrefix) {
  const values = samples
    .filter((sample) => sample.outcome === 'ok' && typeof sample[field] === 'number' && sample[field] >= 0)
    .map((sample) => sample[field]);
  const filtered = iqrFiltered(values);
  return {
    ...outcomeCounts(samples),
    rawCount: values.length,
    [`median${outputPrefix}`]: median(values),
    [`iqrMedian${outputPrefix}`]: median(filtered),
    [`min${outputPrefix}`]: values.length ? Math.min(...values) : null,
    [`max${outputPrefix}`]: values.length ? Math.max(...values) : null,
    coefficientOfVariation: coefficientOfVariation(values),
  };
}

function checksumAgreement(samples) {
  const checkedSamples = samples
    .filter((sample) => sample.outcome === 'ok')
    .map((sample) => sample.checksum)
    .filter((checksum) => checksum !== null && checksum !== undefined);
  const checksums = new Set(checkedSamples);
  return {
    available: checkedSamples.length > 0,
    checkedSampleCount: checkedSamples.length,
    ok: checkedSamples.length > 0 ? checksums.size <= 1 : null,
    checksums: [...checksums].sort(),
  };
}

function buildMetricTargetSummary(samples, { field, outputPrefix, ratioDirection }) {
  const byEngine = new Map();
  for (const sample of samples) {
    if (!byEngine.has(sample.engine)) byEngine.set(sample.engine, []);
    byEngine.get(sample.engine).push(sample);
  }
  const engineStats = {};
  for (const [engine, engineSamples] of byEngine.entries()) {
    engineStats[engine] = summarizeMetric(engineSamples, field, outputPrefix);
    const counters = summarizeCounters(engineSamples);
    if (counters) engineStats[engine].counters = counters;
  }
  const medianField = `median${outputPrefix}`;
  const ratios = {};
  const engines = Object.keys(engineStats);
  for (const left of engines) {
    for (const right of engines) {
      if (left === right) continue;
      const leftMedian = engineStats[left][medianField];
      const rightMedian = engineStats[right][medianField];
      if (leftMedian && rightMedian) {
        ratios[`${left}_over_${right}`] = ratioDirection === 'higher-is-better'
          ? rightMedian / leftMedian
          : leftMedian / rightMedian;
      }
    }
  }
  const counterRatios = {};
  for (const left of engines) {
    for (const right of engines) {
      if (left === right) continue;
      const leftCounters = engineStats[left].counters;
      const rightCounters = engineStats[right].counters;
      if (!leftCounters || !rightCounters) continue;
      const pair = {};
      for (const key of COUNTER_KEYS) {
        const leftValue = leftCounters[key]?.median;
        const rightValue = rightCounters[key]?.median;
        if (typeof leftValue === 'number' && typeof rightValue === 'number' && rightValue > 0) {
          pair[key] = leftValue / rightValue;
        }
      }
      if (Object.keys(pair).length > 0) counterRatios[`${left}_over_${right}`] = pair;
    }
  }
  const summary = { checksumAgreement: checksumAgreement(samples), engineStats, ratios };
  if (Object.keys(counterRatios).length > 0) summary.counterRatios = counterRatios;
  return summary;
}

// Per-counter median, min and max over an engine's ok samples that carry
// counters. Null when none does.
function summarizeCounters(samples) {
  const counted = samples.filter((sample) => sample.outcome === 'ok' && sample.counters);
  if (counted.length === 0) return null;
  const result = { rawCount: counted.length, multiplexed: counted.some((sample) => sample.counters.multiplexed) };
  for (const key of COUNTER_KEYS) {
    const values = counted.map((sample) => sample.counters[key]).filter((value) => typeof value === 'number');
    if (values.length === 0) continue;
    result[key] = { median: median(values), min: Math.min(...values), max: Math.max(...values) };
  }
  return result;
}

function buildGeomeanRatios(targetReports) {
  const buckets = new Map();
  for (const target of targetReports) {
    for (const [pair, ratio] of Object.entries(target.summary.ratios)) {
      if (!Number.isFinite(ratio) || ratio <= 0) continue;
      if (!buckets.has(pair)) buckets.set(pair, []);
      buckets.get(pair).push(Math.log(ratio));
    }
  }
  const result = {};
  for (const [pair, logs] of buckets.entries()) {
    result[pair] = Math.exp(logs.reduce((sum, value) => sum + value, 0) / logs.length);
  }
  return result;
}

module.exports = {
  collectPlatformMetadata,
  detectCloudProvider,
  formatPlatformSummary,
  parseLscpu,
  parseProcCpuinfo,
  platformHardwareSignature,
  specificMachineProduct,
  ciProtocolFailures,
  ciReportEngines,
  COUNTER_EVENTS,
  COUNTER_KEYS,
  DEFAULT_ENGINE_ORDER,
  DEFAULT_ENGINES,
  DEFAULT_GOCCIA_FLAGS,
  ENGINE_ORDERS,
  GOCCIA_ENGINES,
  GOCCIA_ENGINES_NOTE,
  REFERENCE_ENGINES_NOTE,
  REFERENCE_ENGINES,
  engineLabel,
  gocciaEngineLabel,
  gocciaEngineParts,
  isGocciaInterpreterEngine,
  JSC_ENGINES,
  JSC_JIT_ARGS,
  JSC_JITLESS_ARGS,
  NODE_JITLESS_ARGS,
  engineOrderForRepetition,
  engineVersion,
  jscVersion,
  parseEngineOrder,
  buildGeomeanRatios,
  buildMetricTargetSummary,
  checksumAgreement,
  classifyProcessOutcome,
  coefficientOfVariation,
  engineAllowedForTarget,
  expandGocciaEngines,
  iqrFiltered,
  median,
  parseMarkedResult,
  counterCommand,
  parsePerfStat,
  probeCounters,
  resolveEngines,
  runEngineSample,
  summarizeCounters,
  summarizeMetric,
  uncountedProcess,
};
