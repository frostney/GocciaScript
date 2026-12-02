#!/usr/bin/env node

// Builds the PR "Benchmark Results" comment by comparing the PR build against a
// `main` build measured **on the same runner** in the same job, file by file,
// the two interleaved over several runs (scripts/benchmark-ab.js, ADR 0240).
//
// Why this module exists: the comparison used to read a `main` baseline from the
// Actions cache, written by a *different* job on a *different* GitHub-hosted
// runner at a *different* time. Cross-runner/cross-time variance dwarfs each
// run's own min/max spread, so the range-overlap classifier flipped large
// numbers of benchmarks to improved/regressed even when the diff could not have
// affected them (issue #815). Feeding the classifier two same-runner runs makes
// the systematic offset cancel; the range-overlap rule then only sees within-run
// noise, which it is designed for. See docs/adr/0076.
//
// Each benchmark's range is the spread between whole runs of its file (its
// slowest and fastest run), not between the rounds of one run, which sat within
// about 0.5% of each other while whole runs moved by several percent (ADR 0240).
// This module exists so that logic is a single tested unit instead of ~200
// lines embedded in workflow YAML.

const { median } = require('./cross-engine-report.js');

const fmtOps = (n) => Math.round(n).toString().replace(/\B(?=(\d{3})+(?!\d))/g, ',');

const fmtPercent = (change) => {
  if (change == null) return 'N/A';
  return `${change >= 0 ? '+' : ''}${change.toFixed(1)}%`;
};

const fmtAvg = (changes) => {
  if (changes.length === 0) return '';
  const avg = changes.reduce((a, b) => a + b, 0) / changes.length;
  return `avg ${fmtPercent(avg)}`;
};

const fmtDelta = (classification, change, floor) => {
  if (change == null) return classification === 'new' ? '🆕' : 'N/A';
  if (classification === 'improved') return `🟢 ${fmtPercent(change)}`;
  if (classification === 'regressed') return `🔴 ${fmtPercent(change)}`;
  if (classification === 'unchanged') return `~ ${fmtPercent(change)} (noise ±${floor.toFixed(1)}%)`;
  return '🆕';
};

const fmtRange = (entry) => {
  if (!entry) return '—';
  if (entry.minOpsPerSec === entry.maxOpsPerSec) return fmtOps(entry.opsPerSec);
  return `${fmtOps(entry.minOpsPerSec)}..${fmtOps(entry.maxOpsPerSec)}`;
};

const fmtBenchmark = (entry) => {
  if (!entry) return '—';
  if (entry.minOpsPerSec === entry.maxOpsPerSec) return `${fmtOps(entry.opsPerSec)} ops/sec`;
  return `${fmtOps(entry.opsPerSec)} ops/sec [${fmtRange(entry)}]`;
};

const fmtCell = (baseEntry, currentEntry) => {
  if (baseEntry) return `${fmtBenchmark(baseEntry)} → ${fmtBenchmark(currentEntry)}`;
  return fmtBenchmark(currentEntry);
};

const normalizeBenchmark = (benchmark) => ({
  opsPerSec: benchmark.opsPerSec,
  minOpsPerSec: benchmark.minOpsPerSec ?? benchmark.opsPerSec,
  maxOpsPerSec: benchmark.maxOpsPerSec ?? benchmark.opsPerSec,
  variancePercentage: benchmark.variancePercentage ?? 0,
});

// null unless both sides measured a positive, finite throughput.
const calculateChange = (baseEntry, currentEntry) => {
  const measured = (entry) => entry && Number.isFinite(entry.opsPerSec) && entry.opsPerSec > 0;
  if (!measured(baseEntry) || !measured(currentEntry)) return null;
  return ((currentEntry.opsPerSec - baseEntry.opsPerSec) / baseEntry.opsPerSec) * 100;
};

// A run-to-run range as a percentage of its median.
const relativeRange = (entry) => (entry.opsPerSec > 0 ? ((entry.maxOpsPerSec - entry.minOpsPerSec) / entry.opsPerSec) * 100 : 0);

// A benchmark's noise floor, measured on it in this run: the wider of main's and
// the PR's run-to-run ranges, as a percentage of the median.
const noiseFloor = (baseEntry, currentEntry) => Math.max(relativeRange(baseEntry), relativeRange(currentEntry));

// A change is marked only when every PR run sits above (improved) or below
// (regressed) every main run AND the medians differ by more than the
// benchmark's noise floor. Anything else is unchanged noise. On a no-op change
// with five runs a side this marked 0 of 455 benchmarks, and range overlap alone
// 3 (ADR 0240).
const classify = (baseEntry, currentEntry) => {
  if (!baseEntry) return 'new';
  const change = calculateChange(baseEntry, currentEntry);
  if (change == null || Math.abs(change) <= noiseFloor(baseEntry, currentEntry)) return 'unchanged';
  if (currentEntry.minOpsPerSec > baseEntry.maxOpsPerSec) return 'improved';
  if (currentEntry.maxOpsPerSec < baseEntry.minOpsPerSec) return 'regressed';
  return 'unchanged';
};

const UNMEASURED = Object.freeze({ unmeasured: true });
const UNMEASURED_FILE = Symbol('unmeasured file');

// Each benchmark of a file under its own key: suite, name and which occurrence
// of that pair it is, kept apart so no name can stand for another.
function benchmarkKeys(benchmarks) {
  const seen = new Map();
  return benchmarks.map((b) => {
    const pair = JSON.stringify([b.suite, b.name]);
    const count = (seen.get(pair) || 0) + 1;
    seen.set(pair, count);
    return JSON.stringify([b.suite, b.name, count]);
  });
}

// What `main` measured, by file and key, and what it could not measure in time
// (scripts/benchmark-ab.js `unmeasured`): a whole file, or single benchmarks.
// A benchmark `main` failed or lacks is new to it.
function buildMap(data) {
  const map = {};
  if (!data) return map;
  for (const file of data.files) {
    const m = {};
    const keys = benchmarkKeys(file.benchmarks);
    file.benchmarks.forEach((b, i) => {
      if (!b.error) m[keys[i]] = normalizeBenchmark(b);
      else if (b.unmeasured) m[keys[i]] = UNMEASURED;
    });
    if (file.unmeasured) m[UNMEASURED_FILE] = true;
    map[file.fileName] = m;
  }
  return map;
}


const newStats = () => ({ improved: 0, regressed: 0, unchanged: 0, new: 0, unmeasured: 0, changes: [], floors: [] });

// options:
//   bytecodeData                    — required PR-run report (this run)
//   bytecodeMain                    — same-runner `main`-build report (may be null)
//   profileDiff                     — optional pre-rendered deterministic profile markdown
//   runnerLabel                     — e.g. 'ubuntu-latest x64'
// returns { body } — markdown WITHOUT the HTML comment marker.
function buildBenchmarkComparison(options) {
  const currentData = options.bytecodeData;
  const mainData = options.bytecodeMain || null;
  const runnerLabel = options.runnerLabel || 'ubuntu-latest x64';

  const hasMain = mainData != null;
  const mainMap = buildMap(mainData);

  const totals = newStats();
  let totalBenchmarks = 0;
  const fileBlocks = [];

  for (const file of currentData.files) {
    const fileName = file.fileName;
    const base = mainMap[fileName] || {};
    const fileS = newStats();
    let fileRows = '';
    const keys = benchmarkKeys(file.benchmarks);
    const benches = file.benchmarks.map((b, i) => ({ bench: b, key: keys[i] })).filter(({ bench }) => !bench.error);
    totalBenchmarks += benches.length;

    if (hasMain) {
      fileRows += '| Benchmark | main → PR | Δ |\n';
      fileRows += '|-----------|-----------|---|\n';
    } else {
      fileRows += '| Benchmark | ops/sec |\n';
      fileRows += '|-----------|---------|\n';
    }

    for (const { bench, key } of benches) {
      const current = normalizeBenchmark(bench);
      const found = base[key];
      const unmeasured = found === UNMEASURED || (found === undefined && base[UNMEASURED_FILE] === true);
      const baseEntry = found === UNMEASURED ? undefined : found;

      if (hasMain) {
        let delta;
        if (unmeasured) {
          delta = '⏱ not measured on `main`';
          fileS.unmeasured++;
        } else if (baseEntry) {
          const c = calculateChange(baseEntry, current);
          const classification = classify(baseEntry, current);
          const floor = noiseFloor(baseEntry, current);
          if (c != null) fileS.changes.push(c);
          fileS.floors.push(floor);
          fileS[classification]++;
          delta = fmtDelta(classification, c, floor);
        } else {
          delta = '🆕';
          fileS.new++;
        }
        fileRows += `| ${bench.name} | ${fmtCell(baseEntry, current)} | ${delta} |\n`;
      } else {
        fileRows += `| ${bench.name} | ${fmtRange(current)} |\n`;
      }
    }

    for (const k of ['improved', 'regressed', 'unchanged', 'new', 'unmeasured']) totals[k] += fileS[k];
    totals.changes.push(...fileS.changes);
    totals.floors.push(...fileS.floors);

    const hasSignificant = fileS.improved + fileS.regressed > 0;

    function fileSummaryOf(s) {
      const p = [];
      if (s.improved > 0) p.push(`🟢 ${s.improved}`);
      if (s.regressed > 0) p.push(`🔴 ${s.regressed}`);
      if (s.new > 0) p.push(`🆕 ${s.new}`);
      if (s.unmeasured > 0) p.push(`⏱ ${s.unmeasured}`);
      if (s.unchanged > 0) p.push(`${s.unchanged} unch.`);
      const avg = fmtAvg(s.changes);
      return `${p.length > 0 ? p.join(', ') : `${s.changes.length + s.new}`}${avg ? ` · ${avg}` : ''}`;
    }

    const fileSummary = hasMain ? fileSummaryOf(fileS) : `${benches.length} benchmarks`;

    fileBlocks.push({ fileName, fileSummary, fileRows, hasSignificant });
  }

  let body = '## Benchmark Results\n\n';

  if (hasMain) {
    const p = [];
    if (totals.improved > 0) p.push(`🟢 ${totals.improved} improved`);
    if (totals.regressed > 0) p.push(`🔴 ${totals.regressed} regressed`);
    if (totals.new > 0) p.push(`🆕 ${totals.new} new`);
    if (totals.unmeasured > 0) p.push(`⏱ ${totals.unmeasured} not measured on \`main\` in time`);
    if (totals.unchanged > 0) p.push(`${totals.unchanged} unchanged`);
    const avg = fmtAvg(totals.changes);
    const runs = currentData.protocol?.repetitions;
    body += `**${totalBenchmarks}** benchmarks · PR vs same-runner \`main\` build${runs ? `, ${runs} interleaved runs each` : ''}\n\n`;
    body += `${p.join(' · ')}${avg ? ` · ${avg}` : ''}\n\n`;

    const noise = median(totals.floors);
    if (noise != null) {
      body += `Noise floor: each benchmark's own run-to-run range, the wider of \`main\`'s and the PR's (median ±${noise.toFixed(1)}%). A change is marked only when every PR run sits outside every \`main\` run and the medians differ by more than that floor; anything else reads \`~\` as noise. A mark is a consistent difference between the two builds; a change to compiled code can also move unrelated benchmarks by several percent through where the linker places code (#1917), which hosted runners cannot tell from a change in work ([docs](https://github.com/frostney/GocciaScript/blob/main/docs/benchmarks.md#judging-a-change-by-work-and-placement)).\n\n`;
    }
  } else {
    body += `**${totalBenchmarks}** benchmarks (no same-runner \`main\` build to compare)\n\n`;
  }

  for (const block of fileBlocks) {
    const shortName = block.fileName.replace(/^benchmarks\//, '');
    const open = block.hasSignificant ? ' open' : '';
    body += `<details${open}>\n`;
    body += `<summary><strong>${shortName}</strong> — ${block.fileSummary}</summary>\n\n`;
    body += block.fileRows;
    body += `\n</details>\n\n`;
  }

  if (options.profileDiff) {
    body += options.profileDiff + '\n\n';
  }

  body += hasMain
    ? `<sub>Measured on ${runnerLabel}. Each PR run also builds the \`main\` base and benchmarks both on the same runner, one file at a time in a process of its own, alternating the two builds over the runs. Each cell is the median run with its slowest and fastest run in brackets. See docs/adr/0076 and docs/adr/0240.</sub>`
    : `<sub>Measured on ${runnerLabel}. No \`main\` build was available to compare against, so these are raw PR-run numbers. See docs/adr/0076 and docs/adr/0240.</sub>`;

  return { body };
}

module.exports = {
  buildBenchmarkComparison,
  classify,
  calculateChange,
  normalizeBenchmark,
  buildMap,
  noiseFloor,
};
