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

// `sampled` names the layouts a row ran when the time budget cut it short of
// the comparison's own (scripts/benchmark-ab.js), as "3 of 5 layouts".
const fmtDelta = (classification, change, floor, fewRuns = false, sampled = '') => {
  if (change == null) return classification === 'new' ? '🆕' : 'N/A';
  if (classification === 'improved') return `🟢 ${fmtPercent(change)}${sampled ? ` (${sampled})` : ''}`;
  if (classification === 'regressed') return `🔴 ${fmtPercent(change)}${sampled ? ` (${sampled})` : ''}`;
  if (classification === 'unchanged') return `~ ${fmtPercent(change)} (${fewRuns ? 'too few runs' : `±${floor.toFixed(1)}%`}${sampled ? `, ${sampled}` : ''})`;
  return '🆕';
};

const fmtRange = (entry) => {
  if (!entry) return '—';
  if (entry.minOpsPerSec === entry.maxOpsPerSec) return fmtOps(entry.opsPerSec);
  return `${fmtOps(entry.minOpsPerSec)}..${fmtOps(entry.maxOpsPerSec)}`;
};

const fmtBenchmark = (entry) => {
  if (!entry) return '—';
  if (entry.minOpsPerSec === entry.maxOpsPerSec) return fmtOps(entry.opsPerSec);
  return `${fmtOps(entry.opsPerSec)} [${fmtRange(entry)}]`;
};

const fmtCell = (baseEntry, currentEntry) => {
  if (baseEntry) return `${fmtBenchmark(baseEntry)} → ${fmtBenchmark(currentEntry)}`;
  return fmtBenchmark(currentEntry);
};

const normalizeBenchmark = (benchmark) => ({
  runs: Array.isArray(benchmark.repetitionOpsPerSec) ? benchmark.repetitionOpsPerSec.length : null,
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
// Fewer runs than this on a side (a file the time budget cut short) give no
// spread to judge a change by.
const MIN_RUNS = 3;
const tooFewRuns = (baseEntry, currentEntry) =>
  [baseEntry, currentEntry].some((entry) => entry.runs !== null && entry.runs !== undefined && entry.runs < MIN_RUNS);

const classify = (baseEntry, currentEntry) => {
  if (!baseEntry) return 'new';
  if (tooFewRuns(baseEntry, currentEntry)) return 'unchanged';
  const change = calculateChange(baseEntry, currentEntry);
  if (change == null || Math.abs(change) <= noiseFloor(baseEntry, currentEntry)) return 'unchanged';
  if (currentEntry.minOpsPerSec > baseEntry.maxOpsPerSec) return 'improved';
  if (currentEntry.maxOpsPerSec < baseEntry.minOpsPerSec) return 'regressed';
  return 'unchanged';
};

const UNMEASURED = Object.freeze({ unmeasured: true });
const FAILED = Object.freeze({ failed: true });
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
      else m[keys[i]] = b.unmeasured ? UNMEASURED : FAILED;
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
  // The code layouts each build's runs cycle through (ADR 0243): one binary a
  // side unless both reports name more.
  const layouts = hasMain ? Math.min(currentData.protocol?.layouts ?? 1, mainData.protocol?.layouts ?? 1) : 1;
  const mainMap = buildMap(mainData);

  const totals = newStats();
  let totalBenchmarks = 0;
  const fileBlocks = [];

  for (const file of currentData.files) {
    const fileName = file.fileName;
    const base = mainMap[fileName] || {};
    const fileS = newStats();
    let header = '';
    const rows = [];
    const keys = benchmarkKeys(file.benchmarks);
    const benches = file.benchmarks.map((b, i) => ({ bench: b, key: keys[i] })).filter(({ bench }) => !bench.error);
    totalBenchmarks += benches.length;

    if (hasMain) {
      header += '| Benchmark | ops/sec, main → PR | Δ |\n';
      header += '|-----------|-----------|---|\n';
    } else {
      header += '| Benchmark | ops/sec |\n';
      header += '|-----------|---------|\n';
    }

    for (const { bench, key } of benches) {
      const current = normalizeBenchmark(bench);
      const found = base[key];
      const unmeasured = found === UNMEASURED || (found === undefined && base[UNMEASURED_FILE] === true);
      const baseEntry = found === UNMEASURED || found === FAILED ? undefined : found;
      let quiet = true;

      if (hasMain) {
        let delta;
        if (unmeasured) {
          delta = '⏱ not measured on `main`';
          fileS.unmeasured++;
        } else if (baseEntry) {
          const c = calculateChange(baseEntry, current);
          const classification = classify(baseEntry, current);
          const floor = noiseFloor(baseEntry, current);
          const fewRuns = tooFewRuns(baseEntry, current);
          if (c != null) fileS.changes.push(c);
          if (!fewRuns) fileS.floors.push(floor);
          fileS[classification]++;
          // A row the budget cut short ran fewer layouts than the header says.
          const ran = Math.min(...[baseEntry.runs, current.runs].filter((runs) => Number.isInteger(runs)));
          const sampled = layouts > 1 && ran < layouts ? `${ran} of ${layouts} layouts` : '';
          delta = fmtDelta(classification, c, floor, fewRuns, sampled);
          quiet = classification === 'unchanged';
        } else {
          delta = '🆕';
          fileS.new++;
        }
        if (unmeasured || !baseEntry) quiet = false;
        rows.push({ text: `| ${bench.name} | ${fmtCell(baseEntry, current)} | ${delta} |\n`, quiet });
      } else {
        rows.push({ text: `| ${bench.name} | ${fmtRange(current)} |\n`, quiet });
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

    fileBlocks.push({ fileName, fileSummary, header, rows, hasSignificant });
  }

  const head = '## Benchmark Results\n\n';
  let body = '';

  if (hasMain) {
    const p = [];
    if (totals.improved > 0) p.push(`🟢 ${totals.improved} improved`);
    if (totals.regressed > 0) p.push(`🔴 ${totals.regressed} regressed`);
    if (totals.new > 0) p.push(`🆕 ${totals.new} new`);
    if (totals.unmeasured > 0) p.push(`⏱ ${totals.unmeasured} not measured on \`main\` in time`);
    if (totals.unchanged > 0) p.push(`${totals.unchanged} unchanged`);
    const avg = fmtAvg(totals.changes);
    const runs = currentData.protocol?.repetitions;
    const across = layouts > 1 ? `, the runs cycling through ${layouts} code layouts of each build; a row the time budget cut short says how many it ran` : '';
    body += `**${totalBenchmarks}** benchmarks · PR vs same-runner \`main\` build${runs ? `, ${runs} interleaved runs each${across}` : ''}\n\n`;
    body += `${p.join(' · ')}${avg ? ` · ${avg}` : ''}\n\n`;

    const noise = median(totals.floors);
    if (noise != null) {
      const rule = `A change is marked only when every PR run sits outside every \`main\` run and the medians differ by more than that floor; anything else reads \`~\` as noise, with its floor in brackets.`;
      const docs = '([docs](https://github.com/frostney/GocciaScript/blob/main/docs/code-placement.md))';
      body += layouts > 1
        ? `Noise floor: each benchmark's own range over its runs, the wider of \`main\`'s and the PR's (median ±${noise.toFixed(1)}%). A build's runs cycle through its code layouts, the same code linked at other addresses, and each starts its stack at another place, so each range includes how far both moved the benchmark in this run (#1917, #3723), and a change within it is not marked. ${rule} ${docs}\n\n`
        : `Noise floor: each benchmark's own run-to-run range, the wider of \`main\`'s and the PR's (median ±${noise.toFixed(1)}%). Each run starts its stack at another place (#3723). ${rule} A mark is a consistent difference between the two builds; without code layouts to run, a change to compiled code can also move unrelated benchmarks by several percent through where the linker places code (#1917) ${docs}.\n\n`;
    }
  } else {
    body += `**${totalBenchmarks}** benchmarks (no same-runner \`main\` build to compare)\n\n`;
  }

  // The file tables, all rows, or without the unchanged ones.
  const files = (omitQuiet) => {
    let out = '';
    for (const block of fileBlocks) {
      const shortName = block.fileName.replace(/^benchmarks\//, '');
      const open = block.hasSignificant ? ' open' : '';
      const shown = omitQuiet ? block.rows.filter((row) => !row.quiet) : block.rows;
      const left = block.rows.length - shown.length;
      out += `<details${open}>\n`;
      out += `<summary><strong>${shortName}</strong> — ${block.fileSummary}</summary>\n\n`;
      if (shown.length > 0) out += block.header + shown.map((row) => row.text).join('');
      if (left > 0) out += `${shown.length > 0 ? '\n' : ''}_${left} unchanged rows left out to fit GitHub's comment limit; the \`benchmark\` and \`benchmark-main\` artifacts have every row._\n`;
      out += `\n</details>\n\n`;
    }
    return out;
  };
  const profile = (keep) => {
    if (!options.profileDiff) return '';
    return keep ? `${options.profileDiff}\n\n` : '_The deterministic profile diff was left out to fit GitHub\'s comment limit; the `profile-current` and `profile-main` artifacts have it._\n\n';
  };

  const foot = hasMain
    ? `<sub>Measured on ${runnerLabel}. Each PR run also builds the \`main\` commit the PR is merged into and benchmarks both on the same runner, one file at a time in a process of its own, alternating the two builds over the runs. Each cell is the median run with its slowest and fastest run in brackets. See docs/adr/0076, docs/adr/0240, docs/adr/0243, docs/adr/0397 and docs/adr/0406.</sub>`
    : `<sub>Measured on ${runnerLabel}. No \`main\` build was available to compare against, so these are raw PR-run numbers. See docs/adr/0076 and docs/adr/0240.</sub>`;

  // GitHub refuses a comment body over 65,536 characters: leave out the
  // unchanged rows first, then the profile diff, and cut what still overflows.
  const maxLength = options.maxLength ?? MAX_COMMENT_LENGTH;
  for (const [omitQuiet, keepProfile] of [[false, true], [true, true], [true, false]]) {
    const full = head + body + files(omitQuiet) + profile(keepProfile) + foot;
    if (full.length <= maxLength) return { body: full };
  }
  const cut = '\n\n_The rest was cut to fit GitHub\'s comment limit; the workflow artifacts have it._\n\n';
  return { body: (head + body + files(true)).slice(0, Math.max(0, maxLength - cut.length - foot.length)) + cut + foot };
}

// Below GitHub's 65,536-character limit, with room for the comment's marker.
const MAX_COMMENT_LENGTH = 65000;

module.exports = {
  buildBenchmarkComparison,
  classify,
  calculateChange,
  normalizeBenchmark,
  buildMap,
  noiseFloor,
};
