const { test } = require('node:test');
const assert = require('node:assert/strict');
const { mkdtempSync, readFileSync, readdirSync, rmSync } = require('node:fs');
const { tmpdir } = require('node:os');
const { join, resolve } = require('node:path');
const { spawnSync } = require('node:child_process');

const REPO_ROOT = resolve(__dirname, '../..');
const WORKFLOWS_DIR = join(REPO_ROOT, '.github/workflows');
const ACTION_PATH = join(REPO_ROOT, '.github/actions/upload-artifact/action.yml');
const DOWNLOAD_ACTION_PATH = join(REPO_ROOT, '.github/actions/download-artifact/action.yml');

const V7_USES = 'actions/upload-artifact@043fb46d1a93c77aae656e7c1c64a875d1fc6a0a';
const V4_USES = 'actions/upload-artifact@ea165f8d65b6e75b540449e92b4886f43607fa02';
const SHARED_USES = './.github/actions/upload-artifact';
const DOWNLOAD_V8_USES = 'actions/download-artifact@3e5f45b2cfb9172054b4087a40e8e0b5a5461e7c';
const DOWNLOAD_V7_USES = 'actions/download-artifact@37930b1c2abaa49bbe596cd826c3c89aef350131';
const SHARED_DOWNLOAD_USES = './.github/actions/download-artifact';

function stripComment(value) {
  let inSingle = false;
  let inDouble = false;
  for (let i = 0; i < value.length; i += 1) {
    const ch = value[i];
    if (ch === "'" && !inDouble) inSingle = !inSingle;
    else if (ch === '"' && !inSingle) inDouble = !inDouble;
    else if (ch === '#' && !inSingle && !inDouble && (i === 0 || /\s/.test(value[i - 1]))) {
      return value.slice(0, i).trim();
    }
  }
  return value.trim();
}

function unquote(value) {
  const trimmed = stripComment(value);
  if (
    (trimmed.startsWith("'") && trimmed.endsWith("'")) ||
    (trimmed.startsWith('"') && trimmed.endsWith('"'))
  ) {
    return trimmed.slice(1, -1);
  }
  return trimmed;
}

// Parse top-level `inputs:` or `outputs:` map entries from an action.yml file.
function parseActionSection(text, sectionName) {
  const lines = text.split('\n');
  const entries = new Map();
  let inSection = false;
  let currentKey = null;
  for (let i = 0; i < lines.length; i += 1) {
    const line = lines[i];
    if (/^\S/.test(line)) {
      inSection = line.trim() === `${sectionName}:`;
      currentKey = null;
      continue;
    }
    if (!inSection || /^\s*#/.test(line) || !line.trim()) continue;
    const keyMatch = /^ {2}([\w-]+):\s*$/.exec(line);
    if (keyMatch) {
      currentKey = keyMatch[1];
      entries.set(currentKey, {});
      continue;
    }
    const propMatch = /^ {4}([\w-]+):(.*)$/.exec(line);
    if (currentKey && propMatch) {
      entries.get(currentKey)[propMatch[1]] = unquote(propMatch[2]);
    }
  }
  return entries;
}

// Parse a `steps:` sequence at the given item indentation (2 for composite
// action `runs.steps`, 6 for workflow `jobs.<id>.steps`).
function parseSteps(lines, startIndex, endIndex, itemIndent) {
  const steps = [];
  const prefix = ' '.repeat(itemIndent);
  const propPrefix = ' '.repeat(itemIndent + 2);
  const withPrefix = ' '.repeat(itemIndent + 4);
  const stepStartRe = new RegExp(`^${prefix}- (.*)$`);
  // GitHub reads a quoted key (`'uses':`, `"uses":`) as the bare one.
  const propRe = new RegExp(`^${propPrefix}['"]?([\\w-]+)['"]?\\s*:(.*)$`);
  const withRe = new RegExp(`^${withPrefix}['"]?([\\w-]+)['"]?\\s*:(.*)$`);

  let current = null;
  // The step's mapping that nested lines belong to (`with:` or `env:`).
  let nested = null;
  let blockTarget = null;
  let blockKey = null;
  let blockIndent = 0;

  for (let i = startIndex; i < endIndex; i += 1) {
    const line = lines[i];
    if (blockTarget) {
      if (!line.trim()) {
        blockTarget[blockKey] += '\n';
        continue;
      }
      const indent = line.match(/^ */)[0].length;
      if (indent >= blockIndent) {
        blockTarget[blockKey] += (blockTarget[blockKey] ? '\n' : '') + line.slice(blockIndent);
        continue;
      }
      blockTarget = null;
      blockKey = null;
    }

    if (/^\s*#/.test(line) || !line.trim()) continue;

    const startMatch = stepStartRe.exec(line);
    if (startMatch) {
      current = { with: {} };
      nested = null;
      steps.push(current);
      const rest = startMatch[1];
      const kv = /^['"]?([\w-]+)['"]?\s*:(.*)$/.exec(rest);
      if (kv) {
        current[kv[1]] = unquote(kv[2]);
      }
      continue;
    }
    if (!current) continue;

    const propMatch = propRe.exec(line);
    if (propMatch) {
      const [, key, rawVal] = propMatch;
      const trimmed = stripComment(rawVal);
      nested = null;
      if (trimmed === '') {
        current[key] = {};
        nested = current[key];
      } else if (trimmed === '|' || trimmed === '>') {
        current[key] = '';
        blockTarget = current;
        blockKey = key;
        blockIndent = itemIndent + 4;
      } else {
        current[key] = unquote(rawVal);
      }
      continue;
    }

    const withMatch = withRe.exec(line);
    if (withMatch && nested) {
      const [, key, rawVal] = withMatch;
      const trimmed = stripComment(rawVal);
      if (trimmed === '|' || trimmed === '>') {
        nested[key] = '';
        blockTarget = nested;
        blockKey = key;
        blockIndent = itemIndent + 6;
      } else {
        nested[key] = unquote(rawVal);
      }
    }
  }
  return steps;
}

function parseActionSteps(text) {
  const lines = text.split('\n');
  let start = -1;
  for (let i = 0; i < lines.length; i += 1) {
    if (/^ {2}steps:\s*$/.test(lines[i])) {
      start = i + 1;
      break;
    }
  }
  assert.notEqual(start, -1, 'action.yml must define runs.steps');
  return parseSteps(lines, start, lines.length, 4);
}

// The `permissions:` mapping at the given key indentation between two lines:
// an object of scopes, the string of a shorthand (`read-all`), or undefined.
function readPermissions(lines, start, end, indent) {
  const pad = ' '.repeat(indent);
  for (let i = start; i < end; i += 1) {
    const m = new RegExp(`^${pad}['"]?permissions['"]?\\s*:(.*)$`).exec(lines[i]);
    if (!m) continue;
    const value = stripComment(m[1]);
    if (value !== '') return unquote(value);
    const scopes = {};
    for (let j = i + 1; j < end; j += 1) {
      if (!lines[j].trim() || /^\s*#/.test(lines[j])) continue;
      const s = new RegExp(`^${pad}  ['"]?([\\w-]+)['"]?\\s*:(.*)$`).exec(lines[j]);
      if (!s) break;
      scopes[s[1]] = unquote(s[2]);
    }
    return scopes;
  }
  return undefined;
}

function parseWorkflowJobs(text) {
  const lines = text.split('\n');
  const jobs = new Map();
  let inJobs = false;
  let currentJob = null;
  let jobStart = -1;

  const finishJob = end => {
    if (!currentJob) return;
    let stepsStart = -1;
    for (let i = jobStart; i < end; i += 1) {
      if (/^ {4}steps:\s*$/.test(lines[i])) {
        stepsStart = i + 1;
        break;
      }
    }
    const steps = stepsStart === -1 ? [] : parseSteps(lines, stepsStart, end, 6);
    jobs.set(currentJob, { steps, permissions: readPermissions(lines, jobStart, end, 4) });
  };

  for (let i = 0; i < lines.length; i += 1) {
    const line = lines[i];
    if (/^\S/.test(line)) {
      finishJob(i);
      currentJob = null;
      inJobs = line.trim() === 'jobs:';
      continue;
    }
    if (!inJobs) continue;
    const jobMatch = /^ {2}([\w-]+):\s*$/.exec(line);
    if (jobMatch) {
      finishJob(i);
      currentJob = jobMatch[1];
      jobStart = i + 1;
    }
  }
  finishJob(lines.length);
  jobs.permissions = readPermissions(lines, 0, lines.length, 0);
  return jobs;
}

function loadWorkflows() {
  const result = new Map();
  for (const file of readdirSync(WORKFLOWS_DIR).filter(name => /\.ya?ml$/.test(name)).sort()) {
    const text = readFileSync(join(WORKFLOWS_DIR, file), 'utf8');
    result.set(file, parseWorkflowJobs(text));
  }
  return result;
}

test('every workflow artifact upload uses the shared composite action with required inputs', () => {
  const workflows = loadWorkflows();
  const actionInputs = new Set(
    [...readFileSync(ACTION_PATH, 'utf8').split('runs:')[0].split('outputs:')[0].matchAll(/^ {2}([\w-]+):\s*$/gm)].map(m => m[1]),
  );
  assert.ok(actionInputs.has('retention-days') && actionInputs.has('action-version'), 'the action\'s inputs must be read');
  let sharedCount = 0;
  for (const [file, jobs] of workflows) {
    for (const [jobId, { steps }] of jobs) {
      for (const step of steps) {
        const uses = step.uses || '';
        assert.doesNotMatch(
          uses,
          /^actions\/upload-artifact@/,
          `${file} job ${jobId} step "${step.name}" calls ${uses} directly; use ${SHARED_USES}`,
        );
        if (uses === SHARED_USES) {
          sharedCount += 1;
          assert.ok(step.with.name, `${file} job ${jobId} step "${step.name}" must set with.name`);
          assert.ok(step.with.path, `${file} job ${jobId} step "${step.name}" must set with.path`);
          for (const key of Object.keys(step.with)) {
            assert.ok(actionInputs.has(key), `${file} job ${jobId} step "${step.name}" passes ${key}, which the action does not declare`);
          }
        }
      }
    }
  }
  assert.ok(sharedCount >= 47, `expected at least 47 shared upload steps, found ${sharedCount}`);
  let rawCount = 0;
  for (const file of readdirSync(WORKFLOWS_DIR).filter(name => /\.ya?ml$/i.test(name))) {
    const text = readFileSync(join(WORKFLOWS_DIR, file), 'utf8');
    rawCount += (text.match(/['"]?uses['"]?\s*:\s*['"]?\.\/\.github\/actions\/upload-artifact\b/g) || []).length;
  }
  assert.equal(sharedCount, rawCount, 'every use of the shared action must be a step this test reads');
});

test('no workflow names actions/upload-artifact, whatever its YAML style', () => {
  for (const file of readdirSync(WORKFLOWS_DIR).filter(name => /\.ya?ml$/i.test(name))) {
    assert.doesNotMatch(
      readFileSync(join(WORKFLOWS_DIR, file), 'utf8'),
      /actions\/upload-artifact@/i,
      `${file} names actions/upload-artifact; upload through ${SHARED_USES}`,
    );
  }
});

test('fuzz.yml pins action-version v4 and all other workflows default to v7', () => {
  const workflows = loadWorkflows();
  for (const [file, jobs] of workflows) {
    for (const [jobId, { steps }] of jobs) {
      for (const step of steps) {
        if (step.uses !== SHARED_USES) continue;
        if (file === 'fuzz.yml') {
          assert.equal(
            step.with['action-version'],
            'v4',
            `fuzz.yml job ${jobId} step "${step.name}" must keep action-version: v4`,
          );
        } else {
          assert.notEqual(
            step.with['action-version'],
            'v4',
            `${file} job ${jobId} step "${step.name}" must use the default v7 pin, not v4`,
          );
        }
      }
    }
  }
});

test('composite action pins both upload-artifact SHAs, forwards inputs/outputs, and retries once fatally', () => {
  const text = readFileSync(ACTION_PATH, 'utf8');
  const inputs = parseActionSection(text, 'inputs');
  const outputs = parseActionSection(text, 'outputs');
  const steps = parseActionSteps(text);

  const expectedDefaults = {
    name: 'artifact',
    'if-no-files-found': 'warn',
    'retention-days': '',
    'compression-level': '6',
    overwrite: 'false',
    'include-hidden-files': 'false',
    archive: 'true',
    'action-version': 'v7',
  };
  assert.equal(inputs.get('path')?.required, 'true', 'path input must be required');
  for (const [key, def] of Object.entries(expectedDefaults)) {
    assert.ok(inputs.has(key), `action.yml must declare input ${key}`);
    assert.equal(inputs.get(key).default, def, `input ${key} default must be ${JSON.stringify(def)}`);
  }

  for (const out of ['artifact-id', 'artifact-url', 'artifact-digest']) {
    assert.ok(outputs.has(out), `action.yml must declare output ${out}`);
    assert.equal(
      outputs.get(out).value,
      `\${{ ${['retry-v7', 'retry-v4', 'first-v7', 'first-v4'].map(id => `steps.${id}.outputs.${out}`).join(' || ')} }}`,
      `output ${out} must read ${out} from the try that uploaded`,
    );
  }

  const byId = new Map(steps.filter(s => s.id).map(s => [s.id, s]));
  const marker = byId.get('cancelled-at-start');
  assert.ok(marker, 'action.yml must note a job cancelled before the upload');
  assert.equal(marker.if, 'cancelled()', 'the marker must run only in a job already cancelled');
  assert.equal(marker.shell, 'bash');
  assert.ok(
    steps.indexOf(marker) < steps.indexOf(byId.get('first-v7')) && steps.indexOf(marker) < steps.indexOf(byId.get('first-v4')),
    'the marker must come before both first tries',
  );
  const validateStep = steps.find(s => /Validate action version/.test(s.name || ''));
  assert.ok(validateStep, 'action.yml must validate unsupported action-version values');
  assert.equal(validateStep.if, "${{ (!cancelled() || steps.cancelled-at-start.outcome == 'success') && inputs.action-version != 'v7' && inputs.action-version != 'v4' }}");
  assert.ok(steps.indexOf(marker) < steps.indexOf(validateStep), 'the version check must follow the marker');
  assert.ok(steps.indexOf(validateStep) < steps.indexOf(byId.get('first-v7')), 'the version check must come before the tries');
  assert.match(validateStep.run || '', /exit 1/);

  const waitStep = steps.find(s => /sleep 10/.test(s.run || ''));
  assert.ok(waitStep, 'action.yml must pause 10 seconds before retrying');
  assert.equal(waitStep.shell, 'bash', 'pause step must use bash for Linux/macOS/Windows portability');
  assert.equal(waitStep.run.trim(), 'exec sleep 10', 'the pause must be 10 seconds, in the step\'s own process so a cancel ends it');
  assert.equal(waitStep.if, "${{ !cancelled() && (steps.first-v7.outcome == 'failure' || steps.first-v4.outcome == 'failure') }}");

  const sharedInputs = [
    'name', 'path', 'if-no-files-found', 'retention-days',
    'compression-level', 'include-hidden-files',
  ];

  for (const [ver, uses, hasArchive] of [
    ['v7', V7_USES, true],
    ['v4', V4_USES, false],
  ]) {
    const first = byId.get(`first-${ver}`);
    const retry = byId.get(`retry-${ver}`);
    assert.ok(first, `missing first-${ver} step`);
    assert.ok(retry, `missing retry-${ver} step`);

    assert.equal(first.uses, uses);
    assert.equal(first['continue-on-error'], 'true', `first-${ver} must set continue-on-error: true`);
    assert.equal(
      first.if,
      `\${{ (!cancelled() || steps.cancelled-at-start.outcome == 'success') && inputs.action-version == '${ver}' }}`,
      `first-${ver} must run for its own version unless the job was cancelled after the calling step started`,
    );
    assert.equal(first.with.overwrite, '${{ inputs.overwrite }}');

    assert.equal(retry.uses, uses);
    assert.equal(retry['continue-on-error'], 'true', `retry-${ver} hands its failure to the report step`);
    assert.equal(retry.if, `\${{ !cancelled() && steps.first-${ver}.outcome == 'failure' }}`);
    assert.equal(retry.with.overwrite, 'true', `retry-${ver} must set overwrite: true`);

    for (const step of [first, retry]) {
      for (const key of sharedInputs) {
        assert.equal(step.with[key], `\${{ inputs.${key} }}`, `${step.id} must forward ${key}`);
      }
      if (hasArchive) {
        assert.equal(step.with.archive, '${{ inputs.archive }}', `${step.id} must forward archive`);
      } else {
        assert.equal(step.with.archive, undefined, `${step.id} must not pass v7-only archive input to v4`);
      }
    }
  }
});

test('the steps run marker, version check, first tries, pause, second tries, report', () => {
  const steps = parseActionSteps(readFileSync(ACTION_PATH, 'utf8'));
  const at = id => steps.findIndex(s => s.id === id);
  const pause = steps.findIndex(s => /sleep 10/.test(s.run || ''));
  const report = steps.findIndex(s => /Report a retried upload/.test(s.name || ''));
  for (const ver of ['v7', 'v4']) {
    assert.ok(at('cancelled-at-start') < at(`first-${ver}`), `the marker must precede first-${ver}`);
    assert.ok(at(`first-${ver}`) < pause, `first-${ver} must precede the pause`);
    assert.ok(pause < at(`retry-${ver}`), `the pause must precede retry-${ver}`);
    assert.ok(at(`retry-${ver}`) < report, `retry-${ver} must precede the report`);
  }
});

test('the report step warns on a recovered upload and fails the step after two failed tries', () => {
  const steps = parseActionSteps(readFileSync(ACTION_PATH, 'utf8'));
  const report = steps.find(s => /Report a retried upload/.test(s.name || ''));
  assert.ok(report, 'action.yml must report the second try');
  assert.equal(steps[steps.length - 1], report, 'the report step must come last');
  assert.equal(report.shell, 'bash');
  assert.equal(report.if, "${{ always() && (steps.first-v7.outcome == 'failure' || steps.first-v4.outcome == 'failure') }}", 'a failed first try must fail the step whenever the cancel came');
  assert.equal(report['continue-on-error'], undefined, 'the report step must fail the upload step');
  assert.equal(report.env?.ARTIFACT_NAME, '${{ inputs.name }}');
  assert.equal(
    report.env?.RECOVERED,
    "${{ steps.retry-v7.outcome == 'success' || steps.retry-v4.outcome == 'success' }}",
  );
  assert.equal(report.env?.RETRIED, "${{ steps.retry-v7.outcome == 'failure' || steps.retry-v4.outcome == 'failure' }}");
  const lines = (report.run || '').split('\n').map(line => line.trim()).filter(Boolean);
  const ifAt = lines.indexOf('if [ "$RECOVERED" = true ]; then');
  assert.ok(ifAt > 0, 'the report must escape the name before it decides');
  const tail = lines.slice(ifAt);
  assert.match(tail[1], /^echo "::warning title=Artifact upload retried::.*\$name/);
  assert.equal(tail[2], 'elif [ "$RETRIED" = true ]; then');
  assert.match(tail[3], /^echo "::error title=Artifact upload failed::Both tries to upload artifact \$name failed/);
  assert.equal(tail[4], 'exit 1', 'two failed tries must fail the step');
  assert.equal(tail[5], 'else', 'a cancel before the second try finished');
  assert.match(tail[6], /^echo "::error title=Artifact upload failed::.*\$name.*cancelled before a second try/);
  assert.equal(tail[7], 'exit 1', 'a first try with no second try must fail the step');
  assert.equal(tail[8], 'fi');
  assert.equal(tail.length, 9);
  const say = env => {
    const r = spawnSync('bash', ['-c', report.run], {
      env: { PATH: process.env.PATH, ARTIFACT_NAME: 'build', RECOVERED: 'false', RETRIED: 'false', ...env },
      encoding: 'utf8',
    });
    return [r.status, r.stdout.trim()];
  };
  assert.deepEqual(say({ RECOVERED: 'true' }),
    [0, '::warning title=Artifact upload retried::The first try to upload artifact build failed; the second try uploaded it.']);
  assert.deepEqual(say({ RETRIED: 'true' }),
    [1, '::error title=Artifact upload failed::Both tries to upload artifact build failed; see the errors above.']);
  assert.deepEqual(say({}),
    [1, '::error title=Artifact upload failed::The first try to upload artifact build failed; the job was cancelled before a second try uploaded it.']);
  assert.deepEqual(say({ ARTIFACT_NAME: 'a%b\r\n::add-mask::x', RETRIED: 'true' }),
    [1, '::error title=Artifact upload failed::Both tries to upload artifact a%25b%0D%0A::add-mask::x failed; see the errors above.'],
    'a name must not end the workflow command or start another');
  const waits = steps.filter(s => /sleep \d+/.test(s.run || ''));
  assert.equal(waits.length, 1, 'one pause between the tries');
  for (const step of steps) {
    if (/^(first-v[47]|cancelled-at-start)$/.test(step.id || '') || step === report || /Validate action version/.test(step.name || '')) continue;
    assert.doesNotMatch(step.if || '', /always\(\)/, `step "${step.name}" must not run in a cancelled job`);
    assert.match(step.if || '', /^\$\{\{ !cancelled\(\) && /, `step "${step.name}" must skip in a cancelled job`);
  }
});

// `main`'s side of the pull request comparison: the first parent of the merge
// commit the pull request's side builds (ADR 0406).
const MAIN_SIDE_CHECKOUT = 'git checkout --detach "$GITHUB_SHA^1"';

test('jobs that build main check out the commit the pull request is merged into', () => {
  const pr = loadWorkflows().get('pr.yml');
  const dir = mkdtempSync(join(tmpdir(), 'goccia-main-side-'));
  // Without GIT_DIR and its like, which name another repository and win over cwd.
  const env = Object.fromEntries(Object.entries(process.env).filter(([name]) => !name.startsWith('GIT_')));
  try {
    const git = (...args) => {
      const run = spawnSync('git', ['-c', 'user.name=t', '-c', 'user.email=t@example.com', '-c', 'commit.gpgsign=false',
        '-c', 'core.hooksPath=/dev/null', ...args], { cwd: dir, encoding: 'utf8', env });
      assert.equal(run.status, 0, `git ${args.join(' ')}: ${run.stderr}`);
      return run.stdout.trim();
    };
    // The base branch gains a commit after the pull request's event names its base.
    git('init', '-q', '-b', 'main');
    git('commit', '-q', '--allow-empty', '-m', 'the base the event names');
    git('checkout', '-q', '-b', 'pr');
    git('commit', '-q', '--allow-empty', '-m', 'the pull request');
    git('checkout', '-q', 'main');
    git('commit', '-q', '--allow-empty', '-m', 'what main gained');
    const main = git('rev-parse', 'HEAD');
    git('merge', '-q', '--no-ff', '-m', 'the merge commit', 'pr');
    const GITHUB_SHA = git('rev-parse', 'HEAD');

    for (const [jobId, condition] of [['build-main', undefined], ['benchmark-layouts', "matrix.side == 'main'"]]) {
      const { steps } = pr.get(jobId);
      assert.match(steps[0].uses, /^actions\/checkout@/, `${jobId} checks out first`);
      assert.equal(steps[0].with.ref, undefined, `${jobId} checks out the merge commit`);
      assert.equal(steps[0].with['fetch-depth'], '0', `${jobId} fetches the merge commit's parents`);
      assert.equal(steps[1].run, MAIN_SIDE_CHECKOUT, `${jobId} then checks out main's side`);
      assert.equal(steps[1].if, condition, `${jobId} does so for main only`);
      git('checkout', '-q', '--detach', GITHUB_SHA);
      const run = spawnSync('bash', ['-eo', 'pipefail', '-c', steps[1].run], {
        cwd: dir, encoding: 'utf8', env: { ...env, GITHUB_SHA },
      });
      assert.equal(run.status, 0, run.stderr);
      assert.equal(git('rev-parse', 'HEAD'), main, `${jobId} builds the main the pull request is merged into`);
    }

    // The pull request's side: checked out with no ref, a run builds the merge commit.
    const build = pr.get('build').steps[0];
    assert.match(build.uses, /^actions\/checkout@/, 'build checks out first');
    assert.equal(build.with.ref, undefined, 'build builds the merge commit');

    const report = pr.get('jetstream-report').steps.find(s => /--goccia-baseline-commit/.test(s.run || '')).run;
    assert.match(report, /^main_commit="\$\(git rev-parse --verify "\$GITHUB_SHA\^1"\)"/m);
    assert.match(report, /--goccia-baseline-commit "\$main_commit"/, 'the JetStream report names the commit build-main built');
  } finally {
    rmSync(dir, { recursive: true, force: true });
  }
});

test('jobs that check out main restore the PR artifact actions before using them', () => {
  const workflows = loadWorkflows();
  let checkedBaseJobs = 0;
  for (const [file, jobs] of workflows) {
    for (const [jobId, { steps }] of jobs) {
      for (const step of steps) {
        assert.doesNotMatch(step.with.ref || '', /base\.sha/,
          `${file} job ${jobId} checks out base.sha, which can be older than the main the pull request is merged into`);
      }
      const baseIdx = steps.findIndex(s => s.run === MAIN_SIDE_CHECKOUT);
      if (baseIdx === -1) continue;
      for (const [uses, dir] of [
        [SHARED_USES, 'upload-artifact'],
        [SHARED_DOWNLOAD_USES, 'download-artifact'],
      ]) {
        const useIdx = steps.findIndex(s => s.uses === uses);
        if (useIdx === -1) continue;
        if (uses === SHARED_USES) checkedBaseJobs += 1;
        const restoreIdx = steps.findIndex(
          s =>
            s.run &&
            new RegExp(`^\\s*git checkout "\\$GITHUB_SHA" -- \\.github/actions/${dir}\\s*$`, 'm').test(s.run),
        );
        assert.ok(
          restoreIdx !== -1 && baseIdx < restoreIdx && restoreIdx < useIdx,
          `${file} job ${jobId} checks out main and calls ${uses} without first restoring action.yml from $GITHUB_SHA`,
        );
      }
    }
  }
  assert.equal(checkedBaseJobs, 2, 'expected pr.yml build-main and benchmark-layouts to be checked');
});

// A local action is read from the workspace when its step starts, so every job
// that runs one checks this repository out into the workspace root first, and
// no checkout between that one and the step puts another repository there.
test('every job checks the repository out at the workspace root before its first artifact action', () => {
  const workflows = loadWorkflows();
  let checkedJobs = 0;
  for (const [file, jobs] of workflows) {
    for (const [jobId, { steps, permissions }] of jobs) {
      const first = steps.findIndex(s => s.uses === SHARED_USES || s.uses === SHARED_DOWNLOAD_USES);
      if (first === -1) continue;
      checkedJobs += 1;
      // The checkout that brings the action needs the token to read contents.
      const granted = permissions ?? jobs.permissions;
      if (granted !== undefined) {
        const contents = typeof granted === 'string' ? (/^(read|write)-all$/.test(granted) ? 'read' : 'none') : granted.contents;
        assert.ok(contents === 'read' || contents === 'write', `${file} job ${jobId} checks out the action without contents: read`);
      }
      const atRoot = s =>
        (s.uses || '').startsWith('actions/checkout@') && !s.with.path && !s.with.repository;
      const checkout = steps.findIndex(atRoot);
      assert.ok(
        checkout !== -1 && checkout < first,
        `${file} job ${jobId} runs an artifact action before it checks the repository out at the workspace root`,
      );
      const sparse = steps[checkout].with['sparse-checkout'];
      if (sparse !== undefined) {
        const paths = sparse.split('\n').map(line => line.trim()).filter(Boolean);
        for (const uses of new Set(steps.map(s => s.uses).filter(u => u === SHARED_USES || u === SHARED_DOWNLOAD_USES))) {
          assert.ok(
            paths.some(path => `${uses.slice(2)}/`.startsWith(path.replace(/\/?$/, '/'))),
            `${file} job ${jobId} checks out sparsely without ${uses.slice(2)}`,
          );
        }
      }
      for (let i = checkout + 1; i < first; i += 1) {
        const s = steps[i];
        assert.ok(
          !((s.uses || '').startsWith('actions/checkout@') && !s.with.path),
          `${file} job ${jobId} checks out over the workspace root before its first artifact action`,
        );
      }
    }
  }
  assert.ok(checkedJobs >= 30, `expected at least 30 jobs with an artifact action, found ${checkedJobs}`);
});

function artifactPatternToRegex(pattern) {
  const escaped = pattern.replace(/[.+?^${}()|[\]\\]/g, '\\$&').replace(/\*/g, '.*');
  return new RegExp(`^${escaped}$`);
}

// '{a,b}-*' downloads what 'a-*' and 'b-*' do.
function patternAlternatives(pattern) {
  const braces = /(?<!\$\{?)\{([^{}]*,[^{}]*)\}/.exec(pattern);
  if (!braces) return [pattern];
  const before = pattern.slice(0, braces.index);
  const after = pattern.slice(braces.index + braces[0].length);
  return braces[1].split(',').flatMap(choice => patternAlternatives(before + choice + after));
}

function uploadNameToRegex(name) {
  // Replace GitHub Actions expressions like ${{ matrix.target }} with wildcards.
  const replaced = name.replace(/\$\{\{[^}]+\}\}/g, '*');
  return artifactPatternToRegex(replaced);
}

test('every download-artifact reader matches an upload artifact name', () => {
  const workflows = loadWorkflows();
  const uploadsByWorkflow = new Map();
  for (const [file, jobs] of workflows) {
    const names = [];
    for (const { steps } of jobs.values()) {
      for (const step of steps) {
        if (step.uses === SHARED_USES && step.with.name) {
          names.push(step.with.name);
        }
      }
    }
    uploadsByWorkflow.set(file, names);
  }

  for (const [file, jobs] of workflows) {
    // nightly.yml downloads artifacts produced by ci.yml.
    const producerFile = file === 'nightly.yml' ? 'ci.yml' : file;
    const producerUploads = uploadsByWorkflow.get(producerFile) || [];
    for (const [jobId, { steps }] of jobs) {
      for (const step of steps) {
        if (step.uses !== SHARED_DOWNLOAD_USES) continue;
        const wanted = step.with.name || step.with.pattern;
        if (!wanted) continue; // download-all (e.g. ci.yml release)
        for (const target of step.with.name ? [wanted] : patternAlternatives(wanted)) {
          const targetRe = uploadNameToRegex(target);
          const matches = producerUploads.some(
            up => up === target || targetRe.test(up) || uploadNameToRegex(up).test(target.replace(/\$\{\{[^}]+\}\}/g, 'x')),
          );
          assert.ok(
            matches,
            `${file} job ${jobId} downloads "${target}", which matches no upload in ${producerFile}`,
          );
        }
      }
    }
  }
});

// The download half (#3233): the same rule as the uploads, for every
// actions/download-artifact step.

test('every workflow artifact download uses the shared composite action', () => {
  const workflows = loadWorkflows();
  const actionInputs = new Set(
    [...readFileSync(DOWNLOAD_ACTION_PATH, 'utf8').split('runs:')[0].split('outputs:')[0].matchAll(/^ {2}([\w-]+):\s*$/gm)].map(m => m[1]),
  );
  assert.ok(actionInputs.has('run-id') && actionInputs.has('action-version'), 'the action\'s inputs must be read');
  let sharedCount = 0;
  for (const [file, jobs] of workflows) {
    for (const [jobId, { steps }] of jobs) {
      for (const step of steps) {
        const uses = step.uses || '';
        assert.doesNotMatch(
          uses,
          /^actions\/download-artifact@/,
          `${file} job ${jobId} step "${step.name}" calls ${uses} directly; use ${SHARED_DOWNLOAD_USES}`,
        );
        if (uses !== SHARED_DOWNLOAD_USES) continue;
        sharedCount += 1;
        for (const key of Object.keys(step.with)) {
          assert.ok(actionInputs.has(key), `${file} job ${jobId} step "${step.name}" passes ${key}, which the action does not declare`);
        }
      }
    }
  }
  assert.ok(sharedCount >= 42, `expected at least 42 shared download steps, found ${sharedCount}`);
  let rawCount = 0;
  for (const file of readdirSync(WORKFLOWS_DIR).filter(name => /\.ya?ml$/i.test(name))) {
    const text = readFileSync(join(WORKFLOWS_DIR, file), 'utf8');
    rawCount += (text.match(/['"]?uses['"]?\s*:\s*['"]?\.\/\.github\/actions\/download-artifact\b/g) || []).length;
  }
  assert.equal(sharedCount, rawCount, 'every use of the shared download action must be a step this test reads');
});

test('no workflow or other action names actions/download-artifact, whatever its YAML style', () => {
  for (const file of readdirSync(WORKFLOWS_DIR).filter(name => /\.ya?ml$/i.test(name))) {
    assert.doesNotMatch(
      readFileSync(join(WORKFLOWS_DIR, file), 'utf8'),
      /actions\/download-artifact@/i,
      `${file} names actions/download-artifact; download through ${SHARED_DOWNLOAD_USES}`,
    );
  }
  const actionsDir = join(REPO_ROOT, '.github/actions');
  for (const dir of readdirSync(actionsDir)) {
    if (dir === 'download-artifact') continue;
    for (const name of ['action.yml', 'action.yaml']) {
      let text;
      try {
        text = readFileSync(join(actionsDir, dir, name), 'utf8');
      } catch {
        continue;
      }
      assert.doesNotMatch(text, /actions\/download-artifact@/i, `.github/actions/${dir}/${name} names actions/download-artifact`);
    }
  }
});

test('pr.yml downloads keep action-version v7 and all other workflows default to v8', () => {
  const workflows = loadWorkflows();
  for (const [file, jobs] of workflows) {
    for (const [jobId, { steps }] of jobs) {
      for (const step of steps) {
        if (step.uses !== SHARED_DOWNLOAD_USES) continue;
        if (file === 'pr.yml') {
          assert.equal(step.with['action-version'], 'v7', `pr.yml job ${jobId} step "${step.name}" must keep action-version: v7`);
        } else {
          assert.equal(step.with['action-version'], undefined, `${file} job ${jobId} step "${step.name}" must use the default v8 pin`);
        }
      }
    }
  }
});

// Every input of the pinned actions/download-artifact action.yml, with its
// default there; v7 has all but skip-decompress and digest-mismatch.
const DOWNLOAD_INPUT_DEFAULTS = {
  name: '',
  'artifact-ids': '',
  path: '',
  pattern: '',
  'merge-multiple': 'false',
  'github-token': '',
  repository: '${{ github.repository }}',
  'run-id': '${{ github.run_id }}',
  'skip-decompress': 'false',
  'digest-mismatch': 'error',
};
const DOWNLOAD_V8_ONLY = ['skip-decompress', 'digest-mismatch'];

test('download action pins both download-artifact SHAs, forwards every input to every try, and retries once fatally', () => {
  const text = readFileSync(DOWNLOAD_ACTION_PATH, 'utf8');
  const inputs = parseActionSection(text, 'inputs');
  const outputs = parseActionSection(text, 'outputs');
  const steps = parseActionSteps(text);

  assert.deepEqual(
    [...inputs.keys()].sort(),
    [...Object.keys(DOWNLOAD_INPUT_DEFAULTS), 'action-version'].sort(),
    'the action must declare every input of actions/download-artifact and action-version',
  );
  for (const [key, def] of Object.entries({ ...DOWNLOAD_INPUT_DEFAULTS, 'action-version': 'v8' })) {
    assert.equal(inputs.get(key).default, def, `input ${key} default must be ${JSON.stringify(def)}`);
    assert.notEqual(inputs.get(key).required, 'true', `input ${key} must not be required`);
  }
  assert.equal(
    outputs.get('download-path')?.value,
    `\${{ ${['retry-v8', 'retry-v7', 'first-v8', 'first-v7'].map(id => `steps.${id}.outputs.download-path`).join(' || ')} }}`,
    'download-path must come from the try that downloaded',
  );

  const byId = new Map(steps.filter(s => s.id).map(s => [s.id, s]));
  const marker = byId.get('cancelled-at-start');
  assert.ok(marker, 'action.yml must note a job cancelled before the download');
  assert.equal(marker.if, 'cancelled()', 'the marker must run only in a job already cancelled');
  assert.equal(marker.shell, 'bash');

  const validateStep = steps.find(s => /Validate action version/.test(s.name || ''));
  assert.ok(validateStep, 'action.yml must refuse an unsupported action-version');
  assert.equal(
    validateStep.if,
    "${{ (!cancelled() || steps.cancelled-at-start.outcome == 'success') && ((inputs.action-version != 'v8' && inputs.action-version != 'v7') || (inputs.action-version == 'v7' && (inputs.skip-decompress != 'false' || inputs.digest-mismatch != 'error'))) }}",
  );
  assert.match(validateStep.run || '', /exit 1/);

  const waitStep = steps.find(s => /sleep \d+/.test(s.run || ''));
  assert.ok(waitStep, 'action.yml must pause before retrying');
  assert.equal(waitStep.shell, 'bash', 'pause step must use bash for Linux/macOS/Windows portability');
  assert.equal(waitStep.run.trim(), 'exec sleep 10', 'the pause must be 10 seconds, in the step\'s own process so a cancel ends it');
  assert.equal(waitStep.if, "${{ !cancelled() && (steps.first-v8.outcome == 'failure' || steps.first-v7.outcome == 'failure') }}");

  for (const [ver, uses] of [
    ['v8', DOWNLOAD_V8_USES],
    ['v7', DOWNLOAD_V7_USES],
  ]) {
    const first = byId.get(`first-${ver}`);
    const retry = byId.get(`retry-${ver}`);
    assert.ok(first, `missing first-${ver} step`);
    assert.ok(retry, `missing retry-${ver} step`);
    assert.equal(first.uses, uses);
    assert.equal(retry.uses, uses);
    assert.equal(first['continue-on-error'], 'true', `first-${ver} must set continue-on-error: true`);
    assert.equal(retry['continue-on-error'], 'true', `retry-${ver} hands its failure to the report step`);
    const v7Guard = ver === 'v7' ? " && inputs.skip-decompress == 'false' && inputs.digest-mismatch == 'error'" : '';
    assert.equal(
      first.if,
      `\${{ (!cancelled() || steps.cancelled-at-start.outcome == 'success') && inputs.action-version == '${ver}'${v7Guard} }}`,
      `first-${ver} must run for its own version unless the job was cancelled after the calling step started`,
    );
    assert.equal(retry.if, `\${{ !cancelled() && steps.first-${ver}.outcome == 'failure' }}`);
    const forwarded = Object.keys(DOWNLOAD_INPUT_DEFAULTS).filter(key => ver === 'v8' || !DOWNLOAD_V8_ONLY.includes(key));
    for (const step of [first, retry]) {
      assert.deepEqual(Object.keys(step.with).sort(), [...forwarded].sort(), `${step.id} must pass exactly the inputs ${ver} has`);
      for (const key of forwarded) {
        assert.equal(step.with[key], `\${{ inputs.${key} }}`, `${step.id} must forward ${key}`);
      }
    }
  }
});

test('the download steps run marker, version check, first tries, pause, second tries, report', () => {
  const steps = parseActionSteps(readFileSync(DOWNLOAD_ACTION_PATH, 'utf8'));
  const at = id => steps.findIndex(s => s.id === id);
  const validate = steps.findIndex(s => /Validate action version/.test(s.name || ''));
  const pause = steps.findIndex(s => /sleep \d+/.test(s.run || ''));
  const report = steps.findIndex(s => /Report a retried download/.test(s.name || ''));
  assert.equal(at('cancelled-at-start'), 0, 'the marker must come first');
  assert.ok(at('cancelled-at-start') < validate, 'the version check must follow the marker');
  for (const ver of ['v8', 'v7']) {
    assert.ok(validate < at(`first-${ver}`), `the version check must precede first-${ver}`);
    assert.ok(at(`first-${ver}`) < pause, `first-${ver} must precede the pause`);
    assert.ok(pause < at(`retry-${ver}`), `the pause must precede retry-${ver}`);
    assert.ok(at(`retry-${ver}`) < report, `retry-${ver} must precede the report`);
  }
  assert.equal(report, steps.length - 1, 'the report step must come last');
  assert.equal(steps.length, 8, 'marker, version check, two first tries, pause, two second tries, report');
});

test('the download report warns on a recovered download and fails the step after two failed tries', () => {
  const steps = parseActionSteps(readFileSync(DOWNLOAD_ACTION_PATH, 'utf8'));
  const report = steps.find(s => /Report a retried download/.test(s.name || ''));
  assert.ok(report, 'action.yml must report the second try');
  assert.equal(report.shell, 'bash');
  assert.equal(report.if, "${{ always() && (steps.first-v8.outcome == 'failure' || steps.first-v7.outcome == 'failure') }}", 'a failed first try must fail the step whenever the cancel came');
  assert.equal(report['continue-on-error'], undefined, 'the report step must fail the download step');
  assert.equal(report.env?.ARTIFACT_NAME, '${{ inputs.name }}');
  assert.equal(report.env?.ARTIFACT_IDS, '${{ inputs.artifact-ids }}');
  assert.equal(report.env?.ARTIFACT_PATTERN, '${{ inputs.pattern }}');
  assert.equal(report.env?.RECOVERED, "${{ steps.retry-v8.outcome == 'success' || steps.retry-v7.outcome == 'success' }}");
  assert.equal(report.env?.RETRIED, "${{ steps.retry-v8.outcome == 'failure' || steps.retry-v7.outcome == 'failure' }}");
  const lines = (report.run || '').split('\n').map(line => line.trim()).filter(Boolean);
  const ifAt = lines.indexOf('if [ "$RECOVERED" = true ]; then');
  assert.ok(ifAt > 0, 'the report must name what it downloaded before it decides');
  assert.match(lines.slice(0, ifAt).join('\n'), /what="artifact \$ARTIFACT_NAME"[\s\S]*\$ARTIFACT_IDS[\s\S]*\$ARTIFACT_PATTERN[\s\S]*every artifact of the run/);
  const tail = lines.slice(ifAt);
  assert.match(tail[1], /^echo "::warning title=Artifact download retried::.*\$what.*downloaded \$it\."$/);
  assert.equal(tail[2], 'elif [ "$RETRIED" = true ]; then');
  assert.match(tail[3], /^echo "::error title=Artifact download failed::Both tries to download \$what failed/);
  assert.equal(tail[4], 'exit 1', 'two failed tries must fail the step');
  assert.equal(tail[5], 'else', 'a cancel before the second try finished');
  assert.match(tail[6], /^echo "::error title=Artifact download failed::.*\$what.*cancelled before a second try/);
  assert.equal(tail[7], 'exit 1', 'a first try with no second try must fail the step');
  assert.equal(tail[8], 'fi');
  assert.equal(tail.length, 9);
  const say = env => {
    const r = spawnSync('bash', ['-c', report.run], {
      env: { PATH: process.env.PATH, ARTIFACT_NAME: '', ARTIFACT_IDS: '', ARTIFACT_PATTERN: '', RECOVERED: 'false', RETRIED: 'false', ...env },
      encoding: 'utf8',
    });
    return [r.status, r.stdout.trim()];
  };
  assert.deepEqual(say({ ARTIFACT_NAME: 'build-pr', RECOVERED: 'true' }),
    [0, '::warning title=Artifact download retried::The first try to download artifact build-pr failed; the second try downloaded it.']);
  assert.deepEqual(say({ ARTIFACT_PATTERN: 'fixture-*', RECOVERED: 'true' }),
    [0, '::warning title=Artifact download retried::The first try to download the artifacts matching fixture-* failed; the second try downloaded them.']);
  assert.deepEqual(say({ ARTIFACT_IDS: '1,2', RECOVERED: 'true' }),
    [0, '::warning title=Artifact download retried::The first try to download the artifacts with IDs 1,2 failed; the second try downloaded them.']);
  assert.deepEqual(say({ RETRIED: 'true' }),
    [1, '::error title=Artifact download failed::Both tries to download every artifact of the run failed; see the errors above.']);
  assert.deepEqual(say({ ARTIFACT_NAME: 'build-pr' }),
    [1, '::error title=Artifact download failed::The first try to download artifact build-pr failed; the job was cancelled before a second try downloaded it.']);
  assert.deepEqual(say({ ARTIFACT_PATTERN: 'a%b\r\n::add-mask::x', RETRIED: 'true' }),
    [1, '::error title=Artifact download failed::Both tries to download the artifacts matching a%25b%0D%0A::add-mask::x failed; see the errors above.'],
    'a value must not end the workflow command or start another');
  for (const step of steps) {
    if (/^(first-v[78]|cancelled-at-start)$/.test(step.id || '') || step === report || /Validate action version/.test(step.name || '')) continue;
    assert.doesNotMatch(step.if || '', /always\(\)/, `step "${step.name}" must not run in a cancelled job`);
    assert.match(step.if || '', /^\$\{\{ !cancelled\(\) && /, `step "${step.name}" must skip in a cancelled job`);
  }
});

test('ci.yml readers of steps.download-build.outcome still name a shared download step', () => {
  const jobs = loadWorkflows().get('ci.yml');
  let readers = 0;
  for (const [jobId, { steps }] of jobs) {
    const readersHere = steps.filter(s => /steps\.download-build\.outcome == 'success'/.test(s.if || ''));
    if (!readersHere.length) continue;
    readers += readersHere.length;
    const download = steps.find(s => s.id === 'download-build');
    assert.ok(download, `ci.yml job ${jobId} reads steps.download-build without such a step`);
    assert.equal(download.uses, SHARED_DOWNLOAD_USES, `ci.yml job ${jobId} step download-build must use the shared action`);
    assert.equal(download['continue-on-error'], undefined, 'download-build must fail its job when both tries fail');
  }
  assert.equal(readers, 4, 'expected four readers of steps.download-build.outcome');
});
