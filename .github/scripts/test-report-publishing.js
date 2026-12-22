const { test } = require('node:test');
const assert = require('node:assert/strict');
const { mkdtempSync, writeFileSync, readFileSync, readdirSync, rmSync } = require('node:fs');
const { tmpdir } = require('node:os');
const { join, resolve } = require('node:path');
const { spawnSync } = require('node:child_process');
const upsert = require('./upsert-pr-comment.js');

test('report comments find current and legacy markers on later pages', async () => {
  for (const previous of [null, '<!-- current --> old', '<!-- legacy --> old']) {
    const calls = [];
    const github = { rest: { issues: {
      listComments: async ({ page = 1, ...issue }) => {
        assert.deepEqual(issue, { owner: 'owner', repo: 'repo', issue_number: 7 });
        return { data: page === 1 ? [{ id: 1, body: 'unrelated' }] : [{ id: 2, body: previous }] };
      },
      createComment: async args => calls.push(['create', args]),
      updateComment: async args => calls.push(['update', args]),
    } }, paginate: async (method, issue) => {
      assert.equal(method, github.rest.issues.listComments);
      const first = await method(issue);
      const second = await method({ ...issue, page: 2 });
      return [...first.data, ...second.data];
    } };
    await upsert({ github, context: { repo: { owner: 'owner', repo: 'repo' }, issue: { number: 7 } },
      body: '<!-- current --> new', markers: ['<!-- current -->', '<!-- legacy -->'] });
    assert.deepEqual(calls, [[previous ? 'update' : 'create', {
      owner: 'owner', repo: 'repo', ...(previous ? { comment_id: 2 } : { issue_number: 7 }),
      body: '<!-- current --> new',
    }]]);
  }
});

test('report launcher skips missing tokens, shares installation, and preserves failures and arguments', () => {
  const dir = mkdtempSync(join(tmpdir(), 'goccia-publish-'));
  try {
    const log = join(dir, 'calls.jsonl');
    writeFileSync(join(dir, 'bun'), `#!/usr/bin/env node
require('node:fs').appendFileSync(process.env.PUBLISH_TEST_LOG, JSON.stringify({ args: process.argv.slice(2), cwd: process.cwd() }) + '\\n');
process.exit(Number(process.argv[2] === 'install' ? process.env.INSTALL_EXIT : process.env.PUBLISH_EXIT) || 0);
`, { mode: 0o755 });
    const env = { ...process.env, PATH: `${dir}:${process.env.PATH}`, RUNNER_TEMP: dir,
      PUBLISH_TEST_LOG: log, BLOB_READ_WRITE_TOKEN: '', INSTALL_EXIT: '0', PUBLISH_EXIT: '0' };
    const run = () => spawnSync('bash', [resolve(__dirname, 'publish-website-report.sh'),
      'run', 'publish-awfy', '../report with spaces.json'], { env, encoding: 'utf8' });
    assert.equal(run().status, 0);
    assert.throws(() => readFileSync(log), { code: 'ENOENT' });
    env.BLOB_READ_WRITE_TOKEN = 'test-token';
    env.INSTALL_EXIT = '17';
    assert.equal(run().status, 17);
    env.INSTALL_EXIT = '0';
    assert.equal(run().status, 0);
    env.PUBLISH_EXIT = '23';
    assert.equal(run().status, 23);
    const calls = readFileSync(log, 'utf8').trim().split('\n').map(JSON.parse);
    assert.deepEqual(calls.map(c => c.args), [
      ['install', '--frozen-lockfile'], ['install', '--frozen-lockfile'],
      ['run', 'publish-awfy', '../report with spaces.json'],
      ['run', 'publish-awfy', '../report with spaces.json'],
    ]);
    assert.ok(calls.every(c => c.cwd === resolve(__dirname, '../../website')));
  } finally {
    rmSync(dir, { recursive: true, force: true });
  }
});

// Job-level `if:` conditions, by workflow file and job id. Workflows indent
// jobs by two spaces and job keys by four; a block scalar continues on deeper
// lines.
function jobConditions(workflowPath) {
  const lines = readFileSync(workflowPath, 'utf8').split('\n');
  const conditions = new Map();
  let inJobs = false;
  let job = null;
  for (let index = 0; index < lines.length; index += 1) {
    const line = lines[index];
    if (/^\S/.test(line)) {
      inJobs = line.startsWith('jobs:');
      job = null;
      continue;
    }
    if (!inJobs) continue;
    const jobMatch = /^ {2}([\w-]+):\s*$/.exec(line);
    if (jobMatch) {
      job = jobMatch[1];
      continue;
    }
    const ifMatch = /^ {4}if:(.*)$/.exec(line);
    if (job && ifMatch) {
      let condition = ifMatch[1];
      while (index + 1 < lines.length && /^ {5,}\S/.test(lines[index + 1])) {
        index += 1;
        condition += `\n${lines[index]}`;
      }
      conditions.set(job, condition.trim());
    }
  }
  return conditions;
}

test('workflow jobs that run after a failed dependency skip a cancelled run', () => {
  const workflows = resolve(__dirname, '../workflows');
  for (const file of readdirSync(workflows).filter(name => /\.ya?ml$/.test(name))) {
    for (const [job, condition] of jobConditions(join(workflows, file))) {
      assert.doesNotMatch(condition, /\balways\(\)/,
        `${file} job ${job} uses always(), which also runs it in a cancelled run; use !cancelled()`);
    }
  }
  const pr = jobConditions(join(workflows, 'pr.yml'));
  for (const job of [
    'web-tooling-report', 'test262-merge',
    'awfy-comment', 'jetstream-comment', 'web-tooling-comment', 'timing-comment', 'test262-comment',
  ]) {
    assert.match(pr.get(job) ?? '', /!cancelled\(\)/,
      `pr.yml job ${job} must still run after a failed dependency in a run that was not cancelled`);
  }
});

// Steps that use actions/github-script, each with the `retries` input of its
// `with:` block. A step starts at six spaces, its keys sit at eight and its
// inputs at ten; the script is a block scalar on deeper lines, so a `retries:`
// inside it does not count.
function githubScriptSteps(workflowPath) {
  const steps = [];
  let step = null;
  const close = () => {
    if (step && step.usesScript) steps.push(step);
    step = null;
  };
  for (const line of readFileSync(workflowPath, 'utf8').split('\n')) {
    if (/^ {6}- /.test(line)) {
      close();
      step = { name: null, usesScript: false, retries: 0 };
    } else if (/^ {0,6}\S/.test(line)) {
      close();
      continue;
    }
    if (!step) continue;
    const key = /^ {6}(?:- | {2})(name|uses): *(.*)$/.exec(line);
    if (key && key[1] === 'name') step.name = key[2];
    if (key && key[1] === 'uses' && key[2].startsWith('actions/github-script@')) step.usesScript = true;
    const retries = /^ {10}retries: *['"]?(\d+)['"]? *(?:#.*)?$/.exec(line);
    if (retries) step.retries = Number(retries[1]);
  }
  close();
  return steps;
}

test('github-script steps try a failed GitHub API request again', () => {
  const workflows = resolve(__dirname, '../workflows');
  for (const file of readdirSync(workflows).filter(name => /\.ya?ml$/.test(name))) {
    const path = join(workflows, file);
    const steps = githubScriptSteps(path);
    const uses = readFileSync(path, 'utf8').split('\n')
      .filter(line => /^\s*(?:- )?uses: *actions\/github-script@/.test(line)).length;
    assert.equal(steps.length, uses,
      `${file} names actions/github-script ${uses} times, but this test read ${steps.length} steps that use it`);
    for (const step of steps) {
      assert.ok(step.retries >= 1,
        `${file} step "${step.name}" uses actions/github-script without \`retries\`, so one 5xx answer from GitHub's API fails its job`);
    }
  }
});
