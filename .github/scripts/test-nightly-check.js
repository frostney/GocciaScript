// Runs the `check` step of nightly.yml, which chooses the build a nightly publishes, against a `gh` that answers from
// a list of commits, runs and branches instead of GitHub.
const { describe, test } = require('node:test');
const assert = require('node:assert/strict');
const { mkdtempSync, readFileSync, writeFileSync, rmSync } = require('node:fs');
const { tmpdir } = require('node:os');
const { join, resolve } = require('node:path');
const { spawn } = require('node:child_process');

const WORKFLOW = resolve(__dirname, '../workflows/nightly.yml');

function checkStep() {
  const lines = readFileSync(WORKFLOW, 'utf8').split('\n');
  const id = lines.findIndex((line) => line.trim() === 'id: check');
  const next = lines.findIndex((line, i) => i > id && line.trim().startsWith('- '));
  const run = lines.findIndex((line, i) => i > id && line.trim() === 'run: |');
  assert.ok(id > 0 && run > id && run < next, 'nightly.yml has a step with the id check and a `run: |`');
  const indent = lines[run].search(/\S/) + 2;
  const body = [];
  for (const line of lines.slice(run + 1)) {
    if (line.trim() !== '' && line.search(/\S/) < indent) break;
    body.push(line.slice(indent));
  }
  return body.join('\n');
}

const GH = `#!/usr/bin/env node
const { readFileSync } = require('node:fs');
const { spawnSync } = require('node:child_process');
const github = JSON.parse(readFileSync(process.env.GITHUB_STATE, 'utf8'));
const args = process.argv.slice(2);
const path = args.find((arg) => arg.startsWith('repos/')).replace(/^repos\\/[^/]+\\/[^/]+\\//, '');
const url = new URL(path, 'http://github/');
const query = url.searchParams;
const fail = (message) => { console.error('gh: ' + message); process.exit(1); };
let answer, match;
if (github.broken && path.includes(github.broken)) fail('Server Error (HTTP 502)');
if (url.pathname === '/releases/tags/nightly') {
  if (github.release === undefined) fail('Not Found (HTTP 404)');
  answer = { body: github.release };
} else if (url.pathname === '/commits') {
  const size = Number(query.get('per_page'));
  const from = (Number(query.get('page') ?? 1) - 1) * size;
  answer = github.commits.slice(from, from + size).map((sha) => ({ sha }));
} else if (url.pathname === '/contents/.github') {
  answer = [{ name: 'workflows', type: 'dir', sha: github.trees[query.get('ref')] ?? 'tree-main' }];
} else if (url.pathname.startsWith('/git/matching-refs/heads/nightly-workflows/')) {
  answer = github.kept.map((tree) => ({ ref: 'refs/heads/nightly-workflows/' + tree }));
} else if (url.pathname === '/actions/workflows/ci.yml/runs') {
  answer = { workflow_runs: github.runs.filter((run) => run.head_sha === query.get('head_sha')) };
} else if ((match = /^\\/actions\\/runs\\/(\\d+)\\/artifacts$/.exec(url.pathname))) {
  answer = { artifacts: [
    { name: 'gocciascript-x86_64-linux', expired: github.expired.includes(Number(match[1])) },
    { name: 'gocciascript-release-x86_64-linux', expired: false },
    { name: 'gocciascript-ffi-fixture-x86_64-linux', expired: false },
  ] };
} else if ((match = /^\\/compare\\/(\\w+)\\.\\.\\.(\\w+)$/.exec(url.pathname))) {
  const [base, head] = [github.commits.indexOf(match[1]), github.commits.indexOf(match[2])];
  answer = { status: base < 0 ? 'diverged' : head < base ? 'ahead' : head === base ? 'identical' : 'behind' };
} else fail('unexpected request: ' + path);
const jq = spawnSync('jq', ['-r', args[args.indexOf('--jq') + 1]], { input: JSON.stringify(answer), encoding: 'utf8' });
process.stdout.write(jq.stdout);
process.stderr.write(jq.stderr);
process.exit(jq.status);
`;

/** The nth newest commit on main, counted from 0. */
const sha = (n) => (n + 1).toString(16).padStart(40, '0');
const main = (count) => Array.from({ length: count }, (_, n) => sha(n));
const notes = (commit) => `Automated nightly build from https://github.com/frostney/GocciaScript/commit/${commit}.`;
const passed = (n, id, more = {}) => ({
  id, head_sha: sha(n), conclusion: 'success', event: 'workflow_dispatch', head_branch: 'main',
  created_at: `2026-01-01T00:00:${String(id % 60).padStart(2, '0')}Z`, ...more,
});

async function check(state, event = 'schedule') {
  const dir = mkdtempSync(join(tmpdir(), 'nightly-check-'));
  try {
    writeFileSync(join(dir, 'gh'), GH, { mode: 0o755 });
    writeFileSync(join(dir, 'state.json'), JSON.stringify({ trees: {}, kept: [], runs: [], expired: [], ...state }));
    writeFileSync(join(dir, 'output'), '');
    const step = spawn('bash', ['--noprofile', '--norc', '-eo', 'pipefail', '-c', checkStep()], {
      cwd: dir,
      env: {
        ...process.env, PATH: `${dir}:${process.env.PATH}`, GITHUB_STATE: join(dir, 'state.json'),
        GITHUB_OUTPUT: join(dir, 'output'), GITHUB_REPOSITORY: 'frostney/GocciaScript',
        GITHUB_EVENT_NAME: event, GH_TOKEN: 'none',
      },
    });
    let log = '';
    for (const stream of [step.stdout, step.stderr]) stream.setEncoding('utf8').on('data', (text) => { log += text; });
    const status = await new Promise((done, failed) => step.on('close', done).on('error', failed));
    const output = Object.fromEntries(
      readFileSync(join(dir, 'output'), 'utf8').trim().split('\n').filter(Boolean).map((line) => line.split('=')),
    );
    return { status, log, ...output };
  } finally {
    rmSync(dir, { recursive: true, force: true });
  }
}

const publishes = (result, n, id) => {
  assert.equal(result.status, 0, result.log);
  assert.deepEqual([result.skip, result.head_sha, result.run_id], ['false', sha(n), String(id)], result.log);
};
const skips = (result, reason) => {
  assert.equal(result.status, 0, result.log);
  assert.equal(result.skip, 'true', result.log);
  assert.match(result.log, reason);
};

// Side by side: a case starts `gh` once for every commit it looks at
describe('the build a nightly publishes', { concurrency: 4 }, () => {
  for (const position of [0, 29, 30, 45, 99, 100, 150]) {
    test(`a passing commit ${position} merges behind main is published`, async () => {
      const state = { commits: main(400), release: notes(sha(position + 10)), runs: [passed(position, 7)] };
      publishes(await check(state), position, 7);
    });
  }

  test('the newest of several passing commits is published', async () => {
    const runs = [passed(50, 9), passed(40, 8), passed(20, 7, { conclusion: 'failure' })];
    publishes(await check({ commits: main(400), release: notes(sha(60)), runs }), 40, 8);
  });

  test('the newest passing run of a commit is used, not a newer cancelled one', async () => {
    const runs = [passed(40, 8), passed(40, 3), passed(40, 10, { conclusion: 'cancelled' })];
    publishes(await check({ commits: main(400), release: notes(sha(60)), runs }), 40, 8);
  });

  test('no passing run since the last nightly: nothing is published', async () => {
    const state = { commits: main(400), release: notes(sha(43)) };
    skips(await check(state), /None of these 44 commits has a successful CI run/);
    skips(await check({ ...state, runs: [passed(43, 5)] }), /is identical relative to the last nightly/);
  });

  test('a run by hand counts on main only, and a push run counts for a tag too', async () => {
    const state = { commits: main(400), release: notes(sha(43)) };
    skips(await check({ ...state, runs: [passed(35, 5, { head_branch: 'other' })] }), /None of these 44 commits/);
    for (const head_branch of ['main', '1.0.0']) {
      publishes(await check({ ...state, runs: [passed(35, 5, { event: 'push', head_branch })] }), 35, 5);
    }
  });

  test('commits before the last nightly are not looked at', async () => {
    const state = { commits: main(400), release: notes(sha(43)), runs: [passed(44, 5)] };
    skips(await check(state), /None of these 44 commits/);
  });

  describe('a last nightly that is not on main', { concurrency: 2 }, () => {
    const state = { commits: main(400), release: notes('f'.repeat(40)) };
    const limit = /Looking at the newest 300 commits on main only: the last nightly \(f{40}\) is not among them/;

    test('the 300th newest commit is found, and the log names the limit', async () => {
      const found = await check({ ...state, runs: [passed(299, 5)] });
      publishes(found, 299, 5);
      assert.match(found.log, limit);
    });

    test('the one before it is not', async () => {
      const beyond = await check({ ...state, runs: [passed(300, 5)] });
      skips(beyond, /None of these 300 commits/);
      assert.match(beyond.log, limit);
    });
  });

  test('a main with fewer commits than a page is walked to its end', async () => {
    publishes(await check({ commits: main(12), runs: [passed(11, 5)] }), 11, 5);
  });

  test('without a nightly release, or with one that names no commit, a passing build is published', async () => {
    publishes(await check({ commits: main(400), runs: [passed(45, 5)] }), 45, 5);
    publishes(await check({ commits: main(400), release: 'no commit', runs: [passed(45, 5)] }), 45, 5);
  });

  test('a release that cannot be read stops the step', async () => {
    const result = await check({ commits: main(400), broken: 'releases/', runs: [passed(3, 5)] });
    assert.notEqual(result.status, 0);
    assert.match(result.log, /Could not read the nightly release/);
  });

  describe('any other request that fails stops the step', { concurrency: 4 }, () => {
    const requests = [
      'commits?', '&page=2', `contents/.github?ref=${sha(0)}`, `contents/.github?ref=${sha(3)}`, 'git/matching-refs/',
      'actions/workflows/', 'actions/runs/', 'compare/',
    ];
    for (const broken of requests) {
      test(broken, async () => {
        const result = await check({ commits: main(400), release: notes(sha(150)), broken, runs: [passed(3, 5)] });
        assert.notEqual(result.status, 0, result.log);
        assert.equal(result.skip, undefined, result.log);
      });
    }
  });

  test('a run by hand publishes the last nightly\'s own commit again', async () => {
    const state = { commits: main(400), release: notes(sha(43)), runs: [passed(43, 5)] };
    publishes(await check(state, 'workflow_dispatch'), 43, 5);
  });

  test('a commit with other workflow files is passed over unless a branch keeps them', async () => {
    const trees = { [sha(35)]: 'tree-old' };
    const state = { commits: main(400), release: notes(sha(60)), runs: [passed(35, 5)], trees };
    skips(await check(state), /nothing to publish, and the nightly release was not changed/);
    publishes(await check({ ...state, kept: ['tree-old'] }), 35, 5);
    publishes(await check({ ...state, runs: [passed(35, 5), passed(40, 4)] }), 40, 4);
  });

  test('expired builds are not published, whatever else the run still has', async () => {
    const state = { commits: main(400), release: notes(sha(60)), runs: [passed(35, 5)], expired: [5] };
    skips(await check(state), /have expired/);
    skips(await check(state, 'workflow_dispatch'), /have expired/);
  });
});
