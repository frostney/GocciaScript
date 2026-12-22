const { test } = require('node:test');
const assert = require('node:assert/strict');
const supersede = require('./supersede-main-runs.js');

const HOUR = 60 * 60 * 1000;
const NOW = Date.parse('2026-12-22T19:00:00Z');
const at = hoursAgo => new Date(NOW - hoursAgo * HOUR).toISOString();

// A repository whose main history is the commits c1, c2, ... in order, each a
// descendant of the one before; `d1` has diverged from them. `trees` maps a
// commit (and `main`) to its `.github/workflows` tree SHA. `fail` names API
// methods that throw.
function fakeRepo({ runs, trees = {}, fail = [], ownId = 100, listsOwn = true }) {
  const order = sha => (/^c(\d+)$/.exec(sha) || [])[1];
  const calls = { cancelled: [], warnings: [], info: [], sleeps: 0, listed: [] };
  const guard = (name, fn) => async args => {
    if (fail.includes(name)) throw new Error(`${name} failed`);
    return fn(args);
  };
  const github = { rest: {
    actions: {
      getWorkflowRun: guard('getWorkflowRun', async ({ owner, repo, run_id }) => {
        assert.deepEqual([owner, repo], ['owner', 'repo']);
        return { data: { workflow_id: 7, ...runs.find(r => r.id === run_id) } };
      }),
      listWorkflowRuns: async args => {
        const name = args.status ? 'listWorkflowRuns:status' : 'listWorkflowRuns:created';
        if (fail.includes(name) || fail.includes(`listWorkflowRuns:${args.status}`)) throw new Error(`${name} failed`);
        assert.equal(args.workflow_id, 7);
        assert.equal(args.branch, 'main');
        assert.equal(args.event, 'push');
        calls.listed.push(args.status ?? args.created);
        if (args.status) return { data: { workflow_runs: runs.filter(r => r.status === args.status) } };
        // Newest first, in pages, as the API answers.
        const page = args.page ?? 1;
        const selected = runs.filter(r => Date.parse(r.created_at) >= Date.parse(args.created.slice(2)))
          .filter(r => listsOwn || r.id !== ownId)
          .sort((a, b) => Date.parse(b.created_at) - Date.parse(a.created_at))
          .slice((page - 1) * args.per_page, page * args.per_page);
        return { data: { workflow_runs: selected } };
      },
      cancelWorkflowRun: guard('cancelWorkflowRun', async ({ run_id }) => { calls.cancelled.push(run_id); }),
    },
    repos: {
      compareCommitsWithBasehead: guard('compare', async ({ basehead }) => {
        const [base, head] = basehead.split('...');
        if (base === head) return { data: { status: 'identical' } };
        if (!order(base) || !order(head)) return { data: { status: 'diverged' } };
        return { data: { status: Number(order(head)) > Number(order(base)) ? 'ahead' : 'behind' } };
      }),
      getContent: guard('getContent', async ({ path, ref }) => {
        assert.equal(path, '.github');
        return { data: [{ name: 'scripts', type: 'dir', sha: 's' }, { name: 'workflows', type: 'dir', sha: trees[ref] ?? 'T1' }] };
      }),
    },
  } };
  const own = runs.find(r => r.id === ownId);
  const context = { repo: { owner: 'owner', repo: 'repo' }, runId: ownId, sha: own.head_sha };
  const core = {
    info: m => calls.info.push(m),
    warning: m => calls.warnings.push(m),
  };
  const run = () => supersede({ github, context, core, now: NOW, sleep: async () => { calls.sleeps++; } });
  return { run, calls };
}

const run = (id, sha, createdHoursAgo, extra = {}) => ({
  id, head_sha: sha, status: 'in_progress', conclusion: null,
  created_at: at(createdHoursAgo), run_started_at: at(createdHoursAgo), ...extra,
});
const done = (id, sha, createdHoursAgo, conclusion) =>
  run(id, sha, createdHoursAgo, { status: 'completed', conclusion });

test('the protection window is three hours', () => {
  assert.equal(supersede.PROTECT_AFTER_HOURS, 3);
});

test('with a recent success, older runs are cancelled and nothing is protected', async () => {
  const { run: go, calls } = fakeRepo({ runs: [
    done(1, 'c1', 2, 'success'),
    run(2, 'c2', 1.5), run(3, 'c3', 1), run(100, 'c4', 0),
  ] });
  await go();
  assert.deepEqual(calls.cancelled.sort(), [2, 3]);
  assert.deepEqual(calls.warnings, []);
  assert.equal(calls.sleeps, 0);
});

test('a run cancels itself when a newer main commit is in flight and holds the job five minutes', async () => {
  const { run: go, calls } = fakeRepo({ runs: [
    done(1, 'c1', 2, 'success'),
    run(100, 'c2', 0.2), run(5, 'c3', 0.1),
  ] });
  await go();
  assert.deepEqual(calls.cancelled, [100]);
  assert.equal(calls.sleeps, 30);
  assert.deepEqual(calls.warnings, ['This run is still active five minutes after cancelling itself; continuing.']);
});

test('after three hours without a success, the earliest in-flight run is left to finish', async () => {
  // The 22 Dec 2026 pattern: a success at 07:56, then a push every half hour.
  const { run: go, calls } = fakeRepo({ runs: [
    done(1, 'c1', 12, 'success'),
    done(2, 'c2', 11, 'cancelled'), done(3, 'c3', 4, 'cancelled'),
    run(4, 'c4', 0.8), run(5, 'c5', 0.4), run(100, 'c6', 0),
  ] });
  await go();
  assert.deepEqual(calls.cancelled, [5]);
  assert.ok(calls.info.some(m => m.startsWith('Run 4 (c4) is protected')));
  assert.ok(calls.info.some(m => m.includes('Run 4 is for c4, an ancestor of c6, but it is protected')));
});

test('a protected run does not cancel itself when a newer commit is in flight', async () => {
  const { run: go, calls } = fakeRepo({ runs: [
    done(2, 'c2', 5, 'cancelled'),
    run(100, 'c3', 0.8), run(6, 'c4', 0.3), run(7, 'c5', 0.1),
  ] });
  await go();
  assert.deepEqual(calls.cancelled, []);
  assert.equal(calls.sleeps, 0);
  assert.ok(calls.info.some(m => m.includes('this run is protected; not cancelling it')));
});

test('a superseded run that is not the earliest still cancels itself while another is protected', async () => {
  const { run: go, calls } = fakeRepo({ runs: [
    done(2, 'c2', 5, 'cancelled'),
    run(4, 'c3', 0.8), run(100, 'c4', 0.3), run(7, 'c5', 0.1),
  ] });
  await go();
  assert.deepEqual(calls.cancelled, [100]);
  assert.equal(calls.sleeps, 30);
});

test('at most one run is protected: of two old in-flight runs only the earliest is kept', async () => {
  const { run: go, calls } = fakeRepo({ runs: [
    done(1, 'c1', 30, 'success'), done(2, 'c2', 6, 'failure'),
    run(3, 'c3', 1.0), run(4, 'c4', 0.9), run(100, 'c5', 0),
  ] });
  await go();
  assert.deepEqual(calls.cancelled, [4]);
});

test('a run on workflow files other than main\'s is not protected; the earliest run on main\'s is', async () => {
  // c4 changed .github/workflows, so main (and c5) have tree T2 and c3 still has T1.
  const { run: go, calls } = fakeRepo({
    runs: [done(1, 'c1', 6, 'cancelled'), run(3, 'c3', 1.0), run(4, 'c4', 0.6), run(100, 'c5', 0)],
    trees: { main: 'T2', c3: 'T1', c4: 'T2', c5: 'T2' },
  });
  await go();
  assert.deepEqual(calls.cancelled, [3]);
  assert.ok(calls.info.some(m => m.startsWith('Run 3 (c3) is not on main\'s workflow files')));
  assert.ok(calls.info.some(m => m.startsWith('Run 4 (c4) is protected')));
});

test('a run queued since before the newest success, or for over a day, is never protected', async () => {
  // A run created on 7 Dec 2026 stayed queued with no jobs and could not be cancelled.
  for (const ghost of [run(9, 'c1', 20, { status: 'queued' }), run(9, 'c1', 30, { status: 'queued' })]) {
    const { run: go, calls } = fakeRepo({ runs: [
      ghost, done(2, 'c2', 10, ghost.created_at === at(20) ? 'success' : 'failure'),
      done(3, 'c3', 5, 'cancelled'), run(4, 'c4', 1), run(100, 'c5', 0),
    ] });
    await go();
    assert.deepEqual(calls.cancelled, [9]);
    assert.ok(calls.info.some(m => m.startsWith('Run 4 (c4) is protected')));
  }
});

test('a started run created before the newest success, or over a day ago, is never protected', async () => {
  // "Re-run all jobs" on an older commit keeps its created_at but starts again.
  for (const [old, success] of [
    [run(9, 'c2', 7, { run_started_at: at(1.5) }), done(3, 'c3', 6, 'success')],
    [run(9, 'c2', 30, { run_started_at: at(1.5) }), done(3, 'c3', 6, 'cancelled')],
  ]) {
    const { run: go, calls } = fakeRepo({ runs: [
      done(1, 'c1', 40, 'success'), old, success,
      done(4, 'c4', 5, 'cancelled'), run(5, 'c5', 1), run(100, 'c6', 0),
    ] });
    await go();
    assert.deepEqual(calls.cancelled, [9]);
    assert.ok(calls.info.some(m => m.startsWith('Run 5 (c5) is protected')));
  }
});

test('a re-run of a run created before the newest success neither starts the clock nor protects itself', async () => {
  const { run: go, calls } = fakeRepo({ runs: [
    run(100, 'c1', 9, { run_started_at: at(0) }), done(2, 'c2', 1, 'success'),
    run(3, 'c3', 0.5, { status: 'queued' }),
  ] });
  await go();
  assert.deepEqual(calls.cancelled, [100]);
  assert.ok(calls.info.some(m => m.includes('created at') && m.includes('under 3: no run is protected')));
});

test('this run starts the clock even when the listing of recent runs does not show it yet', async () => {
  const { run: go, calls } = fakeRepo({ listsOwn: false, runs: [
    done(1, 'c1', 30, 'success'), run(100, 'c2', 4), run(3, 'c3', 0.2),
  ] });
  await go();
  assert.deepEqual(calls.cancelled, []);
  assert.ok(calls.info.some(m => m.startsWith('Run 100 (c2) is protected')));
});

test('runs that started in the same second: the lower run id is protected, by every run', async () => {
  for (const ownId of [100, 101]) {
    const { run: go, calls } = fakeRepo({ ownId, runs: [
      done(1, 'c1', 6, 'cancelled'),
      run(100, 'c2', 1), run(101, 'c3', 1, { created_at: at(0.9) }), run(5, 'c4', 0.1),
    ] });
    await go();
    assert.ok(calls.info.some(m => m.startsWith('Run 100 (c2) is protected')), `as run ${ownId}`);
  }
});

test('the newest success is found past the first page of a busy day\'s runs', async () => {
  // 150 runs after the success: the API's first page of 100 does not reach it.
  const runs = [done(1, 'c1', 20, 'success')];
  for (let i = 0; i < 150; i++) runs.push(done(1000 + i, `c${2 + i}`, 19 - i * 0.12, 'cancelled'));
  runs.push(run(201, 'c200', 0.5), run(100, 'c201', 0));
  const { run: go, calls } = fakeRepo({ runs });
  await go();
  assert.ok(calls.info.some(m => m.startsWith('The newest successful main run was created at 2026-12-21T23:00:00.000Z')));
  assert.deepEqual(calls.cancelled, []);
});

test('a run still queued is never protected, however early it was created', async () => {
  const { run: go, calls } = fakeRepo({ runs: [
    done(1, 'c1', 6, 'success'), done(2, 'c2', 5, 'cancelled'),
    run(3, 'c3', 2, { status: 'queued' }), run(4, 'c4', 1), run(100, 'c5', 0),
  ] });
  await go();
  assert.deepEqual(calls.cancelled.sort(), [3]);
  assert.ok(calls.info.some(m => m.startsWith('Run 4 (c4) is protected')));
});

test('the clock counts from the newest of several successes', async () => {
  const { run: go, calls } = fakeRepo({ runs: [
    done(1, 'c1', 10, 'success'), done(2, 'c2', 9, 'cancelled'), done(3, 'c3', 2.5, 'success'),
    done(4, 'c4', 2, 'cancelled'), run(5, 'c5', 1), run(100, 'c6', 0),
  ] });
  await go();
  assert.deepEqual(calls.cancelled, [5]);
  assert.ok(calls.info.some(m => m.includes('under 3: no run is protected')));
});

test('a run on older workflow files than main\'s does not protect itself and is cancelled as superseded', async () => {
  // c4 changed .github/workflows after c3, the run doing the checking.
  const { run: go, calls } = fakeRepo({
    runs: [done(1, 'c1', 6, 'cancelled'), run(100, 'c3', 0.5), run(5, 'c4', 0.2)],
    trees: { main: 'T2', c3: 'T1', c4: 'T2' },
  });
  await go();
  assert.deepEqual(calls.cancelled, [100]);
  assert.ok(calls.info.some(m => m.startsWith('Run 5 (c4) is protected')));
});

test('the earliest run is the one that started earliest, so a re-run counts from its new start', async () => {
  const { run: go, calls } = fakeRepo({ runs: [
    done(1, 'c1', 6, 'cancelled'),
    run(2, 'c2', 2, { run_started_at: at(0.2) }), run(3, 'c3', 1), run(100, 'c4', 0),
  ] });
  await go();
  assert.deepEqual(calls.cancelled, [2]);
  assert.ok(calls.info.some(m => m.startsWith('Run 3 (c3) is protected')));
});

test('the first push after a quiet spell is not protected: the clock starts at the oldest run since the last success', async () => {
  const { run: go, calls } = fakeRepo({ runs: [
    done(1, 'c1', 10, 'success'),
    run(2, 'c2', 0.5), run(100, 'c3', 0),
  ] });
  await go();
  assert.deepEqual(calls.cancelled, [2]);
  assert.ok(calls.info.some(m => m.includes('under 3: no run is protected')));
});

test('with no success in the last day, the runs of the day count from the oldest of them', async () => {
  const { run: go, calls } = fakeRepo({ runs: [
    done(1, 'c1', 30, 'success'), done(2, 'c2', 20, 'cancelled'),
    run(3, 'c3', 1), run(100, 'c4', 0),
  ] });
  await go();
  assert.deepEqual(calls.listed.filter(l => l.startsWith('>=')), [`>=${at(24)}`]);
  assert.deepEqual(calls.cancelled, []);
  assert.ok(calls.info.some(m => m.startsWith('No main run created in the last 24 hours has succeeded')));
});

test('a re-run of the same commit and a diverged commit are left alone', async () => {
  const { run: go, calls } = fakeRepo({ runs: [
    done(1, 'c1', 1, 'success'), run(2, 'c2', 0.5), run(3, 'd1', 0.4), run(100, 'c2', 0),
  ] });
  await go();
  assert.deepEqual(calls.cancelled, []);
  assert.equal(calls.sleeps, 0);
});

for (const failing of ['listWorkflowRuns:created', 'getContent']) {
  test(`when ${failing} fails while working out the protected run, nothing is cancelled`, async () => {
    const { run: go, calls } = fakeRepo({ fail: [failing], runs: [
      done(1, 'c1', 12, 'success'), done(2, 'c2', 5, 'cancelled'),
      run(3, 'c3', 1), run(4, 'c4', 0.5), run(100, 'c5', 0),
    ] });
    await go();
    assert.deepEqual(calls.cancelled, []);
    assert.equal(calls.warnings.length, 1);
    assert.match(calls.warnings[0], /^Could not work out which run to protect .*; continuing without cancelling\.$/);
  });
}

test('when this run cannot be read, nothing is cancelled', async () => {
  const { run: go, calls } = fakeRepo({ fail: ['getWorkflowRun'], runs: [run(2, 'c1', 0.5), run(100, 'c2', 0)] });
  await go();
  assert.deepEqual(calls.cancelled, []);
  assert.match(calls.warnings[0], /^Could not read this run's workflow/);
});

test('a run that cannot be compared is left alone, and a failed listing cancels nothing', async () => {
  const compareFails = fakeRepo({ fail: ['compare'], runs: [done(1, 'c1', 1, 'success'), run(2, 'c2', 0.5), run(100, 'c3', 0)] });
  await compareFails.run();
  assert.deepEqual(compareFails.calls.cancelled, []);
  assert.match(compareFails.calls.warnings[0], /^Could not compare c2 with c3/);

  const listFails = fakeRepo({ fail: ['listWorkflowRuns:status'], runs: [done(1, 'c1', 1, 'success'), run(2, 'c2', 0.5), run(100, 'c3', 0)] });
  await listFails.run();
  assert.deepEqual(listFails.calls.cancelled, []);
  assert.equal(listFails.calls.warnings.length, 5);
});

test('when one in-flight listing fails, nothing is cancelled: the run it misses could be the protected one', async () => {
  const { run: go, calls } = fakeRepo({ fail: ['listWorkflowRuns:in_progress'], runs: [
    done(1, 'c1', 6, 'cancelled'), run(2, 'c2', 1), run(3, 'c3', 0.5, { status: 'queued' }), run(100, 'c4', 0),
  ] });
  await go();
  assert.deepEqual(calls.cancelled, []);
  assert.equal(calls.sleeps, 0);
  assert.deepEqual(calls.warnings.length, 1);
  assert.match(calls.warnings[0], /^Could not list in_progress main runs/);
});

test('a failed cancel of this run warns and does not hold the job', async () => {
  const { run: go, calls } = fakeRepo({ fail: ['cancelWorkflowRun'], runs: [
    done(1, 'c1', 1, 'success'), run(100, 'c2', 0.2), run(5, 'c3', 0.1),
  ] });
  await go();
  assert.equal(calls.sleeps, 0);
  assert.match(calls.warnings[0], /^Could not cancel this run/);
});
