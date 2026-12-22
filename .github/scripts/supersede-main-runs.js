// ci.yml's `supersede` step, run through actions/github-script on a push to
// main: cancels the CI runs of older main commits so they stop holding macOS
// runners, and cancels this run when a newer main commit's run is in flight.
//
// GitHub does not order runs by push, so commits are compared rather than
// relying on a concurrency group. A run whose commit is an ancestor of this
// run's is cancelled; this run cancels itself when its commit is an ancestor of
// another in-flight run's. Runs for the same commit (re-runs) and diverged
// commits are left alone.
//
// One exception keeps main from going without a finished run on a busy day,
// when every run is overtaken before it ends (#3202). Once no main push run has
// succeeded for PROTECT_AFTER_HOURS, counted from the oldest run created after
// the newest successful one, one run is protected: no push cancels it and it
// does not cancel itself. It is the run in progress (a run still queued may
// never start) whose current attempt began earliest, among those created after
// that success on main's current `.github/workflows` files.
// nightly.yml publishes only a commit with main's workflow files, so a run on
// older ones is never protected: the push that changes the workflow files
// cancels a protected run on the old ones, and the protection passes to the
// earliest run with the new files. Every evaluation picks the same earliest
// run, so at most one run is protected at a time.
//
// Every failed API call logs a warning and cancels nothing that depended on
// it: a run that cannot be compared is left alone, and when a listing of
// in-flight runs fails or the protected run cannot be worked out, nothing is
// cancelled, since a run missing from the list could be the protected one.

const PROTECT_AFTER_HOURS = 3;
const HOUR_MS = 60 * 60 * 1000;
// How far back to look for the newest successful run. A day holds every run
// this has to see: past it, the oldest unverified run is far over the limit.
const LOOKBACK_HOURS = 24;
const IN_FLIGHT = ['queued', 'in_progress', 'waiting', 'requested', 'pending'];

const short = sha => sha.slice(0, 8);
const startedAt = run => Date.parse(run.run_started_at || run.created_at);

// The tree SHA of `.github/workflows` at `ref`: equal for two commits exactly
// when every workflow file is, as nightly.yml compares them.
async function workflowsTree(github, owner, repo, ref) {
  const { data } = await github.rest.repos.getContent({ owner, repo, path: '.github', ref });
  const dir = Array.isArray(data) && data.find(e => e.name === 'workflows' && e.type === 'dir');
  if (!dir) throw new Error(`no .github/workflows directory at ${ref}`);
  return dir.sha;
}

// The id of the run to protect, or null when main is not starved or no
// in-flight run is on main's workflow files. Throws when an API call fails.
async function findProtectedRun({ github, owner, repo, workflowId, own, inFlight, now, protectAfterHours, log }) {
  const since = new Date(now - LOOKBACK_HOURS * HOUR_MS).toISOString();
  const recent = [];
  for (let page = 1; ; page++) {
    const { data } = await github.rest.actions.listWorkflowRuns({
      owner, repo, workflow_id: workflowId, branch: 'main', event: 'push',
      created: `>=${since}`, per_page: 100, page,
    });
    recent.push(...data.workflow_runs);
    if (data.workflow_runs.length < 100) break;
  }
  const successes = recent.filter(r => r.conclusion === 'success').map(r => Date.parse(r.created_at));
  const lastSuccess = successes.length ? Math.max(...successes) : -Infinity;
  // A re-run keeps its run's created_at, so this run counts only when it was
  // created after the newest success, like every other run.
  const unverified = [...recent, own].map(r => Date.parse(r.created_at)).filter(t => t > lastSuccess);
  if (unverified.length === 0) {
    log('No main run created since the newest successful one: no run is protected.');
    return null;
  }
  const waited = now - Math.min(...unverified);
  const waiting = lastSuccess === -Infinity
    ? `No main run created in the last ${LOOKBACK_HOURS} hours has succeeded, and the oldest of them`
    : `The newest successful main run was created at ${new Date(lastSuccess).toISOString()}, and the oldest run after it`;
  const hours = (waited / HOUR_MS).toFixed(1);
  if (waited < protectAfterHours * HOUR_MS) {
    log(`${waiting} was created ${hours} hours ago, under ${protectAfterHours}: no run is protected.`);
    return null;
  }
  log(`${waiting} was created ${hours} hours ago: protecting the earliest in-flight run on main's workflow files.`);

  // Only a run created after the newest success can move main past it, and
  // only one that has started can finish: a run stuck in the queue (one queued
  // since 7 Dec 2026, with no jobs, cannot be cancelled) must not hold the
  // protection. This run is in progress, since this step is running.
  // run_started_at is when a run's current attempt was created, not when its
  // first job started, so the status is what shows a run has started.
  const floor = Math.max(lastSuccess, Date.parse(since));
  const mainTree = await workflowsTree(github, owner, repo, 'main');
  const candidates = [own, ...inFlight]
    .filter(r => r.status === 'in_progress' && Date.parse(r.created_at) > floor)
    .sort((a, b) => startedAt(a) - startedAt(b) || a.id - b.id);
  const trees = new Map();
  for (const run of candidates) {
    if (!trees.has(run.head_sha)) trees.set(run.head_sha, await workflowsTree(github, owner, repo, run.head_sha));
    if (trees.get(run.head_sha) === mainTree) {
      log(`Run ${run.id} (${short(run.head_sha)}) is protected: its attempt began earliest among the started runs on main's workflow files.`);
      return run.id;
    }
    log(`Run ${run.id} (${short(run.head_sha)}) is not on main's workflow files, so nightly.yml could not publish it; not protecting it.`);
  }
  return null;
}

async function supersedeMainRuns({
  github, context, core,
  now = Date.now(),
  protectAfterHours = PROTECT_AFTER_HOURS,
  sleep = ms => new Promise(resolve => setTimeout(resolve, ms)),
}) {
  const { owner, repo } = context.repo;
  const ownRunId = context.runId;
  const ownSha = context.sha;
  const log = message => core.info(message);
  const warn = message => core.warning(`${message}; continuing without cancelling.`);
  const cancel = async (runId, what) => {
    try {
      await github.rest.actions.cancelWorkflowRun({ owner, repo, run_id: runId });
      return true;
    } catch (error) {
      warn(`Could not cancel ${what} (${error.message})`);
      return false;
    }
  };

  let own;
  try {
    ({ data: own } = await github.rest.actions.getWorkflowRun({ owner, repo, run_id: ownRunId }));
  } catch (error) {
    warn(`Could not read this run's workflow (${error.message})`);
    return;
  }

  const byId = new Map();
  let listed = true;
  for (const status of IN_FLIGHT) {
    try {
      const { data } = await github.rest.actions.listWorkflowRuns({
        owner, repo, workflow_id: own.workflow_id, branch: 'main', event: 'push', status, per_page: 100,
      });
      for (const run of data.workflow_runs) if (run.id !== ownRunId) byId.set(run.id, run);
    } catch (error) {
      warn(`Could not list ${status} main runs (${error.message})`);
      listed = false;
    }
  }
  if (!listed) return;
  const inFlight = [...byId.values()];

  let protectedId;
  try {
    protectedId = await findProtectedRun({
      github, owner, repo, workflowId: own.workflow_id,
      own: { ...own, id: ownRunId, head_sha: ownSha, status: 'in_progress' },
      inFlight, now, protectAfterHours, log,
    });
  } catch (error) {
    warn(`Could not work out which run to protect (${error.message})`);
    return;
  }

  let newerRun = null;
  for (const run of inFlight) {
    if (run.head_sha === ownSha) {
      log(`Run ${run.id} is for the same commit; leaving it.`);
      continue;
    }
    let relation;
    try {
      ({ data: { status: relation } } = await github.rest.repos.compareCommitsWithBasehead({
        owner, repo, basehead: `${run.head_sha}...${ownSha}`, per_page: 1,
      }));
    } catch (error) {
      warn(`Could not compare ${run.head_sha} with ${ownSha} (${error.message})`);
      continue;
    }
    switch (relation) {
      case 'ahead':
        if (run.id === protectedId) {
          log(`Run ${run.id} is for ${run.head_sha}, an ancestor of ${ownSha}, but it is protected; leaving it.`);
        } else {
          log(`Run ${run.id} is for ${run.head_sha}, an ancestor of ${ownSha}; cancelling it.`);
          await cancel(run.id, `run ${run.id}`);
        }
        break;
      case 'behind':
        log(`Run ${run.id} is for ${run.head_sha}, which descends from ${ownSha}.`);
        newerRun = run.id;
        break;
      case 'identical':
      case 'diverged':
        log(`Run ${run.id} is for ${run.head_sha} (${relation} relative to ${ownSha}); leaving it.`);
        break;
      default:
        warn(`Could not compare ${run.head_sha} with ${ownSha}`);
    }
  }

  if (newerRun === null) return;
  if (protectedId === ownRunId) {
    log(`Run ${newerRun} tests a newer main commit, but this run is protected; not cancelling it.`);
    return;
  }
  log(`Run ${newerRun} tests a newer main commit; cancelling this run.`);
  if (await cancel(ownRunId, 'this run')) {
    // Hold this job until the cancellation reaches it, so build never starts
    // macOS work for a superseded commit.
    for (let i = 0; i < 30; i++) await sleep(10 * 1000);
    core.warning('This run is still active five minutes after cancelling itself; continuing.');
  }
}

module.exports = supersedeMainRuns;
module.exports.PROTECT_AFTER_HOURS = PROTECT_AFTER_HOURS;
