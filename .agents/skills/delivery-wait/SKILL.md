---
name: delivery-wait
description: >-
  Provides deterministic, resumable GitHub transition waits used internally by
  delivery workflows. Use when another workflow must await CI, merge, tag, or
  release state without model heartbeats.
license: Unlicense OR MIT
compatibility: >-
  Requires Python 3.11 or newer, the GitHub CLI (gh) authenticated to the target
  repository, and network access.
---

# Delivery wait

Run `scripts/delivery_wait.py` whenever a workflow must await external GitHub
state. The harness passively waits for the command to finish; it must not
simulate waiting with model heartbeats.

## Running a wait

Hosts limit how long one command may run, and a delivery transition can take
longer. These rules keep a wait armed for as long as the transition needs:

- If the host can run a command in the background and resume the session when
  it exits, run the wait that way. Then end the turn, or continue only work
  independent of the awaited state. If that capability is absent, use the
  fallback below; never hold the turn open with a blocking wait.
- Match `--deadline` to how the wait runs. A backgrounded wait is not bound by
  the foreground one-command limit, so set its `--deadline` a few minutes short
  of the host's background-command limit and set the host's background timeout
  to that limit. Keep a foreground wait's `--deadline` at least a minute short
  of the host's foreground one-command limit. Keep the time the caller gives up
  on the transition separately. A `timed-out` result before that time means:
  run the wait again with the same `--state`, unless its reason names an
  action, such as retriggering the pull request as [Results](#results) say;
  take that action first. That resumes one wait; it is not a heartbeat.
- Run the helper as the whole command, with nothing piped or chained after it,
  so the exit status the host reports is the helper's own. A host notice that
  the command finished says only that it ended; the result envelope says what
  happened.
- Keep one running wait per state file. A second wait on a state file another
  wait holds waits for it until its own deadline, then returns `timed-out`
  (`pending` for a stack) with the holder's process and what it last waited
  for, having observed nothing itself; the holder reports its own result.
  Never detach a wait from the host, for example with `setsid`, `nohup` or
  `&`: a detached process cannot resume the session.
- Leave pacing to the helper. It keeps its own use of the account's shared
  REST budget low, as [GitHub budget](#github-budget) describes, so do not
  poll the same state beside it with `gh run list`, `gh api` or `gh pr checks`
  loops.
- While a wait runs, do not inspect the state it covers. Act on its result.

The `address-feedback` CodeRabbit adapter's `run` follows the same rules. It
keeps no state file: run it again with the same arguments, and it re-reads the
head's state from GitHub.

## Long commands and delegated lanes

Apply the same turn discipline to long builds, tests and other commands, in
coordinators and workers alike. Start commands expected to outlast a short
check through the host's tracked background execution. Keep the task or session
ID, output location, exact revision, completion condition and resume action in
the handoff. A launch acknowledgment is pending work, never passing evidence.
Short commands and bounded diagnostic checks can stay in the foreground.

Confirm that the command survives the owning lane's turn and that completion
can resume that lane or its coordinator. Some hosts stop a foreground worker's
commands when it returns; have a surviving owner start the command instead.
Respect background-command and monitor deadlines. A monitor must emit only
meaningful changes or terminal results; streaming unchanged status wakes the
model just as polling does. Keep one owner and one active wait per transition.

Run every lane a coordinator waits on through the host's tracked delegation (a
host tool, such as `delegate_task`, that starts a worker and resumes this
session with its result) or a tracked background command whose completion wakes
the coordinator; without either, do the lane's work in this session or use the
fallback below for a transition already running. Start a separate top-level
thread only when the person explicitly asks for one, and hand waiting on it to
the person explicitly.

When only a command, worker or external transition remains, record the pending
state and end the turn. Continue independent work while it runs, then inspect
the returned exit status and result before resuming dependent work. Do not use
foreground `gh pr checks --watch`, sleep loops, repeated `gh pr view`, or
repeated output/status reads to keep a lane alive. A worker with pending work
returns its handle and next transition to its coordinator, not a completion
claim; do not create another worker just to poll it. A coordinator that
receives a report saying work is still running treats it as pending, not as the
lane's result: it takes over the wait and keeps its own wake for the final
result. If the host does not guarantee a later notification, it continues the
work in a new task round or uses the fallback below.

A closing message that names a pending transition or promises later work (that
this session will do without a reply from the person) is a park, not a finish.
Before ending the turn, check each one against a wake this agent armed that is
still live (a tracked background command, a host PR watch where the host's rules
allow one, or a tracked delegated task that will report back) and name that
armed wake in the closing
([agent-writing's Left open block](../agent-writing/SKILL.md#end-with-a-left-open-block)).
Otherwise hand it to the person explicitly as theirs to do (awaiting the
person's reply counts as handing it to them). Do not promise to follow work
that cannot wake this session, such as a separate top-level thread, another
machine or another person's session, unless a tracked wait covers it; hand it
over, or use the fallback below with a stated check time. Prefer a tracked
`delivery-wait` command for CI, check and review transitions over timer-based
wakeups; a host PR watch may complement it.

If the host cannot notify or resume the owner, make one bounded status check,
record the missing capability and an explicit next check time or event, and
return pending. Use the caller's cadence when given; otherwise check no sooner
than five minutes later, with a transition deadline. Each resumed turn checks
once and parks again if unchanged. This is a fallback only: do not replace a
working notification path with scheduled polling. If commands cannot survive a
turn at all, return the required execution capability to the caller rather than
launching an untracked process or claiming the check ran.

## Inputs

The caller supplies the repository, expected identity, deadline, and an
optional state path. `--deadline` takes an absolute ISO 8601 time with a
timezone, such as `2026-12-04T12:00:00Z`, or a duration from now, such as
`45m`, `2h` or `1h30m`; every wait requires one. An observation started before
`--deadline` starts no request after it (and cuts an in-flight request at the
deadline); the final read at the deadline may overrun `--deadline` by up to one
transport timeout. The command reconciles any saved state with fresh GitHub
state, waits while nothing relevant changes, and exits with one result.
Omit `--json` for routine waits that only need the verdict and reason; pass
`--json` when the caller needs structured observation fields directly.
Normal wait completions are also written under `terminalResult` in `--state`,
except `operational-error`, a mismatched checkpoint identity, a wait blocked on
another process's lock, and `wake-at`; after those, the file may still hold the
previous run's `terminalResult`.
Without `--state`, the state file goes in `.agent/waits/` at the top of the
working tree that holds the current directory, so a wait run from any of its
directories finds the same file; outside a working tree it goes in
`.agent/waits/` below the current directory. When Git cannot tell which, the
command stops with `operational-error` rather than pick another file. Earlier
versions wrote the file below the current directory: while none exists at the
top, a run from that directory still uses the one left there, and a run from
elsewhere names it with `--state`. The consuming repository must gitignore
`.agent/waits/`; another harness may supply any private state path through
`--state`.

## Invocation

The first argument is the operation, `wait` or `inspect`, and the kind follows
it. A kind alone, such as `delivery_wait.py checks-terminal`, is rejected. The
path is relative to this skill directory; run the script by that path from the
checkout the wait is for, and the helper runs the same with or without
`python3 -I`:

```sh
python3 scripts/delivery_wait.py wait checks-terminal --repo <owner/repo> \
  --pr <number> --head <sha> --all-workflows \
  --deadline <ISO 8601 or duration>
```

`wait <kind> --repo <owner/repo> --deadline <ISO 8601 or duration> [--interval <seconds>]
[--state <path>] [--json]` runs a wait; `inspect <kind>` takes the
same identity flags without `--deadline`, `--interval`, or `--state`. Every
`<sha>` is a commit's full SHA: GitHub lists runs only by it, and a short SHA
matches no run without an error, so the helper refuses one, in every kind and
before asking GitHub, and names the full SHA's source (`git rev-parse`). An
uppercase full SHA names the same commit and is read in lowercase. Each kind
requires its own identity flags, which `--help` also lists:

- `checks-terminal`: `--head <sha>`, and `--all-workflows`, one
  `--check <name>` per expected check context, or both. A run with neither
  exits with an operational error instead of waiting. With `--pr <number>` it
  waits on that pull request's head. For an open pull request, it also reports
  `changed` when a merge conflict is present (`mergeable=CONFLICTING` or
  `mergeStateStatus=DIRTY`), even if a `push` or other non-`pull_request` run
  passed. It never reports `satisfied` or `no-checks` while `mergeable` or
  `mergeStateStatus` is `UNKNOWN`: it keeps waiting and ends `timed-out` at the
  deadline (or `stalled` with `--all-workflows` when no run appears although a
  workflow can run for the head), naming the retrigger [Results](#results)
  describe once its runs have passed. Merged and closed pull requests are not
  blocked by mergeability. Without `--pr` it waits on the commit itself, such
  as a merge commit on the default branch after a merge: `--head` is then the
  commit SHA, which `pr-merged` reports as `mergeCommit`, and `--check` reads
  that commit's own checks and statuses. A commit has no head to move, so the
  head-lag rules below do not apply.
  - `--all-workflows` needs no check names. It finds every GitHub Actions
    workflow run for the exact head and every job in each run's latest attempt.
    Of several runs of one workflow for the same event, only the newest
    counts, as for GitHub's own merge checks: GitHub numbers runs and check
    suites in creation order, whichever run was cancelled. An older run is
    reported with `superseded` and decides nothing.
    It waits while there is no run that a workflow can still start (see
    `no-checks` below), or while any run or job is queued, in
    progress, waiting, pending or requested. It reports `changed` as soon as a
    run or job ends in failure, cancelled, timed out, action required or
    another non-success conclusion, except a cancelled duplicate run, below.
    It reports `satisfied` only when every run
    and job succeeded, was skipped or was neutral, and two consecutive
    observations one interval apart show the same runs, jobs and named checks. Jobs added by later
    matrix or `needs` stages keep their run in progress. A run started after
    another run finishes shows up in the second observation. `inspect` cannot
    confirm a stable census, so it reports `waiting` instead of `satisfied` for
    an all-success snapshot.
  - One event can start two runs of a workflow on the same head, and a
    `concurrency` group with `cancel-in-progress` cancels whichever joined it
    first, which can be the newer run. GitHub then counts that cancelled run
    and blocks merging, although the older run passed. The wait marks such a
    newest run with `cancelledDuplicate` instead of counting it as a failure
    when it raced the older run: both come from the same branch of the same
    repository and, where GitHub names their pull requests, belong to this
    one (without `--pr`, where both name pull requests, they share one), the
    older run, on its first attempt, had started before the
    newer one was cancelled and was still running then, and no job of the
    cancelled run failed another way. While that older run has not finished,
    the wait waits for it. Once it has passed and every other run on the
    head has finished, so that a rerun cannot cancel a workflow sharing its
    concurrency group, the wait reports `recoverable` after the same two
    identical observations that `satisfied` needs, unless another run,
    job or named check failed, which is `changed`. A cancelled newest run
    beside only failed older runs is an ordinary failure, and so is one
    cancelled after the older run finished, one with a failed job and one
    cancelled again after its rerun. A cancelled named check left from an
    earlier attempt, of a rerun that has not finished or that passed with a
    job of that name, waits for that run's jobs. A cancelled job or named
    check of a first attempt that has an older run of its source waits for
    its run to complete. `inspect` reports a cancelled duplicate as `waiting`, naming
    the rerun.
  - A run whose event GitHub records on the default branch's latest commit,
    whatever started it, says nothing about that commit: `repository_dispatch`,
    `workflow_run`, `schedule`, `check_run`, `check_suite`, `status`, and
    activity on issues, comments, labels, discussions and the repository.
    After a merge, these arrive on the merge commit from other work, such as a
    deployment gate dispatched for an earlier commit or another pull
    request's chained build. `--all-workflows` lists them under `unboundRuns`
    without reading their jobs, and they decide nothing, and neither do their
    check runs, even under a `--check` name; a commit status still counts.
    While one is still running, a cancelled duplicate is not yet
    `recoverable`, since a rerun could cancel it. To await one that is yours,
    such as the gate dispatched for your own deployment, find it from its own
    record and wait on it with `workflow-terminal`, or name the commit status
    it posts on your commit with `--check`. A `pull_request_target` run is
    recorded on the pull request's head and counts.
  - A `pull_request` run of a workflow whose file, at the head and at the
    pull request's merge ref, which GitHub runs it from, runs on
    `pull_request` only for the `closed` type, such as one that deletes a
    closed pull request's previews, says nothing about the change: closing and
    reopening the pull request starts it on the head, and the reopened pull
    request's own runs can cancel it. It is listed under `unboundRuns` with
    `closeEvent`, decides nothing, and does not end the head's silence. A
    workflow that also runs for other pull request activity, one whose file
    cannot be read, and a `pull_request_target` run, which GitHub starts from
    the base branch's file, count.
  - Some workflows cancel their own run by design and are started again,
    such as a build that cancels itself while an image it needs waits for a
    runner and is rerun once the image is pushed. A repository declares them
    by name in the frontmatter of the `ORCHESTRATION.md` at its root on the
    default branch, as `restarted-after-cancel: ["Data Plane Shadow Build"]`,
    a block list of `- name` lines, or one name. The wait reads that file
    only once a census holds a cancelled run, and a file it cannot read
    declares nothing. A cancelled run of a declared workflow with no job that
    failed another way is decided by its restart: a newer run of the same
    workflow on the head, of any event, that started after the cancel
    (`restartedAs`); on the default branch's tip, where GitHub records them,
    a newer `workflow_run` or `repository_dispatch` run of that workflow
    that started after the cancel, by its own result; or, with neither yet,
    its next attempt, while it is marked `restartsAfterCancel` and keeps the
    wait waiting. A run that started with the cancelled one, such as its
    push run, a scheduled run or one whose jobs all skipped is no restart,
    and a restart that cancels again keeps the wait waiting. An unbound
    restart's own checks never reach the census, so a named check of the run
    it restarts passes once that restart has passed. A declared run whose jobs show `cancelled`
    before the run completes waits for its conclusion. Its cancelled named
    checks wait with it. If no restart comes, the wait runs to its deadline;
    the observation's runs mark the one it waited for, and `inspect` names it.
  - GitHub sends a pull request's `pull_request` event, which its workflows
    start from, only once it has computed the pull request's mergeability.
    For a pull request it never computes, as seen on a stack layer that
    `gh stack link` opened, no run appears at all, not even a queued one.
    With `--all-workflows --pr`, while the head has no workflow run the
    observation's `noRuns` records the mergeability GitHub reports and, in
    `wait`, since when, kept in the checkpoint. After ten minutes with no run,
    when mergeability is `UNKNOWN` and a workflow can run for the head (next
    bullet), the wait reports `stalled`, with
    `noRuns.dispatch`: the head's `branch`, the active workflows that run on
    `pull_request` and take `workflow_dispatch` (`candidates`), the
    `pull_request` workflows that do not (`notDispatchable`), the workflow
    files it could not read (`unread`), and `fork`, true when the head's
    branch is in a fork, which gets no candidates. Only the event names at the
    first level of a workflow's top-level `on:` count, not its inputs or
    filters; workflows without `pull_request` there,
    `pull_request_target` ones included, are left out, and branch, path and
    type filters are not evaluated. A wait resumed after a `stalled` result
    reports it again only after two more minutes with no run from the resume,
    so a reopened pull request's runs have time to appear. A
    run on the head ends the silence. Ten minutes with no run while GitHub
    reports `MERGEABLE` goes on waiting while a workflow can still run for
    the head.
  - While the head has no run other than `unboundRuns`, the observation's
    `configured` records what could still report on it. `workflows` is the
    first file in `.github/workflows` found whose top-level `on:` names an
    event that can start a run on the head (one naming no event counts).
    GitHub-managed workflows, such as Copilot code review, run only when
    someone asks for them or a ruleset rule requires them, so only the rule
    counts. `unread` lists the files, or a `.github/workflows` that is no
    directory, it could not read, or whose `on:` is a form the helper does
    not parse, such as a flow list that goes on past its line, and `idle` the
    files read that start only
    by hand (`workflow_dispatch`), from another workflow (`workflow_call`),
    when a release or package is published (`release`, `registry_package`) or
    on the default branch's tip. A pull request's runs take their files from
    its test merge, so the files on its base count too. Branch, path and type
    filters are not evaluated: a file counts whether or not they match, and
    so does a disabled workflow's file and one that starts on `merge_group`,
    whose commit becomes the base's next one. When
    nothing can run, it adds the status check contexts the base's branch
    protection and rulesets require (`requiredChecks`), and the workflows a
    ruleset runs and every other ruleset rule except those GitHub checks
    itself on a push or merge, such as `pull_request` or `non_fast_forward`
    (`requiredWorkflows`; code scanning, Copilot review and any rule type the
    helper does not know count); a commit has no base, so both are empty, and
    `requiredUnread` replaces them when GitHub refuses those reads. Only with
    both lists and nothing in either has no run been coming: the checks on
    the head, the `--check` names and `requiredChecks` then decide alone, a
    required check is awaited until it appears, and with none of them the
    wait reports `no-checks` once the head has stayed so for two minutes
    from `configured.since`, kept in the checkpoint, and across the two
    identical observations that `satisfied` needs: an app outside Actions,
    such as an external CI, can post its first status some time after the
    push.
  - GitHub's run listing filtered by a commit can leave out its runs for an
    hour after they finished, while the commit's check suites name them, as
    seen on 2 Dec 2026. GitHub Actions gives every workflow run a check suite
    of its own on its commit, so each census checks the listing against the
    commit's GitHub Actions check suites and reads a run the listing leaves
    out by its id. The observation's `listingLag` then names the suites the
    listing left out (`suites`), the runs read by id (`readById`) and the
    suites whose run GitHub does not name yet (`unread`), and a `satisfied`
    reason says how many runs were read by id. While a suite is `unread` the
    census waits, naming it: its run may still be going, so a cancelled
    duplicate is not yet `recoverable`, and the head is not silent. A suite
    listing that is incomplete, overlaps or changes its count while it is
    read is read again, never taken as the whole. While GraphQL is
    rate limited, REST names the suites but not their runs, so each one the
    listing leaves out is `unread` until GraphQL answers again. GitHub names
    a new run in its commit's check suites a moment before it serves that
    run or its jobs, so a 404 for a run or jobs the census has named is read
    again until the deadline, not ended as `operational-error`; a
    `timed-out` reason then names the request that kept failing.
  - `--all-workflows` also judges every commit status and other app's check
    run on the head, such as Vercel's or CodeRabbit's, as if each were named:
    one that fails ends the wait `changed`, and one still pending holds it.
    It sees only those already on the head, so add a `--check` for each one
    the caller needs that may appear later; the wait then waits for it to
    appear and succeed.
  - A named check passes when it ends in success, skipped or neutral. The wait
    reports `changed` as soon as one named check ends any other way, even
    while the rest still run. Check runs that share a name count once per
    source: their app and, for GitHub Actions, their workflow and triggering
    event. A workflow that runs on both `push` and `pull_request` therefore
    needs both runs to pass. From one source only the newest check suite
    counts, so a re-run, a run cancelled by a newer one or a re-check after an
    edit replaces the older run, whichever started first. A commit status
    counts by its latest state. Telling a cancelled duplicate run from a
    cancelled check needs the run census, so only `--all-workflows` reports
    it as `recoverable`; with `--all-workflows`, a named check from that run
    fails with it.
  - `--check` alone judges only the named contexts, whatever else is still
    running for the head. Use it only when the complete expected set is known,
    such as the repository's required status checks. Checks visible at wait
    time are not that set: workflows add jobs in stages.
- `pr-merged`: `--pr <number>` and `--head <sha>`. It reports `changed` when
  the pull request is closed without merging, and `landed` when it is still
  open but its change is already on its base: GitHub's test merge of the
  current head into the base's current tip has that tip's tree, as after a
  merge call that answered an error yet put the commit on the base. A test
  merge GitHub has not computed for the current tip and head says nothing
  either way, and neither does a read while GraphQL is rate limited, since
  only GraphQL answers this. Then an open pull request stays `waiting` (a
  `wait` ends `timed-out`) with a reason saying whether its change landed is
  unknown and not to merge it while that holds. Only the plain reason
  `pull request remains open` says the change is not on the base.
- `workflow-terminal`: `--run-id <id>`. Use it for a dispatched or other run
  whose checks do not appear on the pull request. A run keeps its commit, so
  `--head <sha>` is optional: given, it reports `invalidated` when the run is
  for another commit.
- `tag-target`: `--tag <name>` and `--head <sha>`.
- `release-assets`: `--tag <name>`, `--head <sha>`, and one `--asset <name>` per
  required asset.
- `wake-at` (`wait` only): `--deadline` alone. It keeps no state file, so
  `--state` has no effect.

There is no `--checkpoint` flag. The state path is `--state`, and the command
derives a default path from the kind and identity when it is omitted.

Both `inspect` and `wait` accept `--rest-page-size <1..100>` (default: 100).
Use a smaller value when GitHub fails to serve large REST pages. It applies
to workflow runs, jobs, and the REST fallback for checks and statuses. All
pages are still read and the complete workflow census is still required.
The option does not change GraphQL queries or the saved wait identity, so
an existing wait can resume with a different REST page size.

## Results

`--json` prints one envelope with `state` and `reason` first (ahead of
`observation`); without `--json`, the helper prints `<state>: <reason>` on one
line (with `(mergeCommit <sha>)` for `pr-merged`). Only `satisfied`
establishes the awaited fact, and `no-checks` that there is none to await.
`changed` means a check or workflow reached a
non-success terminal result, an open pull request has a merge conflict, or
other relevant state moved; inspect it before deciding. `recoverable`, from `checks-terminal --all-workflows`, means a run
is a cancelled duplicate whose older run passed, nothing else has failed and
no other run on the head is still running. Each such run's
`cancelledDuplicate.rerun` holds the `gh run rerun` command that replaces its
result. Run one, wait again on the same head, and run the next one the new
result names: reruns that share a concurrency group would cancel each other.
If `gh run rerun` reports that the run is already running, the rerun was
accepted; wait again. The wait sees only the head's own runs, so a group that
spans other branches can still lose a run elsewhere to the rerun. A rerun
retries the same commit; it is never a reason to bypass a required check or
merge protection. `stalled`, from
`checks-terminal --all-workflows --pr`, means GitHub has started no workflow
run for the head in ten minutes and has not computed the pull request's
mergeability, so it has not sent the event the workflows start from. Closing
and reopening the pull request (`gh pr close N --repo REPO`, then
`gh pr reopen N --repo REPO`) sends that event, but closing also starts every
workflow that runs when a pull request closes. A `stalled` result names them
in `noRuns.dispatch.onClose`, names in `onCloseUnknown` those whose types their
files give in a form it does not read, and says when it read none, as for a
fork. Read what each does first. When one undoes work the pull request still
needs, such as deleting its previews, or the repository's instructions name
another remedy, do not close it: push a new commit through the publication
path, such as an empty commit through `/update-pr`, which sends
`synchronize`, and wait on the new head. Otherwise close and reopen it, then
wait again on the same head. A run dispatched with
`gh workflow run FILE --repo REPO --ref BRANCH` is an early signal only:
GitHub does not evaluate the checks of a `workflow_dispatch` run for a pull
request's required status checks, so a dispatched run leaves a required check
expected and the pull request blocked.
Read what a workflow's
`workflow_dispatch` does first, since a dispatch can do more than its pull
request run, such as deploying, and a dispatched run whose jobs all skipped is
no evidence. A held run is a different case: a pull request opened or updated
with `GITHUB_TOKEN` gets its `pull_request` runs held as `action_required`, and
the wait names them as failures; approve each with
`gh api -X POST repos/OWNER/REPO/actions/runs/RUN_ID/approve` (or "Approve
workflows to run" in the merge box), which starts the run, then wait again. A
`satisfied` pull request wait whose checks include `workflow_dispatch` runs
says so; confirm that every required context has a passed check from a run of
another event, and, once the pull request is ready for review, that
`mergeStateStatus` is not `BLOCKED` by a required check
(`gh pr view N --json statusCheckRollup,mergeStateStatus`), before calling it
ready. If the pull request still
has no run, report the stall. `landed`, from `pr-merged`, means the pull
request is open and GitHub records no merge, yet its change is already on its
base. Never merge it again, which would add an empty commit. When the reason
names a commit, close the pull request and each issue it closes with a
comment naming that commit, and check that the base's push workflows ran for
it, since GitHub may start none. When it names none, find where the change
went before closing anything. `invalidated` means the
expected head, ref, or saved identity no longer matches, `timed-out` means the
deadline passed, its reason giving what the wait still waited for and, when its
last read failed or GitHub's budget held the next one, why it read no more, and `cancelled` means the wait was interrupted.
`no-checks`, from `checks-terminal --all-workflows`, means no workflow file
can start a run on the head, its base requires no check or workflow, and no
check or status appeared on it for two minutes: there is no remote CI to
call green. An app that reports later is not awaited
unless named with `--check`. Every result exits
0 except `operational-error`, which exits 2. `inspect` can also report
`waiting`.

GitHub moves a pull request's head to a pushed commit some seconds after
`git push` returns, so `checks-terminal` and `pr-merged` can be armed right
after a push, and so can `address-feedback`'s review wait and CodeRabbit
`run`. Until the wait has seen the expected head, a head that is an
ancestor of it, one it diverged from as after a force-push, or any head while
GitHub does not yet know the expected commit is recorded as `headLag` and
keeps the wait `waiting` for five minutes from the first such observation,
across runs on the same `--state`. The wait looks again when the five minutes
end, whatever `--interval` is, unless GitHub's limits hold the read. A head
that descends from the expected commit is a later push and reports
`invalidated` at once, and so does any other head once the wait has seen the
expected one, which the state file keeps, or once the five minutes have
passed: then check that the push reached the pull request's branch. The
CodeRabbit `run` keeps no state file, so its five minutes start with each
run, and it posts no trigger while it waits for the head; on a closed pull
request it reports `closed` instead, unless the head is a later commit.

Use `inspect` for a single authoritative delivery snapshot and `wait` to
await a transition. Supported predicates are exact-head checks,
pull-request merge, workflow completion, tag target, release assets, and an
absolute wake time. A changed expected head or ref invalidates the wait instead
of being followed silently. GitHub remains authoritative; checkpoints contain
normalized identities and observations, no credentials, raw comment bodies, or
raw API payloads.

The helper uses authenticated `gh` transport and retries 408, 502, 503, and 504
responses as well as network, HTTP/2, and truncated-stream errors that `gh`
reports until the deadline. GraphQL is primary. A REST fallback is used only
when GraphQL is rate-limited and REST preserves the same fact, or when GitHub
exposes the fact only through REST.

## GitHub budget

Every agent and person signed in to one GitHub account shares its hourly REST
budget of 5,000 requests, and the publication guard and reviews need some of
it. A workflow census reads the head's runs and each run's jobs through REST,
and the commit's check suites through GraphQL,
so the helper keeps that use low:

- Each REST read repeats the ETag of its last answer. GitHub answers an
  unchanged resource with 304 Not Modified, which its rate limit does not
  count, so runs that sit in a queue cost next to nothing after the first
  observation. `metrics.notModified` counts these reads.
- Each REST answer reports how much of the budget is left. A wait's
  allowance in each hourly window is a quarter of what was left above 1,000
  when it first saw that window. After an observation that spent budget, the
  wait stretches `--interval` to spread the rest of its allowance evenly up to
  the reset. The allowance is checked between observations, so one observation
  can go past it. All waits make no REST read while a REST hold is active
  (below 1,000 remaining, exhausted window allowance, or a REST `Retry-After`),
  until the reset or the `Retry-After` time, not even the next page of a
  census. Several waits on one account therefore slow each other down instead
  of emptying the budget. Only `--all-workflows` and `workflow-terminal` sleep
  until the hold clears; all other waits stay on `--interval` (so GraphQL reads
  run on schedule, while any REST call retries on `--interval`). An observation
  that spent nothing keeps `--interval`.
- On `--all-workflows` and `workflow-terminal`, a rate-limited read, including
  a 429 or a secondary limit, retries after the reset or the `Retry-After`
  GitHub gives, or a minute later when a secondary limit names no time, rather
  than every `--interval`. When that falls after `--deadline`, the wait ends at
  the deadline without another read and names the time in its reason. The
  checkpoint keeps that time and the window's allowance under `githubLimits`,
  so a wait run again with the same `--state` honours them before its first
  read.
- The reserve is 1,000, or a fifth of a smaller budget such as a GitHub
  Actions token's 1,000 an hour.
- `inspect` takes its one snapshot even below the reserve.

The checkpoint's `nextAttemptAt` shows when the next observation is due.
