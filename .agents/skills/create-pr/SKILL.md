---
name: create-pr
description: >-
  Validates and repairs an in-scope change, publishes its draft pull request,
  reconciles metadata and CI, and marks it ready for review. Use when asked to
  open, raise, or publish a pull request for the current change, or when the
  user runs /create-pr.
license: Unlicense OR MIT
compatibility: >-
  Requires git, Python 3.11 or newer, the GitHub CLI (gh) 2.99 or newer
  authenticated to the target repository with push access, the internal
  `delivery-wait` and `template-check` skills, and network access.
metadata:
  agents-role: entry-point
  agents-text: Publish the current change as a pull request and bring it to ready for review.
---

# Create PR

Publish the current change as a verified, accurately described pull request
that is ready for review. The request authorizes the repository's declared
gates, relevant commits, PR metadata updates, one ordinary draft pull request or
the confirmed native stack layers owned by the change, required review and
behavior testing, in-scope fixes, and transitions to ready for review. This
includes the project's existing PR preview path when required to test the
change. Merge and integration delivery belong to `/deliver`, which a direct
request continues into under the
[delivery settings](../deliver/SKILL.md#delivery-settings); the request does not add
unrelated changes.

A failed check, review or CI run routes to repair, not a stop. Stop only when
there is nothing to publish, a
[material](../deliver/SKILL.md#decisions-that-belong-to-the-person)
unresolved choice or new authority is needed, or an external blocker remains
after safe alternatives are exhausted.
A material choice that publication depends on stops before any push or draft
PR.
Keep the PR draft while any required evidence or CI is missing, pending or
failing.

## Conditional references

- When the branch belongs to a native GitHub stack or builds on an unmerged
  PR (step 1), read
  [../git-workflow/references/github-stacks.md](../git-workflow/references/github-stacks.md).
  The request then authorizes submission and metadata reconciliation for the
  confirmed stack layers owned by the current change, not unrelated branches.
- When the change has visible or demonstrable behavior, or local screenshots or
  videos belong in the PR, read
  [references/walkthroughs.md](references/walkthroughs.md). It owns media
  capture, upload and gap reporting. Never commit evidence media to the
  repository. Missing media capabilities alone do not block publication or
  readiness; required behavior evidence and project gates still apply.

## Preview-only draft

When required behavior can only be tested on a PR preview, open or update the
draft needed to obtain it under this publication request after the available
checks pass. Publish a native stack's necessary drafts through the same
permitted stack path. Test that exact revision and resume the loop before
readiness. Recording a walkthrough does not replace behavior testing.

## Workflow

1. Inspect the working tree, staged diff, recent commits, remote default branch,
   stack topology when applicable, and any existing remote head. Preserve
   unrelated local work.

   PRs target the remote default branch. The exception is a long-lived base
   branch that the user names or that project instructions such as `AGENTS.md`
   or `CONTRIBUTING.md` document, such as a release branch for a backport: the
   named base. A branch that is only an open PR's feature head is never a named
   base. Outside a named base and the stack reference's native stack
   operations, never set a PR base to a non-default branch by hand.

   Before choosing a base, check whether the change builds on an unmerged PR.
   List open PRs with
   `gh pr list --state open --limit 1000 --json number,headRefName,headRefOid,isCrossRepository,baseRefName`.
   A listing with as many rows as the limit may be truncated: re-list with a
   higher limit until it returns fewer rows, or stop and report. Fetch the
   heads in one `git fetch REMOTE pull/A/head pull/B/head ...` from the remote
   of the repository that list queried. Skip this branch's own PR, any PR whose
   head contains this branch's head, and any same-repository PR whose head
   branch is the named base. The change builds on PR N when N is from this
   repository and its head branch is the intended base, or when
   `git rev-list HEAD ^BASE ^DEFAULT` and `git rev-list HEAD-OID ^BASE ^DEFAULT`
   share a commit. DEFAULT is the fetched remote default, BASE the fetched
   named base or DEFAULT, and HEAD-OID N's `headRefOid`. Stop and report a
   match from a fork (`isCrossRepository`), which cannot be a base here. With
   a named base, also stop and report a match based on any other branch, so a
   backport never stacks on the default trunk. Publish any other match as a
   native stack under the stack reference's "When to start a stack".
2. Stop if there are no relevant changes or commits ahead of the remote base.
   Continue without an empty commit when the work is already committed.
3. If currently on the base branch, create a focused branch named from the issue
   or change.
4. Establish the PR claim and publication requirements before publishing
   anything. Read the explicit request, linked issue,
   applicable project instructions, product docs, ADRs,
   the nearest `DEFINITION_OF_READY.md`, and the completion evidence supplied by
   the implementation workflow. If no source states the claim, reconstruct the
   narrowest claim supported by the commits and diff and label it as inferred.
5. Apply `/code-review fix-all` and `/test-against-spec fix` to the current
   requirements and change. Reuse only their results whose content, command,
   environment and coverage still match; run missing or stale review and
   real-interface checks. If the claim was inferred from the diff,
   establish explicit expected behavior before specification testing. Resolve a
   material ambiguity without inventing requirements from the implementation.
6. Repair every verified in-scope requirement, fidelity, test and compatibility
   gap, regardless of severity, through `/implement`'s development loop. After
   edits, obtain renewed review and specification results for the affected
   scope before publication or readiness. Targeted finding revalidation can
   reuse unchanged review coverage; fixing a finding does not itself renew the
   review result. Run the missing or invalidated project gate after fixes
   converge.
7. Commit uncommitted relevant work under `git-workflow`: stage only relevant
   files, excluding secrets and unrelated local work, and use a concise
   Conventional Commit subject. Never amend and never skip hooks. Preserve
   already-published history and add a new commit for any correction. Run the
   [publication guard](../git-workflow/SKILL.md#publication-guard) at each
   commit, push and PR write.
8. Title each pull request with a Conventional Commit subject covering the whole
   change; `git-workflow`'s squash merge makes that title the base-branch commit
   subject. Follow
   [../agent-writing/references/pr-descriptions.md](../agent-writing/references/pr-descriptions.md)
   for the body's section order and character limits, preserving explicit
   project-template requirements. Keep every PR template heading verbatim and
   in order, and under a heading with nothing to say write a one-line `None`
   or the reason; this is not boilerplate to omit. Leave the author's
   verification out of the body's sections; the final handoff reports it, and
   review results go only in the
   [review note](../agent-writing/references/pr-descriptions.md#review-and-status-results)
   at the end of the body. Before writing it, search open and closed issues
   and recent sibling sessions or adjacent branches when available for related
   findings and duplicates. Put each closing keyword on its own line as
   `Closes #N` after the change summary, and only on the layer that completes
   that issue. Run
   [`template-check`](../template-check/SKILL.md#running-a-check) on the draft
   with `--kind pr --body FILE` and fix every problem it reports before
   publishing: the template's headings, and the two character counts and the
   structure of the PR description reference, which it checks too.
9. After the publication checks pass, or under the preview-only draft rule
   above, push an ordinary branch normally and set its upstream when needed,
   then open one draft PR against the remote default or the named base. Its
   first write carries the complete title and body, media included:
   `gh pr create --draft --base BASE --title TITLE --body-file FILE`, with an
   `--attach` for each media file as the walkthroughs reference describes.
   For a verified native stack, follow the stack reference: each new layer is
   pushed through the protected helper, opened with its complete body in one
   `gh pr create`, then joined to its stack through a native stack request
   that names the exact PR numbers; `gh stack submit` and `gh stack link`
   never publish a layer. Require current evidence for every published layer.
   Only guarded official stack operations may rebase or push with
   force-with-lease. Preserve bottom-to-top topology and keep each layer draft.
10. Run the PR-specific phase. Compare the actual PR diff, body, links, metadata,
    committed tests and documentation, supplied completion evidence, and facts
    that exist only after publication. Run `template-check` on the live body
    with `--pr N`; a problem it reports, a heading or a description limit,
    is a metadata-only gap. Correct metadata-only gaps without a commit.
11. If the PR-specific phase or CI exposes an in-scope repository, behavior,
    fidelity, test, documentation or compatibility gap, repair it through the
    development loop. Revalidate affected requirements, then use `/update-pr`
    for the same PR and verify its new head. Continue until all verified
    requirement gaps are resolved.
12. Invoke `delivery-wait`'s `wait checks-terminal` operation, under its
    [running rules](../delivery-wait/SKILL.md#running-a-wait), with
    the repository, PR number, exact head, `--all-workflows`, and a
    `--deadline` sized per the running rules. `--all-workflows` waits for every
    GitHub Actions run and job on the head, including jobs that later stages
    add, and judges every commit status and other app's check already on it.
    Add one `--check` per commit status or other app's check that applies,
    such as a deployment preview, so the wait also waits for one that has not
    appeared yet. Where policy declares a check advisory, drop
    `--all-workflows` and name every check that is not advisory with
    `--check`, as
    [pr-readiness](../address-feedback/references/pr-readiness.md) says.
    Do not build the `--check` list from the checks visible when the wait
    starts; that set is often partial. For a dispatched run whose checks do
    not appear on the PR, also run `wait workflow-terminal --run-id <id>
    --head <sha>`. Passively await meaningful transitions; do not
    substitute repeated model turns for a passive wait, and report an
    unavailable host capability. Inspect failed logs and return established
    in-scope causes to step 11. A `recoverable` result is a cancelled
    duplicate run, not a failure of the change: rerun a run it names with
    the command it gives and wait again on the same head, one rerun at a
    time. A `stalled` result means GitHub started no workflow for the head
    and never computed the PR's mergeability: retrigger it as
    `delivery-wait`'s [results](../delivery-wait/SKILL.md#results) say, by
    closing and reopening the PR unless a workflow that runs on its closing,
    or the repository's instructions, make a new commit the remedy, and wait
    again on the head that gives. Handle a `no-checks` result as
    [pr-readiness](../address-feedback/references/pr-readiness.md) says.
    A workflow run dispatched with `workflow_dispatch` is an early signal
    only, since GitHub does not evaluate its checks for a required status
    check; a run held as `action_required` (a PR opened or updated with
    `GITHUB_TOKEN`) is approved with the command the wait names. Report the
    stall when the PR still has no run. Before marking the PR ready, confirm
    that every required status check context has a passed check from a `push`
    or `pull_request` run, not only from a `workflow_dispatch` one; step 13
    confirms the merge state once the PR is ready. When `checks-terminal`
    reports `changed` for a merge conflict, or when expected PR checks have no
    run and mergeability shows a conflict, resolve the conflict through
    `/update-pr` before considering a retrigger. An
    unavailable external dependency remains pending or blocked, never a
    passed check. Call CI green only after the
    wait reports it satisfied for the current head, and then say so in plain
    words; after `no-checks`, say the head has no remote CI. Call a local
    check passing from its actual result on the tested content. Treat a failure as flaky or transient only after its failing log
    shows it is intermittent. Blaming something other than the change, or
    leaving the failure out of repair, needs its own evidence; a flaky failure
    the change introduced is in scope.
13. Once the PR is missing nothing required by the publication and PR-specific
    phases and all applicable CI is observed green for its exact head, or the
    wait reported `no-checks` for it and pr-readiness's condition for that
    holds, mark it
    ready for review, then read `mergeStateStatus` again for the exact head:
    `CLEAN`, `UNSTABLE` or `HAS_HOOKS` confirms it. `BLOCKED` with every
    required context passed means a required review is missing, which is
    `/address-feedback`'s to obtain, so hand the PR on; `BLOCKED` with a
    required context still expected is not ready, so approve a held run or
    retrigger it as for `stalled`. `UNKNOWN` is read again until GitHub
    computes it (or retrigger it as for `stalled` if it remains `UNKNOWN`).
    Return every affected URL and linked issue, native stack order when
    applicable, final states, metadata changes, supplied completion
    evidence, what the publication guard rewrote, and observed readiness and CI
    evidence. Include incomplete walkthrough requirements and actionable
    remedies, even when the PR is ready. Started directly, continue under the
    [delivery settings](../deliver/SKILL.md#delivery-settings); with
    `entry-points: deliver`, the ready PR goes on to `/address-feedback`.
