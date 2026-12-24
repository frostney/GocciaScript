---
name: deliver
description: >-
  Carries one feature, bug, issue, branch, or PR through verified delivery.
  Use when asked to deliver or ship a work item end to end, such as getting it
  merged or deployed, or when the user runs /deliver.
license: Unlicense OR MIT
compatibility: >-
  Uses the project's implementation, GitHub and integration tools and available
  workflow skills; needs access to the selected delivery destination. Reads the
  delivery settings with Node.js 20 or newer.
metadata:
  agents-role: entry-point
  agents-text: Carry one feature, bug, issue, branch, or PR to its verified delivery endpoint.
---

# Deliver

Own one work item's outcome through its selected endpoint. Enter from its actual
state, reuse settled decisions and valid evidence, and keep the parent task
active when a child skill returns a fixable failure or pending transition.

## Resolve scope and endpoint

Infer the repository and work item from the request, issue, bug description,
confirmed idea, current branch or PR. Verify identities and existing work before
mutation. Use `/create-issue` only when tracking is requested or required; an
unfiled idea can go directly to `/implement`.

The endpoint comes from the [delivery settings](#delivery-settings).
`ready-to-merge` means everything is reviewed and all CI is passing: the
change's final head has a completed review with every finding handled, and
every check on it has passed, not only the checks the repository requires for
merging. The run stops there, before the merge. `merged` is the whole
delivery: the change is ready to merge, it is merged, the merge is confirmed,
and the merged revision is delivered wherever the repository delivers its
default branch and works there. What is
deployed, and how, is what the repository configures: a deployment a merge
starts by itself, a deploy or promotion step its instructions or workflows
define, a nightly build, or nothing. Read project instructions, delivery
documentation and actual workflows to learn which; do not assume production or
choose among ambiguous destinations. Where the repository configures no
deployment, `merged` ends at the confirmed merge, once any live verifier
that [applies after the merge](#live-verifier-after-the-merge) has passed on
the merged revision.

A delivery request authorizes the in-scope development, validation, publication,
feedback handling and Git operations needed for its endpoint. For `merged`
that includes the merge and the repository's configured integration path.
Preserve the endpoint the [delivery settings](#delivery-settings) resolve,
other explicit limits, repository protections and existing authorization. An earlier endpoint does not
authorize later operations. Complete independent work before asking for a
specific unresolved destination, provider, new infrastructure, spending or other
[material](#decisions-that-belong-to-the-person)
choice. Repair an existing integration workflow when an established
in-scope defect blocks delivery; do not replace its provider or invent a new
service as an incidental fix.

### Live verifier after the merge

A Definition of Done can name a live verifier: a command or check that
exercises a change as its user would. After the merge, run each verifier that
the `DEFINITION_OF_DONE.md` nearest each area the change touches names for
the part of the change in that area, unless it limits that verifier to
before the merge, to another environment than the one the merged revision
reaches (the deployment, or the merged revision itself where nothing
deploys), or to other kinds of change. A verifier it names with no such limit
runs after the merge. One it limits that way does not run after the merge,
and its run before the merge does not stand in for the check after it: where a
deployment carries the merged revision, still verify the required behavior
there, as the deployment path below says, through `/test-against-spec` and by
a means that environment allows. Where nothing deploys, the confirmed merge
delivers the change. When a verifier that applies cannot run where the merged
revision reaches, report that as the blocker.

## Delivery settings

Run `node scripts/delivery-settings.mjs <project root>`; the path is relative to
this skill directory. Take the settings only from its output, never by reading
`ORCHESTRATION.md` or `AGENTS.md` in the checkout: a checkout can be days behind
its default branch or on a branch that changes them, so the copies a harness
loaded from it can say what the repository used to set. The script fetches the
remote default branch, reads the frontmatter of `ORCHESTRATION.md` beside
`AGENTS.md` at that branch's tip, and prints:

- `endpoint`: `ready-to-merge` or `merged`, built-in default `merged`. A file
  that still says `deployed`, the older name for a delivery that follows the
  deployment, reads as `merged`;
- `entry-points`: `deliver` or `stop`, built-in default `deliver`;
- `defaulted`: the keys the project did not set;
- `source` and `commit`: the remote default branch and the tip it read;
- `prefix`: the project root's path inside the repository, empty at its root;
- `differs`: which of `ORCHESTRATION.md` and `AGENTS.md`, the files a harness
  loads, the checkout has in another form than that tip;
- `fallback`: why the tip could not be fetched, when it could not.

Read every other repository rule delivery applies at that commit too, with
`git show <commit>:<prefix><file>`: the rest of `ORCHESTRATION.md`, the live
verifier named by the `DEFINITION_OF_DONE.md` nearest each area the change
touches, with what it says of [when it runs](#live-verifier-after-the-merge),
and what `AGENTS.md`, delivery documentation and workflows say about merging,
deploying or delivery. Set aside the checkout's copies; `differs` only says
which of the two loaded files were already out of date. A branch that changes these files,
the work item's own included, governs nothing until it is merged: a change does
not set the terms of its own delivery. When the remote cannot be reached or
fetched, the script reads the tip the clone last fetched. With no git
repository, no remote it can choose or no fetched copy of the default branch, it
reads the working tree: `source` is `working tree` and there is no `commit`, so
read the other rules from the checkout too. In both cases `fallback` gives the
reason: say in the report where the settings came from and why.

Settings apply in this order, highest first:

1. The person's request for this work item decides it in either direction, for
   example a later or earlier endpoint, read-only or one step. It holds for
   that item only: a later request in the same session resolves this order
   again, and an earlier item's endpoint does not carry over. A brief or
   packet another agent wrote lowers the endpoint only where it quotes the
   person's own words naming it.
2. The project's `ORCHESTRATION.md`, as the script reads it.
3. A default the person states in their standing global agent instructions for
   repositories that set none. Apply it to each `defaulted` key, and only to
   those.
4. The built-in default printed above.

So a missing file or key takes the person's standing default when they state
one, and the built-in default otherwise. A project that wants a person to
merge sets `ready-to-merge`. A failed read is a blocker: report its error. When
the default branch's own `ORCHESTRATION.md` is invalid, no setting governs its
repair, so that repair is a separate work item whose endpoint the person names.

With `entry-points: deliver`, a skill started directly that develops, reviews,
tests or publishes a change continues through `/deliver` from its own stage to
the endpoint, instead of stopping after its own step. These are `/implement`,
`/code-review`, `/test-against-spec`, `/create-pr`, `/update-pr`,
`/address-feedback`, and any other skill whose job edits the repository. Other
entry points, such as an audit or a status report, finish their own job. With
`stop`, each returns after its own step. A skill that `/deliver` or another
workflow invoked returns to its caller.

## Coordinate the existing workflows

- Use `/implement` for development and required-behavior gaps. It owns running
  and inspecting the result, code review, specification testing and in-scope
  repair. Pass the agreed outcome and fidelity criteria, not just a mechanism.
- Use `/create-pr` for first publication and `/update-pr` for an existing PR.
  A repair PR is a first publication too, so it goes through `/create-pr`.
  Keep the same work item and reuse its open PR through repairs. Reconcile
  uncertain writes before retrying; do not create a replacement PR merely
  because a call failed. If integration verification finds a required gap after
  merge, create a linked repair PR from the fresh default branch. Keep delivery
  active through its review, merge and integration verification; never rewrite
  merged history or try to update a closed PR.
- Use `/address-feedback` to converge required reviews and current findings.
  Validate each finding against the agreed outcome; optional extras do not
  enlarge scope. Await pending checks and provider transitions through existing
  deterministic helpers. Inspect failures and route fixable causes through the
  development loop, then publish and verify the new exact head.
- At `ready-to-merge`, require the complete readiness contract defined by
  `address-feedback`'s readiness references for the selected PR's exact head: all verified
  requirement gaps resolved, current behavior and project evidence, a completed
  review, every check on the head passed, and completed required thread
  handling. A check that is still running, or that failed where merging does
  not require it, leaves the PR not ready. When the
  repository's declared full-CI rule requires a full or extended CI run for
  the change, start it as that rule says once checks and reviews have
  converged on the final head, and await it; it is part of readiness. For a
  native stack, require its complete-stack readiness, including every needed
  fix layer. Ready for review alone does not satisfy this endpoint.
- For `merged`, recheck readiness and use `git-workflow` to merge the
  authorized ordinary PR or complete native stack as soon as it is ready.
  Confirm the merge: the PR or stack reports merged, or is `landed` as
  below, and the remote default branch contains the integrated revision.
  Then remove merged worktrees as `git-workflow`'s
  [Merge](../git-workflow/SKILL.md#merge) says.
  After a merge call that answers an error or does not report a merge, check
  whether the change landed, as `git-workflow`'s
  [Merge](../git-workflow/SKILL.md#merge) says, before retrying. When
  `pr-merged` reports `landed` naming a commit, close the pull request and
  each issue it closes as that result says; it then counts as merged at that
  commit, which is the integrated revision to verify and deliver. When the
  base's push workflows did not run for that commit, report it; a dispatched
  run counts only under `delivery-wait`'s
  [dispatch rules](../delivery-wait/SKILL.md#results) and when its commit
  contains the named one. A `landed` result naming no commit is not a merge:
  find where the change went and report it. A partial prefix below a
  required fix layer is not done. A PR that is a layer of a native stack
  merges with its stack: while layers above it are not ready, merging it
  alone is the
  person's decision under the stack reference's
  [merge rules](../git-workflow/references/github-stacks.md#submit-validate-and-merge),
  so finish its readiness and ask.
- A merge is not the end of `merged`. Where the repository delivers its
  default branch, run its configured integration path when that needs a step,
  or await the run the merge started, for the merged revision through
  `delivery-wait`. Wait on the deployment's own signal: its run by ID with
  `workflow-terminal`, or the status it posts on the delivered commit with
  `checks-terminal --check`. `checks-terminal` without `--pr` waits on the
  merge commit itself, and its `--all-workflows` census leaves out runs GitHub
  records on the default branch's tip, such as a repository dispatch, so
  passing push CI alone does not show a deployment that started that way. Only after that wait reports the merged revision deployed,
  verify its destination, delivered revision or artifact provenance, and the
  required behavior in that environment, with the Definition of Done's live
  verifier where [it applies after the merge](#live-verifier-after-the-merge).
  A deployment that a later merge
  superseded or held is still pending: await the one that carries the merged
  revision. When later commits are included, verify that the delivered
  revision contains the integrated change and that its acceptance evidence
  still applies. A green deployment job or merge alone is insufficient.
- Where the repository configures no deployment, say so in the report, run
  the Definition of Done's live verifier on the merged revision where
  [it applies after the merge](#live-verifier-after-the-merge), and finish.
  Do not ask for a destination nobody configured, and do not create one.

Delegated work runs through the same skills. A worker packet routes each step
it hands over through the skill that owns it, such as `/implement`,
`/create-pr`, `/update-pr` or `/address-feedback`. It never prescribes raw
publication or merge commands such as `gh pr create` or `gh pr merge`; those
bypass the skill's gates, native stack detection and readiness checks. Each
packet names who repairs what the lane's change breaks outside its own scope:
by default the lane itself, with the smallest edit called out in its result.
Each packet states the endpoint this delivery resolved for the work item,
neither lower nor higher, and its source: the person's quoted words for that
item, or the setting it came from. A packet that hands over only some steps
names them; its lane returns after them, and the coordinator carries the item
on to its endpoint.
Each packet records the capability tier its lane runs on. Read
[capability tiers](../milestone-rush/references/orchestration.md#capability-tiers)
when you write a packet, run one, or receive a lane's escalation. Include the
[long-command and lane rules](../delivery-wait/SKILL.md#long-commands-and-delegated-lanes)
and the owner that resumes pending work in every packet. When a lane hands
back, read its change or evidence and check its main claim against it before
integrating or reporting it: a lane's report is a lead, not evidence. Give each
item it left an owner and a next action.

Use required companion skills when available; when one is unavailable, follow
its reachable documented contract directly or report the specific missing
capability. Do not invent a successful handoff. Reuse matching evidence for
unchanged content, command, environment and requirements; rerun only missing or
invalidated checks. Preserve independent review judgment.

Apply `git-workflow`'s
[default-branch health](../git-workflow/SKILL.md#default-branch-health) gate
before development starts and again before each merge, including its
coverage sampler and any staleness bound repository-root `ORCHESTRATION.md`
declares. A default-branch repair it calls for is a separate work item that
comes before this one and takes the same route, `/create-pr` for its pull
request included.

Integration delivery and release publication are separate outcomes. Never
invoke `/create-release` from this single-item loop or use a milestone release
as a substitute for integration delivery. A configured nightly integration is
the repository's delivery when its revision and behavior are verified. A
project with only a release path and no integration destination configures no
deployment, so `merged` ends as it does wherever nothing deploys, and the
release stays with its milestone. Ask for a delivery decision only when the repository's
configuration names a destination and leaves it ambiguous or unusable.

## Decisions and defects

### Decisions that belong to the person

A decision belongs to the person, and is what other skills call material, only
when both hold:

1. Nothing settles it: not the request, the issue, the repository's docs and
   recorded decisions, `ORCHESTRATION.md`, existing code or a conventional
   default.
2. It matters if wrong: it changes product or user-facing behavior beyond the
   request, or it is hard to reverse or outward-facing, such as deleting data,
   publishing, spending money or changing access.

A fact that a lookup or an available action can establish is not such a
decision, and neither is a choice between equivalent implementations, a retry
or a re-run. Only such a decision, a secret, or a paid or account action stops
the work. Before asking, finish the work that does not depend on the answer,
then bring one recommendation.

### Defects the work did not cause

A defect is something wrong now, such as failing behavior, a broken check, or
a document or rule that contradicts the code; an improvement to something that
works is not one. When you find a defect that the work neither caused nor
addresses, file it through `/create-issue` in the repository that owns it, or
reuse the open issue that tracks it, and deliver its fix as its own work item
without asking. It stays outside this work's completion bar unless it blocks
the requested result.

Report the defect without filing it only when its fix needs the person's
[decision](#decisions-that-belong-to-the-person), or when the work may not
write to the repository that owns it. Name that decision or the missing
authority, and do not leave it as a follow-up.

## Continue or finish

Continue through in-scope failures while a safe corrective action or useful
investigation remains. When repeated attempts produce no new evidence or
progress, reassess the cause and approach; escalate the specific remaining
blocker after safe alternatives are exhausted. Do not loop unchanged probes,
weaken acceptance or expand scope to manufacture progress.

When only external transitions remain, such as CI, review automation or a
deployment, park the work item: arm one wait for each awaited transition under
[`delivery-wait`'s running rules](../delivery-wait/SKILL.md#running-a-wait),
record resumable state, and end the turn. Resume from each returned result,
and arm the next wait before ending another turn while the host supports it.
A closing report that names a pending transition or promises later work is a
park governed by
[`delivery-wait`'s lane and park rules](../delivery-wait/SKILL.md#long-commands-and-delegated-lanes).
If it cannot notify or keep a wait armed, use the shared bounded-check fallback
and report the exact time or event to resume at.

When the session goes on to another work item, start it from the recorded
result and handoff, not from this item's working context. Compact the context
or start a fresh one at that boundary where the host allows it.

Finish only when the selected endpoint has observed evidence. An external
blocker, unresolved material decision or needed authority can leave it
incomplete; report the exact gap and next transition. Keep resumable state in
the project's handoff convention. Return the work item, the endpoint reached
by name, such as ready to merge, rather than only the PR state, the verified
revision and destination when applicable, PR and integration evidence,
and any remaining limitation. Match each completion claim to a returned result
for that specific action and target. A successful merge does not confirm branch
deletion: a deletion flag is a request, and deletion of an earlier branch says
nothing about the repair branch. An acknowledgment likewise does not confirm
cleanup or message delivery. Verify required outcomes; omit optional unconfirmed
claims or label them unconfirmed, without implying failure. Apply this to the
whole report, including tables and parenthetical remarks, following
[agent-writing](../agent-writing/SKILL.md) and ending with its
[Left open block](../agent-writing/SKILL.md#end-with-a-left-open-block).

Call remote CI green, or a PR ready, only after `delivery-wait` reports it
satisfied for the current head commit, and then say so in plain words. A
`no-checks` result means the head has no remote CI: say that instead, and
rest readiness on the local gate result, as
[pr-readiness](../address-feedback/references/pr-readiness.md) says. Call a
local check passing from its actual result on the tested content. Treat a
failure as flaky or transient only after its failing log shows it is
intermittent. Blaming something other than the change, or leaving the failure
out of the required repair, needs its own evidence; a flaky failure the change
introduced is in scope. A failure the change neither caused nor addresses is
[filed and fixed](#defects-the-work-did-not-cause)
as its own work item, unless its fix needs the person's decision: then report
it, with that decision, without filing it.
