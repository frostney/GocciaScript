# AGENTS.md

Instructions for **AI coding assistants** (Cursor, Claude Code, and similar) working in this repository.

## Contributing guide vs this file

| | Purpose |
|---|--------|
| **[CONTRIBUTING.md](CONTRIBUTING.md)** | **Contributing guide for all contributors**—humans and agents. Workflow, critical rules, testing, Pascal code style, formatting, build/run reference, documentation index. If it affects what may be merged, it belongs there. |
| **This file (`AGENTS.md`; `CLAUDE.md` imports it)** | **Agent-only** context: how assistants should operate in this repo, where to read first, and what not to duplicate. It does **not** replace CONTRIBUTING. |

Assistants should treat CONTRIBUTING as authoritative for contribution requirements. Use this file for assistant-specific expectations and navigation, not a second copy of CONTRIBUTING.

## Expectations for assistants

- **Follow the [known-good-route operating loop](https://github.com/frostney/known-good-route#operating-loop)** for repository work. A defect in its skills or helpers is fixed upstream in known-good-route, not worked around here.
- **Vendored vs repo-native skills**: skills listed in `skills-lock.json` are vendored by the skills CLI. Never hand-edit them; fix them upstream (known-good-route for its skills). Edit a repo-native skill (`prepare-release`, `gocciascript-issue-validation`, `optimize-runtime`, `profile-report-review`) only when the user asks to change that skill.
- **Take an ADR's number with `npx tsx scripts/adr.ts new "<title>"`**, which reserves it on `origin` so no other branch can hold it ([Numbering](docs/adr/README.md#numbering)). This replaces the vendored `domain-modeling` skill's "highest number plus one", which gives parallel branches the same number.
- **ADRs are append-only**: when a decision changes, write a new ADR that supersedes or refines the old one and keep the old one (`docs/adr/README.md`). This overrides the installed `domain-modeling` skill's "delete the old ADR".
- **Infer architecture boundaries during planning**: when a change touches website routes, API handlers, generated reports, external services, credentials, artifacts, caches, CI outputs, or deployment/build steps, identify where the work belongs (build time, request time, client time, CI/scheduled time) and compare against existing project patterns before implementing. Do not rely on the user or a skill checklist to spell this out.
- **Search the real source layout**: when prompts, automations, or audits search this repo, target `source/units`, `source/shared`, `source/app`, `tests`, `scripts`, and `website/src` explicitly. Do not assume a generic root `src/` tree; `source/generated` is generated data and should only be inspected or regenerated when the task specifically requires it.
- **Do source deep-dives before policy claims**: evidence is what you read in the source and watched when you ran it, not the story told about it. For ECMAScript the normative source is ECMA-262/ECMA-402 (see [TC39 spec lookup](#tc39-spec-lookup)); classify each surface as shim-, parser-, runtime-, or object-model-level by the mechanism it needs.
- **Cap every heavy run on a shared Linux machine**: the engine's default memory ceiling bounds only its own heap and charged native storage (half the available memory, at most 8 GiB), not builds or the whole process. Run a whole gate, build, full test suite, test262 or benchmark run as one command in a memory-capped scope, confirm the cap applies before the work starts, and give a probe that tests a memory limit its own `--max-memory` as well (the depth, fuzz and exponential probes below run through `scripts/depth-probe.ts` instead, which caps them itself). [Memory Caps on a Shared Linux Machine](docs/contributing/memory-caps.md) has the command, how to budget caps across runs and how to read a kernel OOM report.
- **Cap memory for depth, fuzz and exponential probes**: run them through `scripts/depth-probe.ts`, which caps every probe process's memory and time, or wrap an ad-hoc run as `systemd-run --user --scope -q -p MemoryMax=3G -p MemorySwapMax=0 -- timeout 120 <command>`. Uncapped probes have grown a runner to 27 GB and set off the host's OOM killer. See [Tooling — Depth and Fuzz Probe](docs/contributing/tooling.md#depth-and-fuzz-probe).
- **Remove a benchmark driver's leftover temp directories by marker**, with
  `node scripts/lib/owned-temp-dir.js --clean-stale`, never with a prefix glob
  such as `rm -rf /tmp/goccia-awfy-*`, which deletes other runs' live
  directories. See [Benchmark Driver Temp Directories](docs/contributing/temp-directories.md).
- **Decline a review finding that asks to pin Bun in a workflow**:
  [Workflow — Bun in the workflows](docs/contributing/workflow.md#bun-in-the-workflows)
  has the rule.
- **A release's milestone holds exactly what the release ships**: before the
  release pull request, give that milestone every issue closed as completed
  since the last tag ([a patch release cut from a
  tag](docs/build-system.md#patch-release-without-the-rest-of-main) takes only
  its own fix's), move its open issues to the next version's milestone
  unless the release itself closes them, and rewrite both descriptions. Every
  milestone is named after a version: when the next version is planned for
  other work, rename that milestone and those directly after it to one version
  later, the highest first and only up to the first unused number, and open a
  new one under the freed number.
  Check again for new commits on `main` just before merging.
- **Never clean before a build**: lwpt compiles into directories of its own and
  keys its cache by the compiler, the options and every source, so a merge, a
  branch switch or a regenerated resource needs no clean build. A failure is
  one of the reported source line.

## Build and test scope

Always name the target(s) needed, for example `lwpt build testrunner`, and run
only the relevant tests during development. Follow [Build System's focused
workflow](docs/build-system.md#build-specific-components), including its
full-suite gate and intentional full-build exceptions.

## TC39 spec lookup

For ECMAScript or ECMA-402 behavior, use the project TC39 MCP server before falling back to web sources or large spec HTML files. The canonical project MCP config lives under `.agents/mcp/`, with client-facing links/adapters for supported tools. The shared JSON shape is:

```json
{
  "mcpServers": {
    "tc39": {
      "command": "npx",
      "args": ["-y", "tc39-mcp@0.6.7"]
    }
  }
}
```

Use `spec.search` when you do not know the clause id, `clause.get` when you do, `spec.crossrefs` to follow abstract-operation dependencies, `spec.diff` / `spec.history` for prose drift, `test262.search` and `test262.get` to map clauses to conformance tests, and `proposal.list` / `proposal.get` for proposal-stage features. When making durable claims in code review, issues, or PR notes, record the spec, edition, clause id, section number, and snapshot SHA when the MCP response provides one. If `tc39-mcp` is unavailable, fall back to the official TC39 sources (`tc39.es/ecma262`, `tc39.es/ecma402`) rather than guessing.

## Quick checks

```bash
bash fixtures/ffi/build.sh  # once in a new checkout: the library the FFI tests load
lwpt build testrunner && ./build/GocciaTestRunner -P tests  # after substantive changes
lwpt build bundler && ./build/GocciaBundler example.js  # build and run the bundler
lwpt format --check # before push / PR
```

Assistants pass `-P` and never run `--trust`; [Testing requirements](CONTRIBUTING.md#3-testing-requirements) explains why.

## Quick reference

The authoritative command reference lives in [Build System](docs/build-system.md).
Use that file for build targets, CLI options, configuration-file behavior,
`GocciaRunner`, `GocciaTestRunner`, `GocciaBenchmarkRunner`, and
`GocciaBundler` examples. Keep this file agent-only; do not duplicate build or
runtime command lists here.

## Where to go next

- **Engine shape:** [docs/architecture.md](docs/architecture.md), [docs/bytecode-vm.md](docs/bytecode-vm.md), [docs/core-patterns.md](docs/core-patterns.md)
- **After a merge:** `main` is delivered to CI, the website and the nightly prerelease without a further step; [Workflow — After a merge](docs/contributing/workflow.md#after-a-merge) says how to check each for the merged commit
- **Optional extended agent skills:** [.agents/skills/](.agents/skills/) (installable playbooks; not a substitute for CONTRIBUTING)
- **Runtime optimization waves:** [.agents/skills/optimize-runtime/SKILL.md](.agents/skills/optimize-runtime/SKILL.md) — Use when closing the bytecode-vs-QuickJS gap or running a measured runtime optimization wave. Benchmark-gated; keep only measured wins

<!-- known-good-route:agents:begin -->

## Agent skills

Generated from the `metadata.agents-role` and `metadata.agents-text` of the skills installed in `.agents/skills`. Edit outside the `known-good-route:agents` markers only.

Delivery (`ORCHESTRATION.md`): entry points that develop, review, test or publish a change continue through `/deliver` to the `merged` endpoint. A defaulted setting gives way to a default stated in the person's standing global agent instructions.

- Always apply `agent-writing`: Lead with the answer in plain words, define or drop unfamiliar labels, keep the evidence, re-run the check behind a claim before correcting it, and end work handoffs with a Left open block.
- Start with `/code-review`: Review a PR, branch, or worktree for evidence-backed findings.
- Start with `/create-issue`: File a project-aligned GitHub issue from a short description.
- Start with `/create-pr`: Publish the current change as a pull request and bring it to ready for review.
- Start with `/create-release`: Prepare or publish a release through the repository's release workflow.
- Start with `/deliver`: Carry one feature, bug, issue, branch, or PR to its verified delivery endpoint.
- Start with `/implement`: Develop an issue or idea until its requirements are verified.
- Start with `/milestone-rush`: Complete one confirmed milestone, from its work items to its release.
- Start with `/roadmap-review`: Turn current project evidence into a verified version plan.
- Start with `/run-retro`: Review a workstream and agree process improvements.
- Start with `/test-against-spec`: Test a change against its requirements through the real interface.
- Start with `/update-pr`: Push new changes to an existing pull request and refresh its metadata.

<!-- known-good-route:agents:end -->
