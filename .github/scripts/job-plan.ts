#!/usr/bin/env bun
/**
 * Plans which jobs of a workflow a pull request runs, from the files it
 * changed and what each job reads (.github/job-plan.yml, docs/build-system.md,
 * "Which jobs a pull request runs").
 *
 * A job runs when the pull request changed a file the job reads, or a file a
 * job it needs reads into what it hands on. A job that runs takes every job
 * it needs with it. A changed path that no job in the plan reads, and that
 * the plan does not list as read by none, runs every job, and so does a path
 * under `run-all` (the workflows, the actions and scripts they use, the plan
 * and this script). Any event other than `pull_request`, and a pull request
 * whose changed files cannot be listed, runs every job.
 *
 * Usage:
 *   bun .github/scripts/job-plan.ts plan --workflow pr.yml
 *     (in a workflow's `plan` job; reads EVENT, BASE and HEAD from the
 *     environment, writes `skip=<JSON list of job ids>` to GITHUB_OUTPUT)
 *   bun .github/scripts/job-plan.ts check
 *   bun .github/scripts/job-plan.ts replay --workflow pr.yml < changed-paths.txt
 *   bun .github/scripts/job-plan.ts --self-test
 */

import { appendFileSync, readFileSync } from "node:fs";
import { spawnSync } from "node:child_process";
import { dirname, join } from "node:path";
import { fileURLToPath } from "node:url";

const ROOT = join(dirname(fileURLToPath(import.meta.url)), "../..");
const PLAN_FILE = ".github/job-plan.yml";
const PLAN_JOB = "plan";
const STATUS_FUNCTION = /\b(?:always|cancelled|failure|success)\(\)/;

type JobEntry = { reads?: string[]; checks?: string[] };
type Plan = {
  "run-all": string[];
  "read-by-none": string[];
  groups?: Record<string, string[]>;
  workflows: Record<string, Record<string, JobEntry | null>>;
};
type WorkflowStep = { run?: string };
type WorkflowJob = {
  needs?: string | string[];
  if?: string | boolean;
  outputs?: Record<string, string>;
  steps?: WorkflowStep[];
};
type Workflow = { jobs: Record<string, WorkflowJob> };
type Result = { run: Map<string, string>; skip: string[]; runAll: string | null };

// ── Paths ──────────────────────────────────────────────────────────────

// `**` matches across directories, `*` and `?` within one name.
const globToRegExp = (pattern: string): RegExp => {
  let source = "";
  let i = 0;
  while (i < pattern.length) {
    if (pattern.startsWith("**/", i)) {
      source += "(?:.*/)?";
      i += 3;
    } else if (pattern.startsWith("**", i)) {
      source += ".*";
      i += 2;
    } else if (pattern[i] === "*") {
      source += "[^/]*";
      i += 1;
    } else if (pattern[i] === "?") {
      source += "[^/]";
      i += 1;
    } else {
      source += pattern[i].replace(/[.+^${}()|[\]\\]/g, "\\$&");
      i += 1;
    }
  }
  return new RegExp(`^${source}$`);
};

const matcherCache = new Map<string, RegExp>();
const matches = (pattern: string, path: string): boolean => {
  let re = matcherCache.get(pattern);
  if (!re) {
    re = globToRegExp(pattern);
    matcherCache.set(pattern, re);
  }
  return re.test(path);
};

const anyMatch = (patterns: string[], path: string): boolean => patterns.some((pattern) => matches(pattern, path));

// `@name` stands for the group of that name.
const expand = (plan: Plan, entries: string[] | undefined, errors?: string[], where?: string): string[] => {
  const out: string[] = [];
  for (const entry of entries ?? []) {
    if (entry.startsWith("@")) {
      const group = plan.groups?.[entry.slice(1)];
      if (!group) {
        errors?.push(`${where}: no group ${entry}`);
        continue;
      }
      out.push(...expand(plan, group, errors, `group ${entry}`));
    } else {
      out.push(entry);
    }
  }
  return out;
};

// ── The job graph ──────────────────────────────────────────────────────

const needsOf = (job: WorkflowJob | undefined): string[] => {
  if (!job?.needs) return [];
  return Array.isArray(job.needs) ? job.needs : [job.needs];
};

const plannedJobs = (workflow: Workflow): string[] => Object.keys(workflow.jobs).filter((id) => id !== PLAN_JOB);

// What a job reads: its own reads and checks, and what each job it needs
// reads into what it hands on (that job's reads, not its checks), all the
// way up.
const effectiveReads = (plan: Plan, name: string, workflow: Workflow): Map<string, string[]> => {
  const entries = plan.workflows[name] ?? {};
  const handsOn = new Map<string, string[]>();
  const flow = (id: string, seen: Set<string>): string[] => {
    const known = handsOn.get(id);
    if (known) return known;
    if (seen.has(id)) return [];
    seen.add(id);
    const own = expand(plan, entries[id]?.reads);
    const above = needsOf(workflow.jobs[id])
      .filter((need) => need !== PLAN_JOB)
      .flatMap((need) => flow(need, seen));
    const all = [...own, ...above];
    handsOn.set(id, all);
    return all;
  };
  const result = new Map<string, string[]>();
  for (const id of plannedJobs(workflow)) {
    const above = needsOf(workflow.jobs[id])
      .filter((need) => need !== PLAN_JOB)
      .flatMap((need) => flow(need, new Set()));
    result.set(id, [...expand(plan, entries[id]?.reads), ...expand(plan, entries[id]?.checks), ...above]);
  }
  return result;
};

// Every pattern any job of any workflow in the plan reads.
const allReads = (plan: Plan): string[] => {
  const out: string[] = [];
  for (const jobs of Object.values(plan.workflows)) {
    for (const entry of Object.values(jobs)) {
      out.push(...expand(plan, entry?.reads), ...expand(plan, entry?.checks));
    }
  }
  return out;
};

const runEverything = (workflow: Workflow, reason: string): Result => {
  const run = new Map<string, string>();
  for (const id of plannedJobs(workflow)) run.set(id, reason);
  return { run, skip: [], runAll: reason };
};

const planJobs = (plan: Plan, name: string, workflow: Workflow, changed: string[]): Result => {
  const runAll = expand(plan, plan["run-all"]);
  const readByNone = expand(plan, plan["read-by-none"]);
  const known = allReads(plan);
  const reads = effectiveReads(plan, name, workflow);
  const run = new Map<string, string>();
  for (const path of changed) {
    if (anyMatch(runAll, path)) return runEverything(workflow, `${path} changes what every job runs`);
    if (!anyMatch(known, path) && !anyMatch(readByNone, path)) {
      return runEverything(workflow, `${path} is a path the plan does not know`);
    }
    for (const [id, patterns] of reads) {
      if (!run.has(id) && anyMatch(patterns, path)) run.set(id, `reads ${path}`);
    }
  }
  // A job that runs takes every job it needs with it.
  const queue = [...run.keys()];
  while (queue.length > 0) {
    const id = queue.shift() as string;
    for (const need of needsOf(workflow.jobs[id])) {
      if (need === PLAN_JOB || run.has(need)) continue;
      run.set(need, `needed by ${id}`);
      queue.push(need);
    }
  }
  const skip = plannedJobs(workflow).filter((id) => !run.has(id));
  return { run, skip, runAll: null };
};

// ── Checking the plan against the workflows ────────────────────────────

// Splits an expression at the `&&` and `||` outside parentheses and quotes.
const topLevel = (expression: string): { terms: string[]; hasOr: boolean } => {
  const terms: string[] = [];
  let depth = 0;
  let quote = false;
  let start = 0;
  let hasOr = false;
  for (let i = 0; i < expression.length; i += 1) {
    const ch = expression[i];
    if (ch === "'") quote = !quote;
    if (quote) continue;
    if (ch === "(") depth += 1;
    else if (ch === ")") depth -= 1;
    else if (depth === 0 && (expression.startsWith("&&", i) || expression.startsWith("||", i))) {
      if (expression[i] === "|") hasOr = true;
      terms.push(expression.slice(start, i).trim());
      start = i + 2;
      i += 1;
    }
  }
  terms.push(expression.slice(start).trim());
  return { terms, hasOr };
};

const askClause = (id: string): string => `!contains(fromJSON(needs.plan.outputs.skip), '${id}')`;
const PLAN_SUCCEEDED = "needs.plan.result == 'success'";

const checkCondition = (name: string, id: string, job: WorkflowJob, errors: string[]): void => {
  if (!needsOf(job).includes(PLAN_JOB)) errors.push(`${name}: job ${id} does not need the plan job`);
  const raw = typeof job.if === "string" ? job.if.trim() : "";
  const expression = raw.replace(/^\$\{\{([\s\S]*)\}\}$/, "$1").replace(/\s+/g, " ").trim();
  const { terms, hasOr } = topLevel(expression);
  if (hasOr || !terms.includes(askClause(id))) {
    errors.push(`${name}: job ${id}'s condition does not ask the plan with ${askClause(id)} as one of its && terms`);
  }
  if (STATUS_FUNCTION.test(expression) && !terms.includes(PLAN_SUCCEEDED)) {
    errors.push(`${name}: job ${id}'s condition calls a status function, so it must also require ${PLAN_SUCCEEDED}`);
  }
};

const checkPlan = (plan: Plan, workflows: Map<string, Workflow>, tracked: string[]): string[] => {
  const errors: string[] = [];
  const patterns: { pattern: string; where: string }[] = [];
  const note = (entries: string[] | undefined, where: string): void => {
    for (const pattern of expand(plan, entries, errors, where)) patterns.push({ pattern, where });
  };
  note(plan["run-all"], "run-all");
  note(plan["read-by-none"], "read-by-none");
  for (const [group, entries] of Object.entries(plan.groups ?? {})) note(entries, `group @${group}`);

  for (const [name, entries] of Object.entries(plan.workflows)) {
    const workflow = workflows.get(name);
    if (!workflow) {
      errors.push(`${name}: the plan names a workflow that does not exist`);
      continue;
    }
    for (const id of Object.keys(entries)) {
      if (id === PLAN_JOB) errors.push(`${name}: the plan job itself has no entry`);
      else if (!(id in workflow.jobs)) errors.push(`${name}: the plan names job ${id}, which the workflow no longer has`);
      note(entries[id]?.reads, `${name} ${id} reads`);
      note(entries[id]?.checks, `${name} ${id} checks`);
    }
    const planner = workflow.jobs[PLAN_JOB];
    if (!planner) {
      errors.push(`${name}: the workflow has no ${PLAN_JOB} job`);
    } else {
      if (needsOf(planner).length > 0) errors.push(`${name}: the ${PLAN_JOB} job needs no other job`);
      if (planner.if !== undefined) errors.push(`${name}: the ${PLAN_JOB} job runs whatever the event`);
      if (planner.outputs?.skip?.replace(/\s+/g, "") !== "${{steps.plan.outputs.skip}}") {
        errors.push(`${name}: the ${PLAN_JOB} job's output skip is not steps.plan.outputs.skip`);
      }
      const command = `.github/scripts/job-plan.ts plan --workflow ${name}`;
      if (!(planner.steps ?? []).some((step) => (step.run ?? "").includes(command))) {
        errors.push(`${name}: the ${PLAN_JOB} job does not run ${command}`);
      }
    }
    for (const id of plannedJobs(workflow)) {
      if (!(id in entries)) errors.push(`${name}: job ${id} is not in the plan`);
      checkCondition(name, id, workflow.jobs[id], errors);
    }
  }

  for (const { pattern, where } of patterns) {
    if (!tracked.some((path) => matches(pattern, path))) errors.push(`${where}: ${pattern} matches no tracked file`);
  }
  const reads = allReads(plan);
  for (const path of tracked) {
    if (anyMatch(expand(plan, plan["read-by-none"]), path) && anyMatch(reads, path)) {
      errors.push(`read-by-none: ${path} is read by a job`);
    }
  }
  return errors;
};

// ── Reading the repository ─────────────────────────────────────────────

const readPlan = (): Plan => Bun.YAML.parse(readFileSync(join(ROOT, PLAN_FILE), "utf8")) as Plan;

const readWorkflows = (plan: Plan): Map<string, Workflow> => {
  const workflows = new Map<string, Workflow>();
  for (const name of Object.keys(plan.workflows)) {
    try {
      workflows.set(name, Bun.YAML.parse(readFileSync(join(ROOT, ".github/workflows", name), "utf8")) as Workflow);
    } catch {
      // reported by checkPlan as a workflow that does not exist
    }
  }
  return workflows;
};

const git = (args: string[]): { ok: boolean; out: string; err: string } => {
  const result = spawnSync("git", args, { cwd: ROOT, encoding: "utf8", maxBuffer: 1 << 28 });
  return { ok: result.status === 0, out: result.stdout ?? "", err: (result.stderr ?? "").trim() };
};

const trackedFiles = (): string[] => {
  const result = git(["ls-files", "-z"]);
  if (!result.ok) throw new Error(`git ls-files failed: ${result.err}`);
  return result.out.split("\0").filter((path) => path !== "");
};

// The files the pull request changed: from the merge base of its base and
// head to its head, as the pull request's own diff shows them. A rename is a
// deletion and an addition, so both names count.
const changedFiles = (base: string, head: string): { files: string[] } | { error: string } => {
  const mergeBase = git(["merge-base", base, head]);
  if (!mergeBase.ok) return { error: `git merge-base ${base} ${head} failed: ${mergeBase.err}` };
  const diff = git(["diff", "--name-only", "--no-renames", "-z", mergeBase.out.trim(), head]);
  if (!diff.ok) return { error: `git diff failed: ${diff.err}` };
  return { files: diff.out.split("\0").filter((path) => path !== "") };
};

const option = (name: string): string | undefined => {
  const index = process.argv.indexOf(name);
  return index >= 0 ? process.argv[index + 1] : undefined;
};

const report = (workflow: Workflow, result: Result, changed: string[] | null): string => {
  const lines = ["### Which jobs run", ""];
  if (changed) lines.push(`${changed.length} changed file(s).`, "");
  if (result.runAll) lines.push(`Every job runs: ${result.runAll}.`, "");
  lines.push("| Job | Runs | Because |", "|---|---|---|");
  for (const id of plannedJobs(workflow)) {
    const because = result.run.get(id);
    lines.push(`| \`${id}\` | ${because ? "yes" : "skipped"} | ${because ?? "it reads no changed file"} |`);
  }
  return `${lines.join("\n")}\n`;
};

const commandPlan = (): number => {
  const name = option("--workflow");
  const plan = readPlan();
  const workflows = readWorkflows(plan);
  const workflow = name ? workflows.get(name) : undefined;
  if (!name || !workflow) {
    console.error(`::error::job-plan: no workflow ${name ?? "(missing --workflow)"} in ${PLAN_FILE}`);
    return 1;
  }
  const errors = checkPlan(plan, workflows, trackedFiles());
  if (errors.length > 0) {
    for (const error of errors) console.error(`::error::job-plan: ${error}`);
    return 1;
  }
  const event = process.env.EVENT ?? "";
  let result: Result;
  let changed: string[] | null = null;
  if (event !== "pull_request") {
    result = runEverything(workflow, `the event is ${event || "unknown"}, not a pull request`);
  } else {
    const listed = changedFiles(process.env.BASE ?? "", process.env.HEAD ?? "");
    if ("error" in listed) {
      console.log(`::warning::job-plan: the changed files could not be listed, so every job runs: ${listed.error}`);
      result = runEverything(workflow, "the changed files could not be listed");
    } else {
      changed = listed.files;
      result = planJobs(plan, name, workflow, changed);
    }
  }
  const text = report(workflow, result, changed);
  console.log(text);
  if (process.env.GITHUB_STEP_SUMMARY) appendFileSync(process.env.GITHUB_STEP_SUMMARY, text);
  const output = `skip=${JSON.stringify(result.skip)}\n`;
  if (process.env.GITHUB_OUTPUT) appendFileSync(process.env.GITHUB_OUTPUT, output);
  else process.stdout.write(output);
  return 0;
};

const commandCheck = (): number => {
  const plan = readPlan();
  const errors = checkPlan(plan, readWorkflows(plan), trackedFiles());
  for (const error of errors) console.error(`job-plan: ${error}`);
  if (errors.length === 0) console.log("job-plan: the plan covers every job of its workflows");
  return errors.length === 0 ? 0 : 1;
};

const commandReplay = async (): Promise<number> => {
  const name = option("--workflow") ?? "";
  const plan = readPlan();
  const workflow = readWorkflows(plan).get(name);
  if (!workflow) {
    console.error(`job-plan: no workflow ${name}`);
    return 1;
  }
  const changed = (await Bun.stdin.text()).split("\n").filter((path) => path !== "");
  const result = planJobs(plan, name, workflow, changed);
  console.log(JSON.stringify({ run: [...result.run.keys()], skip: result.skip, runAll: result.runAll }));
  return 0;
};

// ── Self-test ──────────────────────────────────────────────────────────

const selfTest = (): number => {
  let failures = 0;
  const expect = (label: string, ok: boolean, detail: unknown): void => {
    if (!ok) {
      failures += 1;
      console.error(`self-test: ${label}: ${JSON.stringify(detail)}`);
    }
  };
  const ask = (id: string): string => `\${{ ${askClause(id)} }}`;
  const workflow = (): Workflow => ({
    jobs: {
      plan: {
        outputs: { skip: "${{ steps.plan.outputs.skip }}" },
        steps: [{ run: "bun .github/scripts/job-plan.ts plan --workflow w.yml" }],
      },
      build: { needs: "plan", if: ask("build") },
      test: { needs: ["plan", "build"], if: ask("test") },
      report: { needs: ["plan", "test"], if: `\${{ !cancelled() && ${PLAN_SUCCEEDED} && ${askClause("report")} }}` },
      docs: { needs: "plan", if: ask("docs") },
    },
  });
  const plan = (): Plan => ({
    "run-all": [".github/workflows/**"],
    "read-by-none": ["LICENSE"],
    groups: { engine: ["source/**"] },
    workflows: {
      "w.yml": {
        build: { reads: ["@engine"], checks: ["format.pas"] },
        test: { reads: ["tests/**"] },
        report: { reads: ["scripts/report.js"] },
        docs: { reads: ["docs/**", "*.md"] },
      },
    },
  });
  const tracked = [
    ".github/workflows/w.yml",
    "LICENSE",
    "source/a.pas",
    "format.pas",
    "tests/a.js",
    "scripts/report.js",
    "docs/a.md",
    "README.md",
  ];
  const check = (p: Plan, w: Workflow, files = tracked): string[] => checkPlan(p, new Map([["w.yml", w]]), files);
  const failsWith = (label: string, errors: string[], text: string): void =>
    expect(label, errors.length === 1 && errors[0].includes(text), errors);

  expect("the sample plan passes", check(plan(), workflow()).length === 0, check(plan(), workflow()));

  // Each of these fails alone.
  const gained = workflow();
  gained.jobs.lint = { needs: "plan", if: ask("lint") };
  failsWith("a workflow job the plan does not name", check(plan(), gained), "job lint is not in the plan");
  const gone = plan();
  gone.workflows["w.yml"].lint = { reads: ["docs/**"] };
  failsWith("a plan job the workflow no longer has", check(gone, workflow()), "the plan names job lint");
  const unasked = workflow();
  unasked.jobs.docs.if = undefined;
  failsWith("a condition that no longer asks the plan", check(plan(), unasked), "job docs's condition does not ask");
  const ored = workflow();
  ored.jobs.docs.if = `\${{ ${askClause("docs")} || always() }}`;
  expect("a condition that ors the plan away", check(plan(), ored).some((e) => e.includes("does not ask")), check(plan(), ored));
  const wrongId = workflow();
  wrongId.jobs.docs.if = ask("build");
  failsWith("a condition that asks for another job", check(plan(), wrongId), "job docs's condition does not ask");
  const unsure = workflow();
  unsure.jobs.report.if = `\${{ !cancelled() && ${askClause("report")} }}`;
  failsWith("a status function without the plan's result", check(plan(), unsure), `must also require ${PLAN_SUCCEEDED}`);
  const unneeded = workflow();
  unneeded.jobs.docs.needs = undefined;
  failsWith("a job that does not need the plan", check(plan(), unneeded), "job docs does not need the plan job");
  failsWith(
    "a path in the plan that no longer exists",
    check(plan(), workflow(), tracked.filter((path) => path !== "scripts/report.js")),
    "scripts/report.js matches no tracked file",
  );
  const missingGroup = plan();
  missingGroup.workflows["w.yml"].build = { reads: ["@nothing"] };
  expect("an unknown group", check(missingGroup, workflow()).some((e) => e.includes("no group @nothing")), "");
  const overlap = plan();
  overlap["read-by-none"].push("docs/a.md");
  failsWith("a read-by-none path a job reads", check(overlap, workflow()), "read-by-none: docs/a.md is read by a job");
  const noPlanner = workflow();
  delete noPlanner.jobs.plan;
  expect("a workflow without the plan job", check(plan(), noPlanner).some((e) => e.includes("has no plan job")), "");

  // Planning.
  const runs = (changed: string[]): string[] => [...planJobs(plan(), "w.yml", workflow(), changed).run.keys()].sort();
  const same = (label: string, got: string[], want: string[]): void =>
    expect(label, JSON.stringify(got) === JSON.stringify([...want].sort()), { got, want });
  same("a docs change runs docs only", runs(["docs/a.md"]), ["docs"]);
  same("a top-level Markdown file runs docs", runs(["README.md"]), ["docs"]);
  same("a test change runs the build it needs and the report on it", runs(["tests/a.js"]), ["build", "test", "report"]);
  same("an engine change runs what the build hands on", runs(["source/a.pas"]), ["build", "test", "report"]);
  same("a build check runs the build alone", runs(["format.pas"]), ["build"]);
  same("a report script runs its whole chain", runs(["scripts/report.js"]), ["build", "test", "report"]);
  same("a path no job reads runs nothing", runs(["LICENSE"]), []);
  same("an unknown path runs every job", runs(["docs/a.md", "unknown.txt"]), ["build", "test", "report", "docs"]);
  same("a workflow change runs every job", runs([".github/workflows/w.yml"]), ["build", "test", "report", "docs"]);
  same("a deleted file counts", runs(["tests/gone.js"]), ["build", "test", "report"]);
  same("nothing changed runs nothing", runs([]), []);
  expect("skipped jobs are listed", JSON.stringify(planJobs(plan(), "w.yml", workflow(), ["docs/a.md"]).skip) ===
    JSON.stringify(["build", "test", "report"]), "");
  same("a glob's * stays inside a directory", runs(["docs/x/y.md"]), ["docs"]);
  expect("*.md does not reach into directories", !matches("*.md", "website/a.md"), "");
  expect("** matches no directory at all", matches("a/**/b", "a/b") && matches("a/**/b", "a/x/y/b"), "");
  if (failures === 0) console.log("job-plan: self-test passed");
  return failures === 0 ? 0 : 1;
};

const main = async (): Promise<number> => {
  if (process.argv.includes("--self-test")) return selfTest();
  switch (process.argv[2]) {
    case "plan":
      return commandPlan();
    case "check":
      return commandCheck();
    case "replay":
      return commandReplay();
    default:
      console.error("usage: job-plan.ts plan --workflow <file> | check | replay --workflow <file> | --self-test");
      return 2;
  }
};

process.exit(await main());
