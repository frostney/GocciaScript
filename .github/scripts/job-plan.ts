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
 * `check` also holds ci.yml and engine.yml to one list of `on.push.paths`,
 * which leaves out the merges that change only the website or documentation.
 *
 * `plan` runs the self-test and `check` first. On a pull request a failure
 * fails the plan job, so every job that needs it is skipped and the run
 * fails. On any other event it warns and every job runs.
 *
 * Usage:
 *   bun .github/scripts/job-plan.ts plan --workflow pr.yml
 *     (in a workflow's `plan` job; reads EVENT, BASE and HEAD from the
 *     environment, writes `skip=<JSON list of job ids>` to GITHUB_OUTPUT)
 *   bun .github/scripts/job-plan.ts check
 *   bun .github/scripts/job-plan.ts replay --workflow pr.yml < changed-paths.txt
 *   bun .github/scripts/job-plan.ts --self-test
 */

import { appendFileSync, mkdtempSync, readFileSync, rmSync, writeFileSync } from "node:fs";
import { spawnSync } from "node:child_process";
import { tmpdir } from "node:os";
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
type WorkflowStep = { id?: string; run?: string; env?: Record<string, unknown>; "continue-on-error"?: unknown };
type WorkflowJob = {
  needs?: string | string[];
  if?: string | boolean;
  outputs?: Record<string, string>;
  steps?: WorkflowStep[];
  "continue-on-error"?: unknown;
};
type Workflow = { on?: unknown; jobs: Record<string, WorkflowJob> };
type Result = { run: Map<string, string>; skip: string[]; runAll: string | null };

// ── Paths ──────────────────────────────────────────────────────────────

// Bun's globs: `**` matches across directories, `*` and `?` within one name.
const matcherCache = new Map<string, Bun.Glob>();
const matches = (pattern: string, path: string): boolean => {
  let glob = matcherCache.get(pattern);
  if (!glob) {
    glob = new Bun.Glob(pattern);
    matcherCache.set(pattern, glob);
  }
  return glob.match(path);
};

const anyMatch = (patterns: string[], path: string): boolean => patterns.some((pattern) => matches(pattern, path));

// `@name` stands for the group of that name.
const expand = (
  plan: Plan,
  entries: string[] | undefined,
  errors?: string[],
  where?: string,
  within: string[] = [],
): string[] => {
  const out: string[] = [];
  for (const entry of entries ?? []) {
    if (entry.startsWith("@")) {
      const group = plan.groups?.[entry.slice(1)];
      if (!group) {
        errors?.push(`${where}: no group ${entry}`);
        continue;
      }
      if (within.includes(entry)) {
        errors?.push(`${where}: group ${entry} includes itself`);
        continue;
      }
      out.push(...expand(plan, group, errors, `group ${entry}`, [...within, entry]));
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
// What the plan step must be given. A wrong commit here (the head twice, or
// the merge commit) would diff a commit against itself, find no change and
// skip every job.
const PLAN_ENV: Record<string, string> = {
  EVENT: "${{github.event_name}}",
  BASE: "${{github.event.pull_request.base.sha}}",
  HEAD: "${{github.event.pull_request.head.sha}}",
};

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

const isStringList = (value: unknown): boolean =>
  Array.isArray(value) && value.every((item) => typeof item === "string");
const isMap = (value: unknown): value is Record<string, unknown> =>
  typeof value === "object" && value !== null && !Array.isArray(value);

// A misspelt key or a list where a map belongs would leave a job with no
// reads, so the plan's shape is checked before anything else.
const checkShape = (plan: unknown): string[] => {
  const errors: string[] = [];
  if (!isMap(plan)) return ["the plan is not a map"];
  for (const key of Object.keys(plan)) {
    if (!["run-all", "read-by-none", "groups", "workflows"].includes(key)) errors.push(`unknown top-level key ${key}`);
  }
  for (const key of ["run-all", "read-by-none"]) {
    if (!isStringList(plan[key])) errors.push(`${key} is not a list of paths`);
  }
  if (plan.groups !== undefined) {
    if (!isMap(plan.groups)) errors.push("groups is not a map");
    else for (const [name, entries] of Object.entries(plan.groups)) {
      if (!isStringList(entries)) errors.push(`group ${name} is not a list of paths`);
    }
  }
  if (!isMap(plan.workflows)) return [...errors, "workflows is not a map"];
  for (const [name, jobs] of Object.entries(plan.workflows)) {
    if (!isMap(jobs)) {
      errors.push(`${name} is not a map of jobs`);
      continue;
    }
    for (const [id, entry] of Object.entries(jobs)) {
      if (entry === null) continue;
      if (!isMap(entry)) {
        errors.push(`${name} ${id} is neither empty nor a map of reads and checks`);
        continue;
      }
      for (const key of Object.keys(entry)) {
        if (key !== "reads" && key !== "checks") errors.push(`${name} ${id} has an unknown key ${key}`);
        else if (!isStringList(entry[key])) errors.push(`${name} ${id} ${key} is not a list of paths`);
      }
    }
  }
  return errors;
};

// The lines of a step's script that are not comments.
const commandLines = (run: string | undefined): string[] =>
  (run ?? "").split("\n").map((line) => line.trim()).filter((line) => line !== "" && !line.startsWith("#"));

const checkPlan = (plan: Plan, workflows: Map<string, Workflow>, tracked: string[]): string[] => {
  const shape = checkShape(plan);
  if (shape.length > 0) return shape;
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
      const reason = unreadable.get(name);
      errors.push(reason ? `${name}: the workflow cannot be read: ${reason}` : `${name}: the plan names a workflow that does not exist`);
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
      if (planner["continue-on-error"] !== undefined) errors.push(`${name}: the ${PLAN_JOB} job may not continue on error`);
      const command = `bun .github/scripts/job-plan.ts plan --workflow ${name}`;
      const step = (planner.steps ?? []).find((candidate) => candidate.id === "plan");
      if (!step || !commandLines(step.run).includes(command)) {
        errors.push(`${name}: the ${PLAN_JOB} job's step plan does not run ${command}`);
      } else if (step["continue-on-error"] !== undefined) {
        errors.push(`${name}: the ${PLAN_JOB} job's step plan may not continue on error`);
      } else {
        for (const [key, want] of Object.entries(PLAN_ENV)) {
          const got = step.env?.[key];
          if (typeof got !== "string" || got.replace(/\s+/g, "") !== want) {
            errors.push(`${name}: the ${PLAN_JOB} job's step plan must set ${key} to ${want}`);
          }
        }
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

// The workflows that a push to main starts only when it changes more than the
// website or documentation. GitHub filters each by its own on.push.paths.
const FILTERED_ON_PUSH = ["ci.yml", "engine.yml"];

const checkPushPaths = (workflows: Map<string, Workflow>): string[] => {
  const errors: string[] = [];
  const lists = FILTERED_ON_PUSH.flatMap((name) => {
    const workflow = workflows.get(name);
    if (!workflow) {
      errors.push(`${name}: the workflow cannot be read: ${unreadable.get(name) ?? "it does not exist"}`);
      return [];
    }
    const push = isMap(workflow.on) ? workflow.on.push : undefined;
    const paths = isMap(push) ? push.paths : undefined;
    if (!isStringList(paths)) {
      errors.push(`${name}: on.push.paths is not a list of paths`);
      return [];
    }
    return [{ name, paths: JSON.stringify(paths) }];
  });
  const [first, ...rest] = lists;
  for (const { name, paths } of rest) {
    if (paths !== first.paths) errors.push(`${name}: on.push.paths is not the same list as ${first.name}'s`);
  }
  return errors;
};

// ── Reading the repository ─────────────────────────────────────────────

const readPlan = (): Plan => Bun.YAML.parse(readFileSync(join(ROOT, PLAN_FILE), "utf8")) as Plan;

// The shape is checked first, so a plan the planner cannot read stops here
// instead of failing later on a field it lacks.
const readCheckedPlan = (): { plan: Plan } | { errors: string[] } => {
  let plan: Plan;
  try {
    plan = readPlan();
  } catch (error) {
    return { errors: [`${PLAN_FILE} cannot be read: ${error instanceof Error ? error.message : String(error)}`] };
  }
  const errors = checkShape(plan);
  return errors.length > 0 ? { errors } : { plan };
};

// A workflow that cannot be read or parsed is left out, with the reason, and
// checkPlan reports it.
const unreadable = new Map<string, string>();
const readWorkflows = (names: string[]): Map<string, Workflow> => {
  const workflows = new Map<string, Workflow>();
  for (const name of names) {
    try {
      workflows.set(name, Bun.YAML.parse(readFileSync(join(ROOT, ".github/workflows", name), "utf8")) as Workflow);
    } catch (error) {
      unreadable.set(name, error instanceof Error ? error.message : String(error));
    }
  }
  return workflows;
};

const git = (args: string[], cwd = ROOT): { ok: boolean; out: string; err: string } => {
  const result = spawnSync("git", args, { cwd, encoding: "utf8", maxBuffer: 1 << 28 });
  return { ok: result.status === 0, out: result.stdout ?? "", err: (result.stderr ?? "").trim() };
};

const trackedFiles = (): string[] => {
  const result = git(["ls-files", "-z"]);
  if (!result.ok) throw new Error(`git ls-files failed: ${result.err}`);
  return result.out.split("\0").filter((path) => path !== "");
};

const checkRepository = (plan: Plan): string[] => [
  ...checkPlan(plan, readWorkflows(Object.keys(plan.workflows)), trackedFiles()),
  ...checkPushPaths(readWorkflows(FILTERED_ON_PUSH)),
];

// The files the pull request changed: from the merge base of its base and
// head to its head, as the pull request's own diff shows them. A rename is a
// deletion and an addition, so both names count.
const changedFiles = (base: string, head: string, cwd = ROOT): { files: string[] } | { error: string } => {
  const mergeBase = git(["merge-base", base, head], cwd);
  if (!mergeBase.ok) return { error: `git merge-base ${base} ${head} failed: ${mergeBase.err}` };
  const diff = git(["diff", "--name-only", "--no-renames", "-z", mergeBase.out.trim(), head], cwd);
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

const writeSkip = (skip: string[]): void => {
  const output = `skip=${JSON.stringify(skip)}\n`;
  if (process.env.GITHUB_OUTPUT) appendFileSync(process.env.GITHUB_OUTPUT, output);
  else process.stdout.write(output);
};

const commandPlan = (): number => {
  const name = option("--workflow");
  const event = process.env.EVENT ?? "";
  // On a pull request a broken plan fails the run. Off one nothing is
  // planned, so it only warns: a push to main still runs every job.
  const broken = (errors: string[]): number => {
    if (event === "pull_request") {
      for (const error of errors) console.error(`::error::job-plan: ${error}`);
      return 1;
    }
    for (const error of errors) console.log(`::warning::job-plan: ${error}`);
    writeSkip([]);
    return 0;
  };
  const read = readCheckedPlan();
  if ("errors" in read) return broken(read.errors);
  const { plan } = read;
  const workflows = readWorkflows(Object.keys(plan.workflows));
  const workflow = name ? workflows.get(name) : undefined;
  if (!name || !workflow) {
    const reason = name ? unreadable.get(name) : undefined;
    return broken([
      reason ? `${name}: the workflow cannot be read: ${reason}` : `no workflow ${name ?? "(missing --workflow)"} in ${PLAN_FILE}`,
    ]);
  }
  const errors = checkRepository(plan);
  if (selfTest() !== 0) errors.push("the planner's self-test failed");
  if (errors.length > 0 && event === "pull_request") return broken(errors);
  for (const error of errors) console.log(`::warning::job-plan: ${error}`);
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
  writeSkip(result.skip);
  return 0;
};

const commandCheck = (): number => {
  const read = readCheckedPlan();
  const errors = "errors" in read ? read.errors : checkRepository(read.plan);
  for (const error of errors) console.error(`job-plan: ${error}`);
  if (errors.length === 0) console.log("job-plan: the plan covers every job of its workflows");
  return errors.length === 0 ? 0 : 1;
};

const commandReplay = async (): Promise<number> => {
  const name = option("--workflow") ?? "";
  const read = readCheckedPlan();
  if ("errors" in read) {
    for (const error of read.errors) console.error(`job-plan: ${error}`);
    return 1;
  }
  const { plan } = read;
  const workflow = readWorkflows(Object.keys(plan.workflows)).get(name);
  if (!workflow) {
    console.error(`job-plan: no workflow ${name}`);
    return 1;
  }
  const groupErrors: string[] = [];
  expand(plan, plan["run-all"], groupErrors, "run-all");
  expand(plan, plan["read-by-none"], groupErrors, "read-by-none");
  for (const [id, entry] of Object.entries(plan.workflows[name] ?? {})) {
    expand(plan, entry?.reads, groupErrors, `${name} ${id} reads`);
    expand(plan, entry?.checks, groupErrors, `${name} ${id} checks`);
  }
  if (groupErrors.length > 0) {
    for (const error of groupErrors) console.error(`job-plan: ${error}`);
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
        steps: [
          {
            id: "plan",
            env: {
              EVENT: "${{ github.event_name }}",
              BASE: "${{ github.event.pull_request.base.sha }}",
              HEAD: "${{ github.event.pull_request.head.sha }}",
            },
            run: "bun .github/scripts/job-plan.ts plan --workflow w.yml",
          },
        ],
      },
      build: { needs: "plan", if: ask("build") },
      test: { needs: ["plan", "build"], if: ask("test") },
      report: { needs: ["plan", "test"], if: `\${{ !cancelled() && ${PLAN_SUCCEEDED} && ${askClause("report")} }}` },
      publish: { needs: ["plan", "report"], if: ask("publish") },
      docs: { needs: "plan", if: ask("docs") },
    },
  });
  const plan = (): Plan => ({
    "run-all": [".github/workflows/**"],
    "read-by-none": ["LICENSE"],
    groups: { engine: ["source/**"] },
    workflows: {
      "w.yml": {
        build: { reads: ["@engine"], checks: ["lwpt.toml"] },
        test: { reads: ["tests/**"] },
        report: { reads: ["scripts/report.js"] },
        publish: null,
        docs: { reads: ["docs/**", "*.md", ".github/workflows/**"] },
      },
    },
  });
  const tracked = [
    ".github/workflows/w.yml",
    "LICENSE",
    "source/a.pas",
    "lwpt.toml",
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

  const quoted = workflow();
  quoted.jobs.docs.if = `\${{ github.head_ref != 'a || (b' && ${askClause("docs")} }}`;
  expect("an || or ( inside a quoted string is no operator", check(plan(), quoted).length === 0, check(plan(), quoted));
  const noWorkflow = plan();
  noWorkflow.workflows["other.yml"] = {};
  failsWith("a workflow that does not exist", check(noWorkflow, workflow()), "other.yml: the plan names a workflow that does not exist");
  const plannerNeeds = workflow();
  plannerNeeds.jobs.plan.needs = "docs";
  expect("a plan job that needs another job", check(plan(), plannerNeeds).some((e) => e.includes("the plan job needs no other job")), "");
  const plannerIf = workflow();
  plannerIf.jobs.plan.if = "github.event_name == 'pull_request'";
  failsWith("a plan job with a condition", check(plan(), plannerIf), "the plan job runs whatever the event");
  const plannerOutput = workflow();
  plannerOutput.jobs.plan.outputs = { skip: "[]" };
  failsWith("a plan job whose output is not the planner's", check(plan(), plannerOutput), "output skip is not");
  const plannerComment = workflow();
  plannerComment.jobs.plan.steps = [{ id: "plan", run: "# bun .github/scripts/job-plan.ts plan --workflow w.yml\necho skip=[]" }];
  failsWith("a plan job that only names the command in a comment", check(plan(), plannerComment), "step plan does not run");
  const plannerSoft = workflow();
  plannerSoft.jobs.plan["continue-on-error"] = true;
  failsWith("a plan job that may continue on error", check(plan(), plannerSoft), "may not continue on error");
  const misspelt = plan() as unknown as { workflows: Record<string, Record<string, unknown>> };
  misspelt.workflows["w.yml"].test = { read: ["tests/**"] };
  failsWith("a misspelt key in a job's entry", check(misspelt as unknown as Plan, workflow()), "w.yml test has an unknown key read");
  const listed = plan() as unknown as { workflows: Record<string, Record<string, unknown>> };
  listed.workflows["w.yml"].test = ["tests/**"];
  failsWith("a job's entry written as a list", check(listed as unknown as Plan, workflow()), "neither empty nor a map");
  const topKey = plan() as unknown as Record<string, unknown>;
  topKey["run_all"] = [];
  failsWith("an unknown top-level key", check(topKey as unknown as Plan, workflow()), "unknown top-level key run_all");

  const nested = workflow();
  nested.jobs.docs.if = `\${{ !(github.ref == 'x' && ${askClause("docs")} && github.actor == 'y') }}`;
  failsWith("the plan's clause inside a negated group", check(plan(), nested), "job docs's condition does not ask");
  const grouped = workflow();
  grouped.jobs.docs.if = `\${{ (github.ref == 'x' || github.actor == 'y') && ${askClause("docs")} }}`;
  expect("an || inside parentheses is one term", check(plan(), grouped).length === 0, check(plan(), grouped));
  const stepSoft = workflow();
  (stepSoft.jobs.plan.steps as WorkflowStep[])[0]["continue-on-error"] = true;
  failsWith("a plan step that may continue on error", check(plan(), stepSoft), "step plan may not continue on error");
  const headTwice = workflow();
  (headTwice.jobs.plan.steps as WorkflowStep[])[0].env = {
    EVENT: "${{ github.event_name }}",
    BASE: "${{ github.event.pull_request.head.sha }}",
    HEAD: "${{ github.event.pull_request.head.sha }}",
  };
  failsWith("a plan step whose base is the head", check(plan(), headTwice), "must set BASE to");
  const noEnv = workflow();
  delete (noEnv.jobs.plan.steps as WorkflowStep[])[0].env;
  const noEnvErrors = check(plan(), noEnv);
  expect("a plan step without its env", noEnvErrors.length === 3 && noEnvErrors.every((e) => e.includes("must set")), noEnvErrors);
  const badRunAll = plan() as unknown as Record<string, unknown>;
  badRunAll["run-all"] = ".github/**";
  failsWith("run-all that is not a list", check(badRunAll as unknown as Plan, workflow()), "run-all is not a list of paths");
  const badGroup = plan() as unknown as { groups: Record<string, unknown> };
  badGroup.groups.engine = "source/**";
  failsWith("a group that is not a list", check(badGroup as unknown as Plan, workflow()), "group engine is not a list of paths");
  const badReads = plan() as unknown as { workflows: Record<string, Record<string, unknown>> };
  badReads.workflows["w.yml"].test = { reads: "tests/**" };
  failsWith("reads that are not a list", check(badReads as unknown as Plan, workflow()), "w.yml test reads is not a list of paths");
  const cyclic = plan();
  (cyclic.groups as Record<string, string[]>).engine = ["source/**", "@engine"];
  expect("a group that includes itself", check(cyclic, workflow()).some((e) => e.includes("group @engine includes itself")), check(cyclic, workflow()));

  const pushed = (ci: unknown, engine: unknown): string[] =>
    checkPushPaths(new Map([["ci.yml", { on: ci, jobs: {} }], ["engine.yml", { on: engine, jobs: {} }]]));
  const onPush = (...paths: string[]): unknown => ({ push: { branches: ["main"], paths } });
  const samePaths = pushed(onPush("**", "!docs/**"), onPush("**", "!docs/**"));
  expect("two workflows with the same push paths", samePaths.length === 0, samePaths);
  failsWith("push paths that differ", pushed(onPush("**", "!docs/**"), onPush("**")), "engine.yml: on.push.paths is not the same list as ci.yml's");
  failsWith("push paths in another order", pushed(onPush("**", "!docs/**"), onPush("!docs/**", "**")), "not the same list");
  failsWith("a workflow without push paths", pushed(onPush("**"), { push: { branches: ["main"] } }), "engine.yml: on.push.paths is not a list");

  // Planning.
  const runs = (changed: string[]): string[] => [...planJobs(plan(), "w.yml", workflow(), changed).run.keys()].sort();
  const same = (label: string, got: string[], want: string[]): void =>
    expect(label, JSON.stringify(got) === JSON.stringify([...want].sort()), { got, want });
  same("a docs change runs docs only", runs(["docs/a.md"]), ["docs"]);
  same("a top-level Markdown file runs docs", runs(["README.md"]), ["docs"]);
  const chain = ["build", "test", "report", "publish"];
  same("a test change runs the build it needs and everything after it", runs(["tests/a.js"]), chain);
  same("an engine change flows through every job after the build", runs(["source/a.pas"]), chain);
  same("a build check runs the build alone", runs(["lwpt.toml"]), ["build"]);
  same("a report script runs its whole chain", runs(["scripts/report.js"]), chain);
  same("a path no job reads runs nothing", runs(["LICENSE"]), []);
  same("an unknown path runs every job", runs(["docs/a.md", "unknown.txt"]), [...chain, "docs"]);
  same("a workflow change runs every job", runs([".github/workflows/w.yml"]), [...chain, "docs"]);
  same("a deleted file counts", runs(["tests/gone.js"]), chain);
  same("nothing changed runs nothing", runs([]), []);
  expect("skipped jobs are listed", JSON.stringify(planJobs(plan(), "w.yml", workflow(), ["docs/a.md"]).skip) ===
    JSON.stringify(chain), "");
  same("a glob's * stays inside a directory", runs(["docs/x/y.md"]), ["docs"]);
  expect("*.md does not reach into directories", !matches("*.md", "website/a.md"), "");
  expect("** matches no directory at all", matches("a/**/b", "a/b") && matches("a/**/b", "a/x/y/b"), "");
  expect("? matches one character of a name, not a /", matches("docs/a?c", "docs/abc") && !matches("docs/a?c", "docs/a/c"), "");
  expect("a . is a dot", !matches("a.b", "axb"), "");

  // A rename counts under both names, from a real repository.
  const repo = mkdtempSync(join(tmpdir(), "job-plan-"));
  try {
    const run = (...args: string[]): boolean =>
      git(["-c", "user.name=job-plan", "-c", "user.email=job-plan@invalid", "-c", "commit.gpgsign=false", ...args], repo).ok;
    run("init", "-q");
    writeFileSync(join(repo, "old.txt"), "the same contents\n".repeat(20));
    run("add", "old.txt");
    run("commit", "-q", "-m", "base");
    const base = git(["rev-parse", "HEAD"], repo).out.trim();
    run("mv", "old.txt", "new.txt");
    run("commit", "-q", "-m", "rename");
    const listed = changedFiles(base, "HEAD", repo);
    same("a rename counts under both names", "files" in listed ? listed.files.sort() : [], ["new.txt", "old.txt"]);
    expect("a commit that is not there cannot be listed", "error" in changedFiles(base, "0".repeat(40), repo), "");
  } finally {
    rmSync(repo, { recursive: true, force: true });
  }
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
