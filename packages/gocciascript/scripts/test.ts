#!/usr/bin/env bun
/**
 * Installs the built package from its tarball, as npm would, and uses it:
 *
 *   bun scripts/test.ts --package <package> [node|bun|eve|browser]...
 *
 * `<package>` is the directory scripts/build.ts wrote, or a tarball of it.
 * `node` and `bun` run the package's tests and `examples/npm-package` on that
 * runtime, `node` the compiler over a program that uses its types too, `eve` an
 * agent in development and as a deployment, and `browser` the pages of a Vite
 * and a Next.js project in the browsers `BROWSERS` names (all three without
 * it), which `npx playwright install` gets. All four without a name.
 */

import { deepStrictEqual } from "node:assert/strict";
import { execFileSync, spawn } from "node:child_process";
import {
  chmodSync,
  cpSync,
  mkdirSync,
  mkdtempSync,
  readdirSync,
  readFileSync,
  rmSync,
  writeFileSync,
} from "node:fs";
import { tmpdir } from "node:os";
import path from "node:path";
import { parseArgs } from "node:util";
import { startSite } from "../tests/site.mjs";

const { values, positionals } = parseArgs({
  options: { package: { type: "string" } },
  allowPositionals: true,
});
if (!values.package) throw new Error("--package is needed");
const tests = path.resolve(import.meta.dirname, "../tests");
const browsers = (process.env.BROWSERS ?? "chromium firefox webkit").split(" ");
/** npm's commands are scripts there, which only a shell starts. */
const shell = process.platform === "win32";
const scratch = mkdtempSync(path.join(tmpdir(), "gocciascript-test-"));

const quiet = {
  EVE_TELEMETRY_DISABLED: "1",
  NEXT_TELEMETRY_DISABLED: "1",
  npm_config_audit: "false",
  npm_config_fund: "false",
  npm_config_update_notifier: "false",
};
const run = (
  cwd: string,
  command: string,
  args: string[],
  env: Record<string, string> = {},
) =>
  execFileSync(command, args, {
    cwd,
    env: { ...process.env, ...quiet, ...env },
    stdio: "inherit",
    shell,
  });

function pack(directory: string): string {
  run(directory, "npm", ["pack", "--pack-destination", scratch]);
  const [name] = readdirSync(scratch);
  return path.join(scratch, name);
}
const given = path.resolve(values.package);
const tarball = given.endsWith(".tgz") ? given : pack(given);
cpSync(path.join(tests, "site.mjs"), path.join(scratch, "site.mjs"));

/** A copy of the project `tests/<name>`, with the package installed. */
function install(name: string): string {
  const project = path.join(scratch, name);
  cpSync(path.join(tests, name), project, {
    recursive: true,
    filter: (file) => path.basename(file) !== "node_modules",
  });
  run(project, "npm", ["install", "--no-package-lock", tarball]);
  return project;
}

/** Runs the program that the website's first page shows, which prints what the
 *  ones in other languages do. */
function checkSteps(project: string, command: string): void {
  const repository = path.resolve(import.meta.dirname, "../../..");
  cpSync(
    path.join(repository, "examples/npm-package/steps.mjs"),
    path.join(project, "steps.mjs"),
  );
  const printed = execFileSync(command, ["steps.mjs"], {
    cwd: project,
    encoding: "utf8",
    shell,
  });
  const expected = readFileSync(
    path.join(repository, "scripts/library/languages/steps.txt"),
    "utf8",
  );
  const lines = (text: string) => text.trimEnd().split(/\r?\n/);
  deepStrictEqual(lines(printed), lines(expected));
}

/** The code and the outputs of the website's WebAssembly page. */
async function pageSamples() {
  const lib = path.resolve(import.meta.dirname, "../../../website/src/lib");
  // not a literal, or the type-check here would read the website too
  const page = await import(path.join(lib, "webassembly.ts"));
  type Framework = { id: string; steps: { code: string }[] };
  type Sample = { id: string; code: string; output: { text: string }[] };
  const sample = ({ code, output }: Sample) => ({
    code,
    output: output.map(({ text }) => text).join("\n"),
  });
  const named = <T extends { id: string }>(items: T[], id: string) => {
    const item = items.find((one) => one.id === id);
    if (!item) throw new Error(`the page has no ${id}`);
    return item;
  };
  return {
    files: Object.fromEntries(
      [page.PRICE, ...page.FIRST_RUN_WITHOUT_FUNCTIONS.files].map(
        ({ name, text }: Record<string, string>) => [name, text],
      ),
    ),
    justBash: named(page.FRAMEWORKS as Framework[], "just-bash").steps.at(-1)
      ?.code,
    node: sample(named(page.HOSTS as Sample[], "node")),
    steps: page.EXTEND_STEPS.map(({ sample: one }: { sample: Sample }) =>
      sample(one),
    ),
    session: page.SESSION.map(sample),
  };
}

const groups: Record<string, () => Promise<void> | void> = {
  async node() {
    const project = install("node");
    writeFileSync(
      path.join(project, "page.json"),
      JSON.stringify(await pageSamples()),
    );
    const files = readdirSync(project).filter((file) =>
      file.endsWith(".test.mjs"),
    );
    run(project, "node", ["--test", ...files]);
    run(project, "node", [
      path.resolve(import.meta.dirname, "../node_modules/typescript/bin/tsc"),
      ...["--noEmit", "--strict", "--target", "es2023"],
      ...["--module", "nodenext", "--skipLibCheck", "types.mts"],
    ]);
    checkSteps(project, "node");
  },

  bun() {
    const project = install("node");
    // Bun's node:wasi gives a module no standard input, so not the command
    run(project, "bun", [
      // Bun gives a test 5 s, and one here makes 300 runs
      ...["test", "--timeout", "60000"],
      ...["./core.test.mjs", "./functions.test.mjs", "./just-bash.test.mjs"],
    ]);
    checkSteps(project, "bun");
  },

  async eve() {
    const project = install("eve");
    const site = await startSite();
    const env = { SITE_HOST: site.host };
    const evaluate = (...args: string[]) =>
      new Promise<void>((resolve, reject) => {
        // not execFileSync, which would stop the site too
        spawn("npx", ["eve", "eval", "--strict", ...args], {
          cwd: project,
          env: { ...process.env, ...quiet, ...env },
          stdio: "inherit",
        }).on("close", (code) =>
          code === 0 ? resolve() : reject(new Error(`eve eval: ${code}`)),
        );
      });
    let server: ReturnType<typeof spawn> | undefined;
    const deployed = path.join(scratch, "deployed");
    const cache = path.join(project, ".eve/sandbox-cache");
    try {
      await evaluate();
      run(project, "npx", ["eve", "build"], env);
      // As a serverless function has it: the build's files alone, no cache to
      // write to, which eve has at the project's path, and a directory for
      // temporary files.
      cpSync(path.join(project, ".output"), path.join(deployed, ".output"), {
        recursive: true,
      });
      rmSync(cache, { recursive: true, force: true });
      mkdirSync(cache, { recursive: true });
      chmodSync(cache, 0o555);
      const temporary = path.join(scratch, "temporary");
      mkdirSync(temporary);
      const port = 20_000 + Math.floor(Math.random() * 20_000);
      server = spawn("node", [".output/server/index.mjs"], {
        cwd: deployed,
        env: {
          PATH: process.env.PATH,
          HOME: temporary,
          TMPDIR: temporary,
          PORT: `${port}`,
          ...quiet,
          ...env,
        },
        stdio: "inherit",
      });
      const url = `http://127.0.0.1:${port}`;
      for (let tries = 0; tries < 100; tries++) {
        if (
          await fetch(url).then(
            () => true,
            () => false,
          )
        )
          break;
        await new Promise((resolve) => setTimeout(resolve, 100));
      }
      await evaluate("--url", url);
      if (
        !readdirSync(temporary).some((name) => name.startsWith("gocciascript-"))
      )
        throw new Error(
          "the deployment kept no sandbox in the temporary directory",
        );
      chmodSync(cache, 0o755);
    } finally {
      server?.kill();
      await site.close();
    }
  },

  browser() {
    const project = install("browser");
    // On a developer's machine this would remove browsers other projects use.
    // Without --with-deps, which installs Ubuntu packages (pr.yml).
    if (process.env.CI)
      run(project, "npx", ["playwright", "install", ...browsers]);
    run(project, "node", ["node_modules/vite/bin/vite.js", "build"]);
    run(project, "node", ["node_modules/next/dist/bin/next", "build"]);
    run(project, "node", ["--test", "browser.test.mjs"], {
      BROWSERS: browsers.join(" "),
    });
  },
};

try {
  for (const name of positionals.length > 0
    ? positionals
    : Object.keys(groups)) {
    if (!groups[name]) throw new Error(`no tests are named ${name}`);
    console.log(`\n== ${name}`);
    await groups[name]();
  }
} finally {
  rmSync(scratch, { recursive: true, force: true });
}
