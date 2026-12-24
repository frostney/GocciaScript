/** `npx gocciascript`, as an installed package. */

import assert from "node:assert/strict";
import { spawn } from "node:child_process";
import {
  mkdirSync,
  mkdtempSync,
  readFileSync,
  rmSync,
  writeFileSync,
} from "node:fs";
import { tmpdir } from "node:os";
import path from "node:path";
import { after, before, test } from "node:test";
import { run } from "gocciascript";
import { startSite } from "../site.mjs";

const manifest = path.resolve(
  import.meta.dirname,
  "node_modules/gocciascript/package.json",
);
const { version, bin } = JSON.parse(readFileSync(manifest, "utf8"));
const windows = process.platform === "win32";
/** What npm links and `npx` starts; on Windows a script that starts Node. */
const command = path.resolve(manifest, "../../.bin/gocciascript");

let directory;
let site;
before(async () => {
  site = await startSite();
  directory = mkdtempSync(path.join(tmpdir(), "gocciascript cli-"));
  mkdirSync(path.join(directory, "sub"));
  mkdirSync(path.join(directory, "beside"));
  writeFileSync(path.join(directory, "sub/data.json"), '{ "n": 41 }');
  writeFileSync(
    path.join(directory, "sub/main.ts"),
    'import { add } from "./add"; import { n } from "./data.json"; console.log(add(n));',
  );
  writeFileSync(
    path.join(directory, "sub/add.ts"),
    "export const add = (n: number) => n + 1;",
  );
  writeFileSync(path.join(directory, "ü 1.js"), "console.log('ü');");
});
after(async () => {
  rmSync(directory, { recursive: true, force: true });
  await site.close();
});

/** The script's output, without what the runner says about the run around it. */
const withoutBanner = (text) =>
  text.replace(/^(?:Running script|Reading| {2}Lex:).*\n/gm, "");

function cli(args, { cwd = directory, input = "" } = {}) {
  const child = windows
    ? spawn(
        process.execPath,
        [path.resolve(manifest, "..", bin.gocciascript), ...args],
        { cwd },
      )
    : spawn(command, args, { cwd });
  let stdout = "";
  let stderr = "";
  child.stdout.on("data", (chunk) => {
    stdout += chunk;
  });
  child.stderr.on("data", (chunk) => {
    stderr += chunk;
  });
  child.stdin.on("error", () => {});
  child.stdin.end(input);
  return new Promise((resolve) => {
    child.on("close", (exitCode) => {
      resolve({ exitCode, stdout: withoutBanner(stdout), stderr });
    });
  });
}
const ok = (stdout) => ({ exitCode: 0, stdout, stderr: "" });

test("a file runs, by relative and absolute path, with its imports", async () => {
  assert.deepEqual(await cli(["sub/main.ts"]), ok("42\n"));
  assert.deepEqual(await cli(["ü 1.js"]), ok("ü\n"));
  if (windows) return;
  assert.deepEqual(
    await cli([path.join(directory, "sub/main.ts")]),
    ok("42\n"),
  );
  // outside the current directory
  const cwd = path.join(directory, "beside");
  for (const file of ["../sub/main.ts", path.join(directory, "sub/main.ts")])
    assert.deepEqual(await cli([file], { cwd }), ok("42\n"));
});

test("-e and standard input run, with Intl's locales", async () => {
  const format = "console.log(new Intl.NumberFormat('de-DE').format(1234.5));";
  assert.deepEqual(await cli(["-e", format]), ok("1.234,5\n"));
  assert.deepEqual(await cli([], { input: format }), ok("1.234,5\n"));
  assert.deepEqual(await cli(["-"], { input: format }), ok("1.234,5\n"));
});

test("the exit code tells a failed script", async () => {
  const thrown = await cli(["-e", 'throw new Error("no");']);
  assert.equal(thrown.exitCode, 1);
  assert.match(thrown.stdout + thrown.stderr, /Error: no/);
  const wrong = await cli(["-e", "let x = ;"]);
  assert.equal(wrong.exitCode, 1);
  assert.match(wrong.stdout + wrong.stderr, /SyntaxError/);
  const missing = await cli(["none.js"]);
  assert.notEqual(missing.exitCode, 0);
  assert.equal((await cli(["-e"])).exitCode, 2);
});

test("the runner's options hold", async () => {
  const late = await cli([
    "-e",
    "for (const _ of Array(4e9).keys()) {}",
    "--timeout=200",
  ]);
  assert.equal(late.exitCode, 1);
  assert.match(late.stdout + late.stderr, /timed out after 200ms/);
  assert.deepEqual(
    await cli(["-e", "var n = 1; console.log(n);", "--compat-var"]),
    ok("1\n"),
  );
  const ask = `console.log(await (await fetch("${site.url}/a")).text());`;
  const refused = await cli(["-e", ask]);
  assert.equal(refused.exitCode, 1);
  assert.match(refused.stdout + refused.stderr, /PermissionDenied: net/);
  assert.deepEqual(
    await cli(["-e", ask, `--allow-net=${site.host}`]),
    ok("site answers /a\n"),
  );
});

test("--version and --help", async () => {
  assert.deepEqual(await cli(["--version"]), ok(`${version}\n`));
  const { exitCode, stdout } = await cli(["--help"]);
  assert.equal(exitCode, 0);
  assert.match(stdout, /Usage: gocciascript/);
  assert.match(stdout, /--compat-var/);
});

test("`compat` has the names of the engine's own options", async () => {
  const { stdout } = await cli(["--help"]);
  const names = new Set(
    Array.from(stdout.matchAll(/--compat-([a-z-]+)/g), ([, name]) => name),
  );
  names.delete("all");
  await assert.rejects(run("1;", { compat: ["none"] }), (error) => {
    assert.deepEqual(
      error.message.replace(/.* one of /, "").split(", "),
      [...names].sort(),
    );
    return true;
  });
});
