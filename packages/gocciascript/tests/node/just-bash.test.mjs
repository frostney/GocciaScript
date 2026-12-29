/** `gocciascript/just-bash` in a just-bash shell, as installed packages. */

import assert from "node:assert/strict";
import { after, before, test } from "node:test";
import { goccia } from "gocciascript/just-bash";
import { Bash } from "just-bash";
import { startSite } from "../site.mjs";

const ENDLESS = "for (const _ of Array(4e9).keys()) {}";
const shell = (limits, files) =>
  new Bash({ cwd: "/work", customCommands: [goccia(limits)], files });
const ran = async (bash, command, options) => {
  const { stdout, stderr, exitCode } = await bash.exec(command, options);
  return { stdout, stderr, exitCode };
};
const ok = (stdout) => ({ stdout, stderr: "", exitCode: 0 });

let site;
before(async () => {
  site = await startSite();
});
after(() => site.close());

test("goccia runs a file, which imports what is beside it", async () => {
  const bash = shell(
    {},
    {
      "/work/sub/a.ts":
        "import { b } from './b'; import d from '../data.json'; console.log(b + d.n);",
      "/work/sub/b.ts": "export const b: number = 40;",
      "/work/data.json": '{ "n": 2 }',
    },
  );
  assert.deepEqual(await ran(bash, "goccia sub/a.ts"), ok("42\n"));
  assert.deepEqual(
    await ran(bash, "cd sub && goccia /work/sub/a.ts"),
    ok("42\n"),
  );
});

test("goccia runs -e and standard input, and reads a pipe", async () => {
  const bash = shell();
  assert.deepEqual(
    await ran(bash, "goccia -e 'console.log(1 + 1)'"),
    ok("2\n"),
  );
  assert.deepEqual(
    await ran(bash, "echo 'console.log(\"ü\")' | goccia"),
    ok("ü\n"),
  );
  assert.deepEqual(
    await ran(bash, "echo 'console.log(3)' | goccia -"),
    ok("3\n"),
  );
  assert.deepEqual(
    await ran(
      bash,
      `printf 'grün\\nrot\\n' | goccia -e 'import fs from "fs"; console.log(fs.readFileSync("/dev/stdin", "utf8").trim().split("\\n").length)' | cat`,
    ),
    ok("2\n"),
  );
});

test("the script and the shell share their files", async () => {
  const bash = shell({}, { "/work/old.txt": "old" });
  await bash.exec(
    `goccia -e 'import fs from "fs"; fs.mkdirSync("a/b", { recursive: true }); fs.writeFileSync("a/b/ü 1.txt", "neu"); fs.writeFileSync("b.bin", new Uint8Array([0, 255, 10])); fs.rmSync("old.txt");'`,
  );
  assert.deepEqual(
    await ran(bash, "cat 'a/b/ü 1.txt'; ls"),
    ok("neua\nb.bin\n"),
  );
  assert.deepEqual(
    await bash.fs.readFileBuffer("/work/b.bin"),
    new Uint8Array([0, 255, 10]),
  );
});

test("a failed script and one out of time keep their files", async () => {
  const bash = shell({ timeoutMs: 200 });
  const failed = await ran(
    bash,
    `goccia -e 'import fs from "fs"; fs.writeFileSync("failed", "1"); throw new Error("no");'`,
  );
  assert.equal(failed.exitCode, 1);
  assert.match(failed.stderr, /Error: no/);
  const late = await ran(
    bash,
    `goccia -e 'import fs from "fs"; fs.writeFileSync("late", "1"); ${ENDLESS}'`,
  );
  assert.equal(late.exitCode, 1);
  assert.match(late.stderr, /timed out after 200ms/);
  assert.deepEqual(await ran(bash, "ls"), ok("failed\nlate\n"));
});

test("a shell that stops stops the script", async () => {
  const bash = shell({ timeoutMs: 30_000 });
  const started = performance.now();
  const { exitCode } = await ran(bash, `goccia -e '${ENDLESS}'`, {
    signal: AbortSignal.timeout(150),
  });
  assert.equal(exitCode, 124);
  assert.ok(performance.now() - started < 2000);
  assert.deepEqual(await ran(bash, "goccia -e 'console.log(1)'"), ok("1\n"));
});

test("the limits and the network are the host's", async () => {
  const bash = shell({ maxMemory: 32 * 2 ** 20, allowNet: [site.host] });
  const full = await ran(
    bash,
    "goccia -e 'const a = []; for (const i of Array(1e8).keys()) a.push({ i });'",
  );
  assert.match(full.stderr, /memory limit/);
  assert.deepEqual(
    await ran(
      bash,
      `goccia -e 'console.log(await (await fetch("${site.url}/a")).text())'`,
    ),
    ok("site answers /a\n"),
  );
  const refused = await ran(
    shell(),
    `goccia -e 'await fetch("${site.url}/a")'`,
  );
  assert.equal(refused.exitCode, 1);
  assert.match(refused.stderr, /PermissionDenied: net/);
  assert.throws(() => goccia({ allowNet: ["https://x"] }), /allowNet/);
});

test("a script calls the program's functions", async () => {
  const said = [];
  const bash = shell({
    timeoutMs: 1000,
    functions: {
      say: (text) => void said.push(text),
      // a shell keeps commands from timers, and these are the program's
      later: async (n) => {
        await new Promise((resolve) => setTimeout(resolve, 20));
        const { stdout } = await bash.exec("cat /work/n");
        return Number(stdout) + n;
      },
    },
    modules: { "app:files": { list: () => ["a"] } },
  });
  assert.deepEqual(
    await ran(
      bash,
      `echo 40 > n; goccia -e 'import { list } from "app:files"; say("good morning"); console.log(await later(2), list())'`,
    ),
    ok("42 [ 'a' ]\n"),
  );
  assert.deepEqual(said, ["good morning"]);
  assert.throws(() => goccia({ functions: { "a b"() {} } }), /"a b" is not/);
  const taken = await ran(
    shell({ functions: { console() {} } }),
    "goccia -e '1'",
  );
  assert.equal(taken.exitCode, 1);
  assert.match(taken.stderr, /has a global "console"/);
});

test("a command's script is not read for its last value", async () => {
  const getter =
    "({ get a() { console.log('read'); throw new Error('no'); } })";
  assert.deepEqual(
    await ran(shell(), `goccia -e "console.log('done'); ${getter}"`),
    ok("done\n"),
  );
});

test("two commands run at once", async () => {
  const bash = shell();
  const both = await Promise.all(
    [1, 2].map((n) => ran(bash, `goccia -e 'console.log(${n})'`)),
  );
  assert.deepEqual(both, [ok("1\n"), ok("2\n")]);
});

test("a wrong command line says how it is used", async () => {
  const bash = shell();
  for (const [command, message] of [
    ["goccia", /no script/],
    ["goccia -e", /-e needs code/],
    ["goccia --no", /unknown option --no/],
    ["goccia a.ts b", /takes no arguments/],
  ]) {
    const { exitCode, stderr } = await ran(bash, command);
    assert.equal(exitCode, 2);
    assert.match(stderr, message);
    assert.match(stderr, /Usage: goccia/);
  }
  const missing = await ran(bash, "goccia none.ts");
  assert.deepEqual(missing, {
    stdout: "",
    stderr: "goccia: none.ts: No such file or directory\n",
    exitCode: 1,
  });
  assert.match((await ran(bash, "goccia --help")).stdout, /Usage: goccia/);
});
