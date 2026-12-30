/** `gocciascript` itself, as an installed package. */

import assert from "node:assert/strict";
import { availableParallelism } from "node:os";
import { after, before, test } from "node:test";
import { guidance, run, runFile } from "gocciascript";
import { startSite } from "../site.mjs";

const ENDLESS = "for (const _ of Array(4e9).keys()) {}";
/** How a script waits in real time. */
const SLEEP =
  "await Atomics.waitAsync(new Int32Array(new SharedArrayBuffer(4)), 0, 0, ";
const text = (files) =>
  Object.fromEntries(
    Object.entries(files).map(([path, bytes]) => [
      path,
      Buffer.from(bytes).toString(),
    ]),
  );

let site;
before(async () => {
  site = await startSite();
});
after(() => site.close());

test("a script prints, and its exit code is 0", async () => {
  assert.deepEqual(
    await run("const n: number = 41; console.log(n + 1, 'ü');"),
    {
      exitCode: 0,
      stdout: "42 ü\n",
      stderr: "",
      truncated: false,
      aborted: false,
      value: undefined,
      files: {},
      deleted: [],
    },
  );
});

test("Intl has every locale", async () => {
  const { stdout, stderr } = await run(
    "console.log(new Intl.NumberFormat('de-DE').format(1234567.5));",
  );
  assert.equal(stdout, "1.234.567,5\n", stderr);
});

test("a thrown error and a syntax error are results that name the script", async () => {
  const thrown = await run("console.log('before');\nthrow new Error('no');", {
    path: "jobs/report.ts",
  });
  assert.equal(thrown.exitCode, 1);
  assert.equal(thrown.stdout, "before\n");
  assert.match(thrown.stderr, /Error: no\n.*\/jobs\/report\.ts:2:/);
  const wrong = await run("let x = ;");
  assert.equal(wrong.exitCode, 1);
  assert.match(wrong.stderr, /SyntaxError/);
});

test("runFile runs one of the files, which imports the others", async () => {
  const { stdout, stderr } = await runFile("src/main.ts", {
    cwd: "/work",
    files: {
      "src/main.ts":
        "import { total } from './lib/sum'; import { rows } from '../data.json'; console.log(total(rows));",
      "src/lib/sum.ts":
        "export const total = (rows: number[]) => rows.reduce((a, b) => a + b, 0);",
      "/work/data.json": '{ "rows": [1, 2, 3] }',
    },
  });
  assert.equal(stdout, "6\n", stderr);
});

test("the result has what the script wrote and removed", async () => {
  const binary = Uint8Array.from({ length: 256 }, (_, i) => i);
  const { files, deleted, stdout, stderr } = await run(
    `import fs from "fs";
     fs.mkdirSync("deep/er", { recursive: true }); fs.mkdirSync("bare");
     fs.writeFileSync("deep/er/größe 1.txt", fs.readFileSync("/dev/stdin", "utf8"));
     fs.writeFileSync("copy.bin", fs.readFileSync("in.bin"));
     fs.writeFileSync("same.txt", "same");
     fs.rmSync("gone.txt"); fs.rmSync("dir", { recursive: true });
     console.log(fs.readdirSync(".").join(" "));`,
    {
      cwd: "/work",
      stdin: "gepiped",
      files: {
        "in.bin": binary,
        "same.txt": "same",
        "gone.txt": "1",
        "dir/a": "1",
        "empty/": "",
      },
    },
  );
  assert.equal(stderr, "");
  assert.match(stdout, /empty/);
  assert.deepEqual(files["/work/copy.bin"], binary);
  delete files["/work/copy.bin"];
  assert.deepEqual(text(files), {
    "/work/bare/": "",
    "/work/deep/": "",
    "/work/deep/er/": "",
    "/work/deep/er/größe 1.txt": "gepiped",
  });
  assert.deepEqual(deleted.sort(), [
    "/work/dir",
    "/work/dir/a",
    "/work/gone.txt",
  ]);
});

test("a result is the files of the next run", async () => {
  const first = await run(
    "import fs from 'fs'; fs.mkdirSync('/out/empty', { recursive: true }); fs.writeFileSync('/out/a', '1');",
  );
  const second = await run(
    "import fs from 'fs'; console.log(fs.readdirSync('/out').sort().join());",
    { files: first.files },
  );
  assert.equal(second.stdout, "a,empty\n", second.stderr);
});

test("thousands of files go in and come back", async () => {
  const files = Object.fromEntries(
    Array.from({ length: 3000 }, (_, i) => [`in/${i % 50}/${i}.txt`, `${i}`]),
  );
  const result = await run(
    `import fs from "fs";
     for (const i of Array(3000).keys()) fs.writeFileSync(\`out-\${i}\`, fs.readFileSync(\`in/\${i % 50}/\${i}.txt\`));`,
    { files, timeoutMs: 30_000 },
  );
  assert.equal(result.exitCode, 0, result.stderr);
  assert.equal(Object.keys(result.files).length, 3000);
  assert.equal(Buffer.from(result.files["/out-2999"]).toString(), "2999");
});

test("a failed run keeps its files", async () => {
  const { exitCode, files } = await run(
    "import fs from 'fs'; fs.writeFileSync('kept', '1'); throw new Error('late');",
  );
  assert.equal(exitCode, 1);
  assert.deepEqual(text(files), { "/kept": "1" });
});

test("the time limit stops a script, which keeps its files", async () => {
  const started = performance.now();
  const result = await run(
    `import fs from 'fs'; fs.writeFileSync('kept', '1'); console.log('here'); ${ENDLESS}`,
    { timeoutMs: 200 },
  );
  assert.ok(performance.now() - started < 2000);
  assert.equal(result.exitCode, 1);
  assert.equal(result.stdout, "here\n");
  assert.match(result.stderr, /timed out after 200ms/);
  assert.equal(result.aborted, false);
  assert.deepEqual(text(result.files), { "/kept": "1" });
});

/** Runs `code` after it wrote a file and asked the site for `path`, and aborts it `afterMs` later. */
async function abortOnceAsked(path, code, afterMs) {
  const controller = new AbortController();
  const asked = site.asked(path);
  const running = run(
    `import fs from 'fs'; fs.writeFileSync('kept', '1'); await fetch("${site.url}${path}"); ${code}`,
    {
      allowNet: [site.host],
      signal: controller.signal,
      timeoutMs: 30_000,
    },
  );
  await Promise.race([asked, running]);
  await new Promise((resolve) => setTimeout(resolve, afterMs));
  const stopped = performance.now();
  controller.abort();
  const result = await running;
  // the engine ended the run, not the host at the end of its 2 s of grace (a timer can fire a little early)
  assert.ok(performance.now() - stopped < 1900);
  assert.equal(result.aborted, true, result.stderr);
  assert.equal(result.stderr, "");
  assert.deepEqual(text(result.files), { "/kept": "1" });
}

for (const [what, code] of [
  ["computes", ENDLESS],
  ["sleeps", `${SLEEP}60_000).value;`],
]) {
  test(`a signal stops a script that ${what}, which keeps its files`, () =>
    abortOnceAsked(`/${what}`, code, 100));
}

test("a signal stops a script that waits for the network", () =>
  abortOnceAsked("/slow", "", 0));

test("a signal stops a script that is starting", async () => {
  await run("0;"); // the module is loaded, and a worker is there
  for (const afterMs of [0, 2, 5, 10]) {
    const controller = new AbortController();
    const running = run(
      `import fs from 'fs'; fs.writeFileSync('kept', '1'); ${ENDLESS}`,
      { signal: controller.signal, timeoutMs: 30_000 },
    );
    await new Promise((resolve) => setTimeout(resolve, afterMs));
    const stopped = performance.now();
    controller.abort();
    const { aborted, stderr, files } = await running;
    // as above: the host's end would lose the file, too
    assert.ok(performance.now() - stopped < 1900, `after ${afterMs} ms`);
    assert.equal(aborted, true);
    assert.equal(stderr, "");
    // the abort can come before the script wrote it
    if ("/kept" in files) assert.deepEqual(text(files), { "/kept": "1" });
    else assert.deepEqual(files, {});
  }
});

test("a signal stops a run that waits for its turn", async () => {
  const all = new AbortController();
  const last = new AbortController();
  const options = { signal: all.signal, timeoutMs: 30_000 };
  const others = Array.from(
    { length: Math.max(2, availableParallelism()) },
    () => run(ENDLESS, options),
  );
  const waiting = run(ENDLESS, { ...options, signal: last.signal });
  setTimeout(() => last.abort(), 200);
  assert.equal((await waiting).aborted, true);
  all.abort();
  assert.ok((await Promise.all(others)).every(({ aborted }) => aborted));
  assert.equal((await run("console.log(1);")).stdout, "1\n");
});

test("a run whose signal has aborted does not start", async () => {
  const result = await run("console.log(1);", { signal: AbortSignal.abort() });
  assert.equal(result.aborted, true);
  assert.equal(result.stdout, "");
});

test("the memory limit ends a script", async () => {
  const result = await run(
    "const all = []; for (const i of Array(1e8).keys()) all.push({ i });",
  );
  assert.equal(result.exitCode, 1);
  assert.match(result.stderr, /memory limit/);
});

test("a recursion without end is a RangeError", async () => {
  const { stdout, stderr } = await run(
    "const f = (n) => [n].map((x) => f(x + 1)); try { f(0); } catch (e) { console.log(e.name); }",
  );
  assert.equal(stdout, "RangeError\n", stderr);
});

test("maxOutput, maxFiles and maxFileBytes bound what a script leaves", async () => {
  const loud = await run(
    "for (const _ of Array(1000).keys()) console.log('x'.repeat(99));",
    { maxOutput: 1000 },
  );
  assert.equal(loud.exitCode, 0);
  assert.equal(loud.truncated, true);
  assert.equal(loud.stdout.length, 1000);
  const write =
    "import fs from 'fs'; for (const i of Array(100).keys()) fs.writeFileSync('f' + i, 'x'.repeat(1000));";
  assert.notEqual((await run(write, { maxFiles: 20 })).exitCode, 0);
  assert.notEqual((await run(write, { maxFileBytes: 50_000 })).exitCode, 0);
  assert.equal((await run(write)).exitCode, 0);
});

test("a script has no network unless its host lists the address", async () => {
  const ask = `const r = await fetch("${site.url}/a"); console.log(r.status, await r.text());`;
  const refused = await run(ask);
  assert.equal(refused.exitCode, 1);
  assert.match(refused.stderr, /PermissionDenied: net/);
  const allowed = await run(ask, { allowNet: [site.host] });
  assert.equal(allowed.stdout, "200 site answers /a\n", allowed.stderr);
  const other = await run(ask, { allowNet: ["example.com"] });
  assert.match(other.stderr, /PermissionDenied: net/);
});

test("a fetch is answered while the script waits in short steps", async () => {
  const inSteps = await run(
    `let status = "none";
     ${SLEEP}1).value;
     fetch("${site.url}/a").then((r) => { status = r.status; });
     for (const _ of Array(200).keys()) { if (status !== "none") break; ${SLEEP}10).value; }
     console.log(status);`,
    { allowNet: [site.host] },
  );
  assert.equal(inSteps.stdout, "200\n", inSteps.stderr);
});

test("a script cannot grant itself anything", async () => {
  const { stderr, exitCode } = await run(`await fetch("${site.url}/");`, {
    files: {
      "goccia.json": JSON.stringify({
        permissions: { "allow-net": true },
        "allow-net": [site.host],
      }),
    },
  });
  assert.equal(exitCode, 1);
  assert.match(stderr, /PermissionDenied: net/);
});

test("compat switches old forms on", async () => {
  const old = "var n = 0; while (n < 3) n++; console.log(n);";
  assert.notEqual((await run(old)).stdout, "3\n");
  const { stdout, stderr } = await run(old, { compat: ["var", "while-loops"] });
  assert.equal(stdout, "3\n", stderr);
});

test("virtualTimers gives a script timers that take no real time", async () => {
  const wait = `const start = Date.now();
    await new Promise((resolve) => setTimeout(resolve, 3 * 86_400_000));
    console.log(Math.floor((Date.now() - start) / 86_400_000), "days");`;
  assert.equal((await run(wait, { virtualTimers: true })).stdout, "3 days\n");
  assert.match((await run(wait)).stderr, /setTimeout is not defined/);
});

test("a wrong option is a TypeError that names it", async () => {
  await assert.rejects(run("1", { compat: ["vars"] }), /compat: "vars"/);
  await assert.rejects(run("1", { allowNet: ["https://x"] }), /allowNet/);
  await assert.rejects(run("1", { timeoutMs: 0 }), /timeoutMs/);
  await assert.rejects(run("1", { virtualTimers: "false" }), /virtualTimers/);
  await assert.rejects(
    run("1", { files: { a: "1", "a/b": "2" } }),
    /files: "\/a" is both a file and a directory/,
  );
});

test("runs share nothing", async () => {
  const leave =
    "import fs from 'fs'; fs.writeFileSync('/left', '1'); globalThis.left = 1; Array.prototype.left = 1;";
  const look =
    "import fs from 'fs'; console.log(fs.existsSync('/left'), globalThis.left, [].left);";
  for (const _ of Array(3).keys()) {
    await run(leave);
    assert.equal((await run(look)).stdout, "false undefined undefined\n");
  }
});

test("runs go at the same time", async () => {
  const results = await Promise.all(
    Array.from({ length: 12 }, (_, i) =>
      run(
        `import fs from "fs"; fs.writeFileSync("n", "${i}");
         ${SLEEP}100).value;
         console.log(fs.readFileSync("n", "utf8"));`,
      ),
    ),
  );
  assert.deepEqual(
    results.map(({ stdout }) => stdout),
    results.map((_, i) => `${i}\n`),
  );
});

test("many runs leave no memory behind", async () => {
  const use =
    "const a = Array.from({ length: 50_000 }, (_, i) => ({ i })); console.log(a.length);";
  const some = async (count) => {
    for (const _ of Array(count).keys())
      assert.equal((await run(use)).stdout, "50000\n");
    return process.memoryUsage().rss;
  };
  const early = await some(60);
  const late = await some(240);
  const grown = (late - early) / 2 ** 20;
  // What is not collected yet comes and goes by up to 300 MB. Runs that stayed
  // would take thousands.
  assert.ok(grown < 600, `grew by ${grown.toFixed()} MB in 240 runs`);
});

test("the guidance is text for a system prompt", () => {
  assert.match(guidance, /goccia/i);
});
