/** `gocciascript` in the browsers `BROWSERS` names, from the servers a Vite and
 *  a Next.js project have. scripts/test.ts built both. */

import assert from "node:assert/strict";
import { spawn } from "node:child_process";
import { once } from "node:events";
import { cpSync } from "node:fs";
import { createServer as createHttpServer } from "node:http";
import { createServer } from "node:net";
import path from "node:path";
import { after, before, test } from "node:test";
import playwright from "playwright";
import { startSite } from "../site.mjs";

const root = import.meta.dirname;
const browsers = process.env.BROWSERS.split(" ");
const bin = (name) => path.join(root, "node_modules", ...name.split("/"));

async function freePort() {
  const server = createServer().listen(0);
  await once(server, "listening");
  const { port } = server.address();
  server.close();
  await once(server, "close");
  return port;
}

const servers = [];
async function serve(file, args, env = {}) {
  const port = await freePort();
  const child = spawn(
    process.execPath,
    [file, ...args.map((arg) => (arg === "PORT" ? `${port}` : arg))],
    {
      cwd: root,
      env: { ...process.env, ...env, PORT: `${port}` },
      stdio: "inherit",
    },
  );
  servers.push(child);
  const url = `http://localhost:${port}/`;
  for (let tries = 0; ; tries++) {
    try {
      assert.ok((await fetch(url)).ok);
      return url;
    } catch (error) {
      if (tries === 100 || child.exitCode !== null) throw error;
      await new Promise((resolve) => setTimeout(resolve, 200));
    }
  }
}

const vite = bin("vite/bin/vite.js");
const pages = {
  "Vite's dev server": () => serve(vite, ["--port", "PORT"]),
  "Vite's build": () => serve(vite, ["preview", "--port", "PORT"]),
  "Next.js": () => serve(".next/standalone/server.js", []),
};

let site;
before(async () => {
  site = await startSite();
  // where Next.js documents that a standalone server finds them
  cpSync(
    path.join(root, ".next/static"),
    path.join(root, ".next/standalone/.next/static"),
    {
      recursive: true,
    },
  );
  for (const name of Object.keys(pages)) pages[name] = await pages[name]();
});
after(async () => {
  for (const child of servers) child.kill();
  await site.close();
});

/** What the page does: a function of its own in the browser. */
async function inPage(siteUrl) {
  const { goccia } = globalThis;
  const endless = "for (const _ of Array(4e9).keys()) {}";
  const keep = 'import fs from "fs"; fs.writeFileSync("kept", "1");';
  const kept = ({ files }) => new TextDecoder().decode(files["/kept"]);
  const ask = `console.log(await (await fetch("${siteUrl}/a")).text());`;
  const format =
    "console.log(new Intl.NumberFormat('de-DE').format(1234.5), 'ü');";
  const intl = await goccia(format);
  const both = await Promise.all(
    [1, 2].map((n) => goccia(`console.log(${n});`)),
  );
  const failed = await goccia(`${keep} throw new Error("no");`);
  const late = await goccia(keep + endless, { timeoutMs: 200 });
  const started = performance.now();
  const aborted = await goccia(keep + endless, {
    signal: AbortSignal.timeout(100),
    timeoutMs: 30_000,
  });
  const abortMs = performance.now() - started;
  const refused = await goccia(ask);
  const allowed = await goccia(ask, { allowNet: [new URL(siteUrl).host] });
  const value = (await goccia("6 * 7")).value;
  return {
    isolated: globalThis.crossOriginIsolated,
    intl: intl.stdout + intl.stderr,
    both: both.map(({ stdout }) => stdout),
    failed: {
      exitCode: failed.exitCode,
      stderr: failed.stderr,
      kept: kept(failed),
    },
    late: { stderr: late.stderr, kept: kept(late) },
    aborted: { aborted: aborted.aborted, ms: abortMs, kept: kept(aborted) },
    refused: refused.stderr,
    allowed: allowed.stdout + allowed.stderr,
    value,
  };
}

/** What scripts with functions of the page's do there, or why they cannot. */
async function functionsInPage(siteUrl) {
  const { goccia } = globalThis;
  const said = [];
  const sleep = (ms) => new Promise((resolve) => setTimeout(resolve, ms));
  const functions = {
    say: (text) => {
      said.push(`The script says: ${text}`);
    },
    same: (...values) => values,
    later: async (ms) => {
      await sleep(ms);
      return document.title;
    },
    fail() {
      throw new RangeError("too far");
    },
    never: () => new Promise(() => {}),
    count: (n) => n + 1,
  };
  const failed = (error) => `${error.name}: ${error.message}`;
  const first = await goccia('say("good morning")', { functions }).catch(
    failed,
  );
  if (typeof first === "string") return { unavailable: first };
  const all = await goccia(
    `import { list } from "app:files";
     const caught = (() => { try { fail(); } catch (e) { return String(e); } })();
     const deep = (n) => (n === 0 ? count(0) : deep(n - 1) + 1);
     const nested = (n) => (n === 0 ? [] : [nested(n - 1)]);
     const depth = (v) => (v.length === 0 ? 0 : depth(v[0]) + 1);
     const text = await (await fetch("${siteUrl}/a")).text();
     let calls = 0;
     for (const _ of Array(2000).keys()) calls = count(calls);
     [list(), caught, deep(1500), depth(same(nested(900))[0]), text, calls,
       await Promise.all([later(100), later(1)]), same(1n, new Uint8Array([1]), undefined)]`,
    {
      functions,
      modules: { "app:files": { list: () => ["a"] } },
      allowNet: [new URL(siteUrl).host],
    },
  );
  const keep = 'import fs from "fs"; fs.writeFileSync("kept", "1");';
  const kept = ({ files }) => new TextDecoder().decode(files["/kept"]);
  const started = performance.now();
  const late = await goccia(`${keep} await never();`, {
    functions,
    timeoutMs: 200,
  });
  const lateMs = performance.now() - started;
  const endless = await goccia(
    `${keep} say(1); for (const _ of Array(4e9).keys()) {}`,
    { functions, timeoutMs: 200 },
  );
  const aborted = await goccia(`${keep} await never();`, {
    functions,
    signal: AbortSignal.timeout(300),
    timeoutMs: 30_000,
  });
  const abortMs = performance.now() - started;
  const recursion = await goccia(
    "const f = (n) => f(n + 1) + 1; let name; try { f(0); } catch (e) { name = e.name; } name",
    { functions },
  );
  // each copy is made while the one around it is
  const copies = await goccia(
    `const wrap = (v, n) => { for (const _ of Array(n).keys()) v = [v]; return v; };
     const again = (n) => same(wrap({ get a() { return again(n); } }, n));
     const names = [100, 300].map((n) => { try { again(n); } catch (e) { return e.name; } });
     names.join()`,
    { functions },
  );
  const taken = await goccia("1", { functions: { console() {} } }).catch(
    failed,
  );
  const both = await Promise.all(
    [1, 2].map((n) =>
      goccia("await me()", {
        functions: {
          me: async () => {
            await sleep(20 / n);
            return n;
          },
        },
      }),
    ),
  );
  // more than there are workers, each with a run of its own function's
  const again = async (source) => (await goccia(source)).value;
  const nestedRuns = await Promise.all(
    Array.from({ length: navigator.hardwareConcurrency + 1 }, () =>
      goccia('await again("6 * 7")', {
        functions: { again },
        timeoutMs: 60_000,
      }),
    ),
  );
  const { Suspending } = WebAssembly;
  delete WebAssembly.Suspending;
  const old = [
    await goccia("1", { functions }).catch(failed),
    (await goccia("6 * 7")).value,
  ];
  WebAssembly.Suspending = Suspending;
  return {
    said,
    nestedRuns: nestedRuns.map(({ value }) => value),
    old,
    all: String(
      JSON.stringify(all.value, (_, v) =>
        typeof v === "bigint" ? `${v}n` : v,
      ),
    ),
    stderr: all.stderr,
    late: { stderr: late.stderr, kept: kept(late), ms: lateMs },
    endless: { stderr: endless.stderr, kept: kept(endless) },
    aborted: { aborted: aborted.aborted, ms: abortMs, kept: kept(aborted) },
    recursion: recursion.value ?? recursion.stderr,
    copies: copies.value ?? copies.stderr,
    taken,
    both: both.map(({ value }) => value),
  };
}

for (const browserName of browsers) {
  for (const pageName of Object.keys(pages)) {
    test(`${browserName}, a page from ${pageName}`, async () => {
      const browser = await playwright[browserName].launch();
      try {
        const page = await browser.newPage();
        page.on("pageerror", (error) => console.error(error));
        await page.goto(pages[pageName]);
        await page.waitForFunction(() => globalThis.goccia);
        const seen = await page.evaluate(inPage, site.url);
        assert.equal(seen.isolated, pageName === "Vite's build");
        assert.equal(seen.intl, "1.234,5 ü\n");
        assert.deepEqual(seen.both, ["1\n", "2\n"]);
        assert.equal(seen.failed.exitCode, 1);
        assert.match(seen.failed.stderr, /Error: no/);
        assert.equal(seen.failed.kept, "1");
        assert.match(seen.late.stderr, /timed out after 200ms/);
        assert.equal(seen.late.kept, "1");
        assert.equal(seen.aborted.aborted, true);
        assert.ok(seen.aborted.ms < 2000);
        // Only an isolated page can tell a running worker to stop; another
        // ends it, and its files with it.
        assert.equal(seen.aborted.kept, seen.isolated ? "1" : "");
        assert.match(seen.refused, /PermissionDenied: net/);
        assert.equal(seen.allowed, "site answers /a\n");
        assert.equal(seen.value, 42);

        const called = await page.evaluate(functionsInPage, site.url);
        const title = await page.title();
        assert.equal(called.unavailable, undefined);
        assert.equal(called.stderr, "");
        assert.deepEqual(called.said.slice(0, 1), [
          "The script says: good morning",
        ]);
        assert.deepEqual(JSON.parse(called.all), [
          ["a"],
          "RangeError: too far",
          1501,
          900,
          "site answers /a",
          2000,
          [title, title],
          ["1n", { 0: 1 }, null],
        ]);
        assert.match(called.late.stderr, /timed out after 200ms/);
        assert.equal(called.late.kept, "1");
        assert.ok(called.late.ms < 2000);
        assert.match(called.endless.stderr, /timed out after 200ms/);
        assert.equal(called.endless.kept, "1");
        assert.equal(called.aborted.aborted, true);
        assert.ok(called.aborted.ms < 4000);
        assert.equal(called.aborted.kept, seen.isolated ? "1" : "");
        assert.equal(called.recursion, "RangeError");
        assert.equal(called.copies, "RangeError,RangeError");
        assert.match(called.taken, /^TypeError: .* has a global "console"/);
        assert.deepEqual(called.both, [1, 2]);
        assert.deepEqual(new Set(called.nestedRuns), new Set([42]));
        assert.match(called.old[0], /^Error: gocciascript needs Chrome/);
        assert.equal(called.old[1], 42);
      } finally {
        await browser.close();
      }
    });
  }
}

/** The page from Vite's build, whose module arrives as `send` says the first
 *  time and as a whole after that. */
async function breaking(send) {
  let requests = 0;
  const server = createHttpServer(async (request, response) => {
    const answer = await fetch(new URL(request.url, pages["Vite's build"]));
    const body = Buffer.from(await answer.arrayBuffer());
    response.writeHead(answer.status, {
      "content-type": answer.headers.get("content-type"),
      "content-length": body.length,
    });
    if (request.url.endsWith(".wasm") && requests++ === 0)
      await send(response, body);
    else response.end(body);
  }).listen(0);
  await once(server, "listening");
  return {
    url: `http://localhost:${server.address().port}/`,
    close() {
      server.closeAllConnections();
      server.close();
    },
  };
}

const downloads = [
  {
    name: "a module that stops arriving",
    send: (response, body) => response.write(body.subarray(0, 1e6)),
    first: "the download stopped, with nothing received for 20 s",
  },
  {
    name: "a module whose download breaks",
    send: (response, body) =>
      response.write(body.subarray(0, 1e6), () => response.destroy()),
    first: "the download failed",
  },
  {
    name: "a module that needs longer than that, and keeps arriving",
    async send(response, body) {
      const pieces = 8;
      const size = Math.ceil(body.length / pieces);
      for (const piece of Array(pieces).keys()) {
        response.write(body.subarray(piece * size, (piece + 1) * size));
        await new Promise((resolve) => setTimeout(resolve, 3000));
      }
      response.end();
    },
    first: "1\n",
  },
];
/** What two runs in one page give, the second after a whole download. */
async function runTwice(browserName, { send, first }) {
  const browser = await playwright[browserName].launch();
  const server = await breaking(send);
  try {
    const page = await browser.newPage();
    await page.goto(server.url);
    await page.waitForFunction(() => globalThis.goccia);
    const run = () =>
      page.evaluate(() =>
        globalThis.goccia("console.log(1);").then(
          ({ stdout }) => stdout,
          (error) => error.message,
        ),
      );
    assert.equal(await run(), first);
    assert.equal(await run(), "1\n");
  } finally {
    await browser.close();
    server.close();
  }
}
// each takes about 20 s
test("downloads that go wrong", { concurrency: true }, (t) =>
  Promise.all(
    browsers.flatMap((browserName) =>
      downloads.map((download) =>
        t.test(`${browserName}, ${download.name}`, () =>
          runTwice(browserName, download),
        ),
      ),
    ),
  ),
);

test("a Next.js server", async () => {
  const response = await fetch(new URL("/api/run", pages["Next.js"]));
  assert.deepEqual(await response.json(), ["1.234,5\n", "2\n"]);
});
