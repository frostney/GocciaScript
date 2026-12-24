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
