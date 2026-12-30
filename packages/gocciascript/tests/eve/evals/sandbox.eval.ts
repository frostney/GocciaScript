import { defineEval } from "eve/evals";
import { includes, satisfies } from "eve/evals/expect";

type Output = { exitCode?: number; stdout?: string; stderr?: string } | string;
const bash = (command: string) => ["bash", { command }];
const ENDLESS = "for (const _ of Array(4e9).keys()) {}";
const FS = 'import fs from "fs";';

export default defineEval({
  description:
    "The sandbox runs scripts, keeps their files and holds its limits",
  async test(t) {
    const site = process.env.SITE_HOST;
    const turn = await t.send(
      JSON.stringify([
        [
          "write_file",
          {
            filePath: "/workspace/outliers.ts",
            content: `import { batch } from "./batch.json";
const mean = batch.reduce((sum: number, row) => sum + row.amount, 0) / batch.length;
console.log(batch.filter((row) => row.amount > mean * 2).map((row) => row.id).join());`,
          },
        ],
        [
          "write_file",
          {
            filePath: "/workspace/batch.json",
            content:
              '{ "batch": [{ "id": "t-1", "amount": 4 }, { "id": "t-2", "amount": 91 }, { "id": "t-3", "amount": 5 }] }',
          },
        ],
        bash("goccia outliers.ts | tee found.txt"),
        bash("cat seed.txt; ls /home/agent/.agents/skills"),
        bash(
          `goccia -e '${FS} fs.writeFileSync("failed.txt", "1"); throw new Error("no");'; cat failed.txt`,
        ),
        bash(
          `goccia -e '${FS} fs.writeFileSync("late.txt", "2"); ${ENDLESS}'; cat late.txt`,
        ),
        bash(
          "goccia -e 'const a = []; for (const i of Array(1e8).keys()) a.push({ i });'",
        ),
        ["stopped", { command: `goccia -e '${ENDLESS}'`, ms: 100 }],
        [
          "piped",
          { command: "goccia", text: "console.log('ü');", kill: false },
        ],
        ["piped", { command: "goccia", text: "console.log('ü');", kill: true }],
        bash("goccia -e 'await fetch(\"https://example.com\");'"),
        bash(
          `goccia -e 'console.log(await (await fetch("http://${site}/script")).text());'`,
        ),
        bash(`curl -sS http://${site}/curl; curl -sS https://example.com`),
        bash(
          `goccia -e '${FS} fs.writeFileSync("big", "x".repeat(11 * 2 ** 20));'; goccia -e '${FS} console.log(fs.readFileSync("big", "utf8").length);'; rm big`,
        ),
        bash(
          `goccia -e 'import { list } from "app:orders"; console.log(await shout("good morning"), list());'`,
        ),
        ["glob", { pattern: "**/*.txt" }],
        ["grep", { pattern: "t-2", outputMode: "content" }],
      ]),
    );
    turn.expectOk();
    const outputs: Output[] = JSON.parse(turn.reply ?? "[]");
    const text = outputs.map((output) =>
      typeof output === "string" ? output : JSON.stringify(output),
    );
    const [
      ,
      ,
      found,
      seed,
      failed,
      late,
      full,
      stopped,
      piped,
      killed,
      refused,
      site1,
      curl,
      big,
      shouted,
      glob,
      grep,
    ] = text;
    t.check(found, includes("t-2"));
    t.check(seed, includes("seeded ü"));
    t.check(seed, includes("hello"));
    t.check(failed, includes(/Error: no/));
    t.check(failed, includes(/1/));
    t.check(late, includes("timed out after 1000ms"));
    t.check(late, includes(/^2/m));
    t.check(full, includes("memory limit"));
    t.check(
      JSON.parse(stopped),
      satisfies(
        (value) => value.stopped && value.ms > 90 && value.ms < 900,
        "the signal stops the script",
      ),
    );
    t.check(piped, includes('"stdout":"ü\\n"'));
    t.check(killed, includes('"exitCode":130,"stdout":""'));
    t.check(refused, includes("PermissionDenied: net"));
    t.check(site1, includes("site answers /script"));
    t.check(curl, includes("site answers /curl"));
    t.check(curl, includes("network rules refuse example.com"));
    t.check(big, includes(String(11 * 2 ** 20)));
    t.check(shouted, includes("GOOD MORNING [ 'order 7' ]"));
    t.check(glob, includes("/workspace/found.txt"));
    t.check(grep, includes("batch.json"));

    const next = await turn.session.send(
      JSON.stringify([bash("cat found.txt")]),
    );
    next.expectOk();
    t.check(next.reply, includes("t-2"));

    // Another session has a sandbox of its own.
    const other = await t.send(JSON.stringify([bash("ls")]));
    other.expectOk();
    t.check(
      JSON.parse(other.reply ?? "[]")[0],
      satisfies(
        (output) => !JSON.stringify(output).includes("found.txt"),
        "a new session starts without the other's files",
      ),
    );
    t.succeeded();
  },
});
