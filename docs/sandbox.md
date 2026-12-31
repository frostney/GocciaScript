# Running Code You Don't Trust

<!-- search: untrusted code, safe, isolate, agent, generated code -->
*For developers who run scripts that a model or a customer wrote, in the sandbox mode of `GocciaRunner`.*

## Executive Summary

- **Copies** — The script sees copies of the files you name, in a filesystem in memory; you read its changes as a diff
- **Limits** — No network until you open it; a time limit when you set one; memory has a limit from the start
- **From a program** — Start one `GocciaRunner` per script; the exit code says whether it succeeded, standard error says why not
- **One call** — A model sends one script instead of one command after another, so it reads and writes less
- **Not a wall** — The sandbox has had no outside audit; put a container or a virtual machine around code from strangers

## Run a script on copies of your files

This script finds the transactions that are more than twice the average. Save it as `task.ts`:

```ts
import fs from "fs";
import { batch } from "./batch.json";

const sum = batch.reduce((s: number, t) => s + t.amount, 0);
const limit = (2 * sum) / batch.length;
const odd = batch.filter((t) => t.amount > limit);

const report = odd.map((t) => t.id).join("\n");
fs.writeFileSync("/report.txt", report);
console.log(`${batch.length} checked, ${odd.length} unusual`);
```

And its input as `batch.json`:

```json
{
  "batch": [
    { "id": "t-101", "amount": 120 },
    { "id": "t-102", "amount": 95 },
    { "id": "t-103", "amount": 910 },
    { "id": "t-104", "amount": 140 }
  ]
}
```

`--copy` names a file or a directory to copy in. A file lands at `/` with its own name, beside the script. `--diff=unified` prints what the script created, changed or deleted:

```sh
GocciaRunner task.ts --copy batch.json --diff=unified
```

```text
4 checked, 1 unusual
--- /report.txt
+++ /report.txt
@@ sandbox file changed @@
+t-103
```

`report.txt` is in the diff and not on your disk. To keep what a script writes, copy the file or the directory in with `--copy-rw`: after a run that succeeded, its changed files are written back. [Copy inputs](permissions.md#copy-inputs) and [Write-back](permissions.md#write-back) have the rules.

`--copy` and `--copy-rw` turn sandbox mode on. With nothing to copy in, pass `--sandbox`: without any of the three, `GocciaRunner` runs the script on your own file system, which is not a sandbox.

## What a script can reach

| | In sandbox mode, with no other option | Your option |
|---|---|---|
| Files | The script itself | `--copy`, `--copy-rw` |
| All files of the sandbox, copies included | In memory: 16 MiB, 4,096 files and directories | `--max-fs-bytes`, `--max-fs-nodes` |
| Network | Nothing | `--allow-net=<host>`; `--allow-net` alone opens every public host |
| Time | No limit | `--timeout=2s` |
| Memory for its data | Half of the memory available, at most 8 GB (700 MB for a 32-bit build) | `--max-memory=64MiB` |
| Programs, native libraries | Nothing | None; the sandbox cannot start or load any |

Set a time limit for every script you did not write. `--timeout`, `--max-instructions` and `--max-memory` hold for the script and the scripts it starts, with `runScript` or the shell's `goccia`, together. [Limits and units](permissions.md#limits-and-units) has the other limits, and [Sandbox mode](permissions.md#sandbox-mode) all of the rules.

## Call it from your program

<!-- search: use from another language such as C++, C#, Go, Rust, Java or PHP; subprocess, child process -->
`GocciaRunner` exits with `0` when the script finished and with `1` when the script failed or reached a limit, when its changes could not be written back, or when a limit has a value it cannot read. `2` means that nothing ran, for example because a configuration file was not trusted, and `70` that the engine found a fault in itself, so that no output of the run counts. The reason is on standard error, and [Exit codes](contributing/cli-conventions.md#exit-codes) has the full list. When scripts can run at the same time, give each a directory of its own for `task.ts`.

From Node.js, with the script's text in `script`:

```js
import { execFile } from "node:child_process";
import { writeFile } from "node:fs/promises";
import { promisify } from "node:util";

await writeFile("task.ts", script);
const { stdout } = await promisify(execFile)("GocciaRunner", [
  "task.ts",
  "--copy=batch.json",
  "--timeout=2s",
  "--max-memory=64MiB",
  "--diff=unified",
]);
console.log(stdout);
```

From Python:

```python
import pathlib, subprocess

pathlib.Path("task.ts").write_text(script)
run = subprocess.run(
    ["GocciaRunner", "task.ts",
     "--copy=batch.json",
     "--timeout=2s",
     "--max-memory=64MiB",
     "--diff=unified"],
    capture_output=True, text=True, check=True)
print(run.stdout)
```

Any other language does the same: write the script to a file, start the program, then read its output and its exit code.

`GocciaRunner` is a reference host: an example of what a program that embeds the engine can build on its permissions and its filesystem in memory. A program written in Free Pascal runs the sandbox inside its own process, without `GocciaRunner`: see [Running Programs over Files in Memory](sandbox-host.md). A C program does it with `goccia_config_set_memory_files` of the [shared library](build-system.md#shared-library).

## Keep the options in a file

A `goccia.json` beside the script holds the same options. This one copies `tools` in, copies `out` in to be written back, and sets both limits:

```json
{
  "sandbox": {
    "copy": ["tools"],
    "copy-rw": ["out"]
  },
  "timeout": "2s",
  "max-memory": "64MiB"
}
```

A file that came with somebody's project must not open your disk to a script, so `GocciaRunner` runs nothing until you accept what the file asks for: `-P` accepts it for one run, and `--trust goccia.json` from then on. See [Config trust](permissions.md#config-trust).

## Run commands and a second script

Inside the sandbox, `"fs"` has a part of the file methods of Node.js, and `"goccia"` has a shell, `$`, and `runScript`, which runs another script. With `sandbox: true`, that one gets a filesystem of its own with only the files you list. Beside the `goccia.json` above, make an empty directory `out`, and save these two files as `main.js` and `tools/audit.js`. `main.js` writes a summary, and `tools/audit.js` reads it without being able to change it:

```js
import fs from "fs";
import { $, runScript } from "goccia";

fs.writeFileSync("/out/summary.txt", "4 checked, 1 unusual\n");
console.log(await $`wc -l /out/summary.txt`.text());

const audit = runScript("/tools/audit.js", {
  sandbox: true,
  copy: ["/tools/audit.js", "/out"],
});
console.log(audit.ok, audit.stdout);
```

```js
import fs from "fs";

const summary = fs.readFileSync("/out/summary.txt", "utf8");
console.log(summary.includes("unusual") ? "a person should look" : "approved");
```

```sh
GocciaRunner -P main.js
```

```text
1 /out/summary.txt

true a person should look
```

The last lines of the output, on standard error, name each file that was written back. [Sandbox Modules](built-ins.md#sandbox-modules) lists every method and command.

## One script instead of five commands

A model that has only a shell works in steps: it runs a command, reads the result and decides on the next one. Every step sends the whole conversation to the model again. A model that writes one script gets one result.

The task here is "Summarize the latest transaction batch and find outliers." With Bash and jq, it takes five calls:

```sh
ls /tmp/agent/transactions/
```

```text
transactions.current.json
```

```sh
cat /tmp/agent/transactions/transactions.current.json
```

```text
[{"id":1,"amount":42.5},{"id":2,"amount":-12},{"id":3,"amount":98.34},{"id":4,"amount":-7.5},{"id":5,"amount":312},{"id":6,"amount":18.4},{"id":7,"amount":-298.4},{"id":8,"amount":54.2}]
```

```sh
jq '[.[].amount] | add' /tmp/agent/transactions/transactions.current.json
```

```text
207.54000000000002
```

```sh
jq '[.[].amount] | add / length' /tmp/agent/transactions/transactions.current.json
```

```text
25.942500000000003
```

```sh
jq -c '[.[] | select((.amount | abs) > 280)]' /tmp/agent/transactions/transactions.current.json
```

```text
[{"id":5,"amount":312},{"id":7,"amount":-298.4}]
```

With GocciaScript, it takes one. The host copies the batch in as `/transactions.json`:

```ts
import transactions from "/transactions.json";

const total = transactions.reduce((s, t) => s + t.amount, 0);
const avg = total / transactions.length;
const stdev = Math.sqrt(
  transactions.reduce((s, t) => s + (t.amount - avg) ** 2, 0) / transactions.length,
);
const outliers = transactions.filter((t) => Math.abs(t.amount - avg) > 1.5 * stdev);
console.log(JSON.stringify({ total, avg, outliers }));
```

```text
{"total":207.54000000000002,"avg":25.942500000000003,"outliers":[{"id":5,"amount":312},{"id":7,"amount":-298.4}]}
```

| | Bash and jq | GocciaScript |
|---|---:|---:|
| Tool calls | 5 | 1 |
| Tokens the model reads | 1,434 | 193 |
| Tokens the model writes | 243 | 161 |

The counts are for the requests that lead to these tool calls, as JSON, with the tokenizer of `gpt-5`. We wrote the calls by hand; they are not a recording of a model. We count each call with Bash as waiting for the one before it. The last request, in which the model answers the user, is counted for neither.

## What to add yourself

- **A wall around the process.** Nobody outside the project has audited the sandbox yet. Run code from strangers in a container, in a virtual machine or as a user with few rights. [Vision](../VISION.md#reference-host-a-sandbox-for-ai-agents) says what the sandbox promises.
- **A limit on the whole process.** `--max-memory` counts the script's data and what it prints, not all that the process uses. For a hard limit, set one in the operating system or the container too.
- **No code from strings.** The sandbox counts on `--unsafe-function-constructor` and `--unsafe-shadowrealm` being off, as they are without an option. Leave them off for code you do not trust.
- **A fixed version.** GocciaScript is pre-1.0, and options can change between releases. Install a version you tested, and read the [changelog](../CHANGELOG.md) before you upgrade.

## Related documents

- [Permissions](permissions.md) — every rule of the sandbox, its options and its configuration
- [Embedding the Engine](embedding.md) — the engine inside your own program
- [WebAssembly](webassembly.md) — `GocciaRunner` as a module, in a browser or a WASI host
- [Vision](../VISION.md) — what GocciaScript is for
