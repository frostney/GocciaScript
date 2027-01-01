/** The code of www.gocciascript.dev/webassembly, as the page shows it. */

import assert from "node:assert/strict";
import { execFileSync } from "node:child_process";
import { mkdtempSync, readFileSync, rmSync, writeFileSync } from "node:fs";
import path from "node:path";
import { after, test } from "node:test";

// scripts/test.ts writes it from the page's own source
const { files, justBash, node, session, steps } = JSON.parse(
  readFileSync(new URL("page.json", import.meta.url), "utf8"),
);
// in this project, where the package is installed
const project = mkdtempSync(path.join(import.meta.dirname, "page-"));
after(() => rmSync(project, { recursive: true }));
for (const [name, text] of Object.entries({
  ...files,
  "shell.mjs": justBash,
  "node.mjs": node.code,
  "steps.mjs": steps.map(({ code }) => code).join("\n\n"),
}))
  writeFileSync(path.join(project, name), text);

const printedBy = (file) =>
  execFileSync(process.execPath, [file], {
    cwd: project,
    encoding: "utf8",
  }).trimEnd();

test("the Node.js code prints what the page shows", () => {
  assert.equal(printedBy("node.mjs"), node.output);
});

test("the steps print what the page shows", () => {
  const output = steps.map((step) => step.output).join("\n");
  assert.equal(printedBy("steps.mjs"), output);
});

test("the agent's session reads what the page shows", async (t) => {
  const { chdir, cwd } = process;
  const before = cwd();
  chdir(project); // where the code reads the files from
  t.after(() => chdir(before));
  const { bash, instructions } = await import(
    new URL(path.join(path.basename(project), "shell.mjs"), import.meta.url)
  );
  assert.match(instructions, /goccia/);
  for (const { code, output } of session) {
    const { stdout, stderr, exitCode } = await bash.exec(code);
    // as eve gives a model the result of a command
    const read = [
      stdout,
      stderr && `[stderr]\n${stderr}`,
      exitCode && `[exit code: ${exitCode}]\n`,
    ].filter(Boolean);
    assert.equal(read.join("").trimEnd(), output, code);
  }
});
