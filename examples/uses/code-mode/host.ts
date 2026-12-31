// The host: it runs each script a model has written, and gives back what the
// model reads next: the output, and the error if there is one.
import fs from "fs";
import { runScript } from "goccia";

const answer = (script: string): string => {
  const { ok, stdout, error } = runScript(`/${script}`, {
    sandbox: true,
    copy: [`/${script}`, "/crm.ts"],
  });
  return ok ? stdout.trimEnd() : stdout + error.split(/\r?\n/)[0];
};

for (const script of fs.globSync("scripts/*.ts")) {
  console.log(`${script}\n${answer(script)}`);
}
