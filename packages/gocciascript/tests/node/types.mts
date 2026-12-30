/** What a program's compiler makes of the package's declarations. Never run:
 *  scripts/test.ts compiles it. */

import {
  type HostFunction,
  type Limits,
  type RunResult,
  run,
  runFile,
} from "gocciascript";
import { goccia } from "gocciascript/just-bash";

const say = (text: string) => console.log(text);
const list = async (state: "open" | "done", most = 10): Promise<string[]> => [
  state,
  `${most}`,
];
const any: HostFunction = list;
const limits: Limits = {
  functions: { say, any },
  modules: { "app:orders": { list, default: say } },
};

const result: RunResult = await run('say("good morning")', limits);
// a script's value can be anything, so a program has to look at it
const { value } = result;
// @ts-expect-error unknown is no number
value.toFixed();
if (typeof value === "number") value.toFixed();

await runFile("main.ts", { ...limits, files: {}, value: false });
goccia(limits);
// @ts-expect-error not a function
await run("answer", { functions: { answer: 42 } });
// @ts-expect-error a module has functions
await run("1", { modules: { "app:orders": list } });
