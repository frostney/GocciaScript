// Three steps in JavaScript: run a line in the engine, give the script a function, and call one of the script's. The first
// page of gocciascript.dev shows what follows each `step` comment.
//
// npm install gocciascript
// node steps.mjs

// step: run
import { run } from "gocciascript";

const answer = await run("6 * 7");
console.log(answer.value);

// step: say
await run('say("good morning")', {
  functions: {
    say: (text) => console.log(`The script says: ${text}`),
  },
});

// step: shout
const shout = "(text) => text.toUpperCase()";
const coffee = JSON.stringify("coffee");

const loud = await run(`(${shout})(${coffee})`);
console.log(loud.value);
