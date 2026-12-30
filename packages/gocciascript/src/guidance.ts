/** What to tell a model that writes scripts for the engine's default syntax,
 *  for the system prompt or the description of a tool. A host that switches
 *  forms on with `compat`, or timers with `virtualTimers`, changes it to match:
 *  the last line says that there is no setTimeout. */
export const guidance = `Scripts run with \`goccia\`, a modern JavaScript and TypeScript engine. Write ES modules with const and let, arrow functions or class methods, === and !==, and a semicolon after every statement. There is no var, function keyword, == or !=.
The only loop is for...of. There is no for (;;), while, do...while or for...in; they are syntax errors. Write instead:
  for (const i of Array(n).keys()) { ... }                // i from 0 to n - 1
  for (const i of Array(to - from).keys()) { const at = from + i; ... }
  for (const _ of Array(1_000_000).keys()) { if (done) break; ... }   // repeat until done
  const walk = (node) => { if (!node) return; ...; walk(node.next); };  // or recursion
Files: import fs from "fs". There is no require, process or setTimeout.
`;
