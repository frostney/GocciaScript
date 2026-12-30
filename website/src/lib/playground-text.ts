// The words of the Playground page that its Markdown alternate has too, and
// those of the alternate alone: how a run works, which the page shows as
// controls.

export const PLAYGROUND_DESCRIPTION =
  "Run GocciaScript in your browser. Pick an example or write your own script.";

export const PLAYGROUND_TEXT = [
  "You can run GocciaScript in your browser. Pick an example or write your own script, choose a version, and turn on automatic semicolons if you want them. Versions up to 0.14 can also run on their old tree-walk interpreter with `--mode`.",
  'If a version was released with WebAssembly modules, it runs in your browser by default. The browser has to support WebAssembly exceptions (`exnref`), as Chrome and Edge do from 137, Firefox from 131 and Safari from 18.4. Everything else runs on the server. You can also untick "Run in browser" to use the server, and the page remembers your choice.',
  "In the browser, a script can reach the same hosts as on the server, within [the limits browsers set](/docs/webassembly#fetch-through-the-host). `Intl` has the locales that come with the engine.",
];
