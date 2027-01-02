// The words and the code of the home page, shared by the page and its Markdown
// alternate. The texts have their code and their links in them (inline-text.ts). Every example printed what is shown here when it ran on 0.23.0,
// but the error for `==` has the words it got in 0.25.0; for an error, the page has its first line, and the runner may add a suggestion
// and the place in the code. The Pascal samples are parts of one program.

import { GITHUB_REPO_URL } from "./github";

/** A line of output, and what it says about the run. */
export type OutputLine = {
  text: string;
  tone?: "dimmed" | "passed" | "failed";
};

export type CodeSample = {
  id: string;
  label: string;
  code: string;
  language: "bash" | "powershell" | "ts" | "python" | "pascal";
  output?: readonly OutputLine[];
};

export const EMBED = { href: "/docs/embedding", label: "Embed it" } as const;
export const TRY = {
  href: "/playground",
  label: "Try it in the browser",
} as const;

/** What the install commands bring. */
export const INSTALLS =
  "You get `GocciaRunner` for your scripts, `GocciaTestRunner` for your tests and `GocciaREPL` to try things line by line.";

/** A program and a script that use each other's functions, one step at a time.
 *  The steps are parts of one program. */
export const EXAMPLE = {
  title: "Your program and a script can call each other",
  text: "These three steps come from one Free Pascal program. The [embedding guide](/docs/embedding) has complete programs you can build.",
  steps: [
    {
      step: "Run a line of JavaScript",
      sample: {
        id: "run",
        label: "Run a line of JavaScript",
        language: "pascal",
        code: `Engine := TGocciaEngine.Create;
Engine.TimeoutMs := 500;
Engine.ResultForm := grfValue;
Values := Engine.Values;

Answer := Engine.Run('answer.js', '6 * 7').Value;
WriteLn(Values.ToText(Answer));`,
        output: [{ text: "42" }],
      },
    },
    {
      step: "Give the script one of your functions",
      sample: {
        id: "say",
        label: "Give the script one of your functions",
        language: "pascal",
        code: `procedure Say(const AValues: IGocciaValues; AData: Pointer;
  const AThis: TGocciaHandle;
  const AArgs: array of TGocciaHandle;
  var AResult: TGocciaHandle);
begin
  if Length(AArgs) = 0 then
    AValues.ThrowError('TypeError', 'say expects a text');
  WriteLn('The script says: ', AValues.ToText(AArgs[0]));
end;

Values.DefineGlobal('say',
  Values.NewFunction('say', 1, Say, nil, nil));

Engine.Run('say.js', 'say("good morning")');`,
        output: [{ text: "The script says: good morning" }],
      },
    },
    {
      step: "Call a function from the script",
      sample: {
        id: "shout",
        label: "Call a function from the script",
        language: "pascal",
        code: `Shout := Engine.Run('shout.js',
  '(text) => text.toUpperCase()').Value;
Text := Values.Call(Shout, Values.Undefined,
  [Values.NewString('coffee')]);

WriteLn(Values.ToText(Text));`,
        output: [{ text: "COFFEE" }],
      },
    },
  ],
} as const satisfies {
  steps: readonly { step: string; sample: CodeSample }[];
  [key: string]: unknown;
};

/** The engine without a program of your own around it. Both commands also print
 *  two lines, with the script's name and the times; the text names the times. */
export const OTHER_WAYS_TITLE = "Other ways to run it";
export const OTHER_WAYS_TEXT =
  "You can also run the engine from the command line or [as WebAssembly](/webassembly). Both print how long the run took as well, which isn't shown here.";
export const HOSTS: readonly CodeSample[] = [
  {
    id: "cli",
    label: "Command line",
    language: "bash",
    code: "echo '6 * 7' | GocciaRunner --print",
    output: [{ text: "42" }],
  },
  {
    id: "wasm",
    label: "WebAssembly",
    language: "bash",
    code: `echo '6 * 7' |
  wasmtime run GocciaRunner.wasm --print`,
    output: [{ text: "42" }],
  },
];

/** One way to run a control's script: the options it is run with, and what it
 *  then prints. */
export type Choice = {
  id: string;
  label: string;
  /** What follows the script's name in the command. */
  options: string;
  /** The file the options name. */
  file?: { name: string; code: string };
  output: OutputLine;
  /** The output is the machine's own time and a random number, so every run
   *  prints another. */
  isDifferentEachTime?: boolean;
};

/** What a host can set, with a script that shows it. */
export type Control = {
  id: string;
  label: string;
  /** The options that set it on the command line. */
  flags: readonly string[];
  text: string;
  script: string;
  code: string;
  choices: readonly Choice[];
  /** Where to read on. */
  more: string;
};

/** The command that runs a control's script the chosen way. */
export const choiceCommand = (
  { script }: Pick<Control, "script">,
  { options }: Pick<Choice, "options">,
) => ["GocciaRunner", script, options].filter(Boolean).join(" ");

export const CONTROLS_TITLE = "What you can configure";
export const CONTROLS_TEXT =
  "You can set each of these in your program or on the command line. Pick one, then try its options on the script.";

export const CONTROLS: readonly Control[] = [
  {
    id: "functions",
    label: "Your own functions and modules",
    flags: ["--globals", "--module"],
    text: "You can add your own functions and modules, and a script uses them like any other.",
    script: "main.js",
    code: `console.log(toFahrenheit(20));`,
    choices: [
      {
        id: "without",
        label: "Without yours",
        options: "",
        output: {
          text: "ReferenceError: toFahrenheit is not defined",
          tone: "failed",
        },
      },
      {
        id: "with",
        label: "With yours",
        options: "--globals=units.js",
        file: {
          name: "units.js",
          code: "export const toFahrenheit = (c) => c * 1.8 + 32;",
        },
        output: { text: "68", tone: "passed" },
      },
    ],
    more: "The guides explain how to add [functions](/docs/embedding#injecting-custom-globals) and [modules](/docs/virtual-modules).",
  },
  {
    id: "language",
    label: "Language features",
    flags: ["--compat-loose-equality", "--strict-types"],
    text: "The engine runs `.js`, `.ts`, `.jsx` and `.tsx` files without a build step. Older forms such as `var`, `function` and `==` are off by default, and you can turn each one on. It can also check types while the script runs.",
    script: "discount.ts",
    code: `const discount = (price: number, coupon: string): number =>
  coupon == "TEN" ? price * 0.9 : price;

console.log(discount("20", "TEN"));`,
    choices: [
      {
        id: "default",
        label: "By default",
        options: "",
        output: {
          text: "SyntaxError: '==' (loose equality) is not supported by default in GocciaScript",
          tone: "failed",
        },
      },
      {
        id: "loose",
        label: "Loose equality on",
        options: "--compat-loose-equality",
        output: { text: "18", tone: "passed" },
      },
      {
        id: "types",
        label: "Type checks on as well",
        options: "--compat-loose-equality --strict-types",
        output: {
          text: "TypeError: Type 'string' is not assignable to type 'number'",
          tone: "failed",
        },
      },
    ],
    more: "The docs list [what the language supports](/docs/language).",
  },
  {
    id: "network",
    label: "Files and network",
    flags: ["--allow-read", "--allow-net"],
    text: "On the command line, a script can import modules from its own project. In your program, you name the folder it can import from. It can't read any other file or reach any host until you allow it.",
    script: "joke.ts",
    code: `const res = await fetch("https://icanhazdadjoke.com/");
console.log(res.status);`,
    choices: [
      {
        id: "closed",
        label: "Closed",
        options: "",
        output: {
          text: "PermissionDenied: net: icanhazdadjoke.com",
          tone: "failed",
        },
      },
      {
        id: "open",
        label: "One host allowed",
        options: "--allow-net=icanhazdadjoke.com",
        output: { text: "200", tone: "passed" },
      },
    ],
    more: "The docs explain [how permissions work](/docs/permissions).",
  },
  {
    id: "time",
    label: "Time and memory",
    flags: ["--max-instructions", "--timeout", "--max-memory"],
    text: "You can stop a script after a number of instructions or an amount of time, and limit how big its heap gets. The heap isn't all the memory a process uses, so set a limit in the operating system for that.",
    script: "fibonacci.ts",
    code: `const fibonacci = (n: number): number =>
  n < 2 ? n : fibonacci(n - 1) + fibonacci(n - 2);

console.log(fibonacci(20));`,
    choices: [
      {
        id: "free",
        label: "No limit",
        options: "",
        output: { text: "6765", tone: "passed" },
      },
      {
        id: "limited",
        label: "10,000 instructions",
        options: "--max-instructions=10000",
        output: {
          text: "Fatal error: Execution exceeded instruction limit of 10000",
          tone: "failed",
        },
      },
    ],
    more: "The docs list [every limit and its default](/docs/permissions#limits-and-units).",
  },
  {
    id: "clock",
    label: "Clock and randomness",
    flags: ["--deterministic", "--host-environment"],
    text: "By default, a script gets the machine's time and random numbers. You can fix both, so every run gets the same ones. A seed gives you other random numbers, which come back each time you use it. You can also supply your own.",
    script: "inn.js",
    code: `const now = Temporal.Now.plainDateTimeISO();
const roll = 1 + Math.floor(Math.random() * 20);

console.log(String(now).slice(0, 16), "roll:", roll);`,
    choices: [
      {
        id: "machine",
        label: "The machine's",
        options: "",
        output: { text: "2026-12-29T20:11 roll: 1" },
        isDifferentEachTime: true,
      },
      {
        id: "fixed",
        label: "Fixed",
        options: "--deterministic",
        output: { text: "1970-01-01T00:00 roll: 18", tone: "passed" },
      },
      // This one ran on 0.25.0, the first release with seeds.
      {
        id: "seeded",
        label: "With a seed",
        options: "--deterministic=42",
        output: { text: "1970-01-01T00:00 roll: 15", tone: "passed" },
      },
      {
        id: "yours",
        label: "Yours",
        options: "--host-environment=world.js",
        file: {
          name: "world.js",
          code: `const evening = Temporal.Instant.from("1889-05-06T18:30Z");

export const epochNanoseconds = () => evening.epochNanoseconds;
export const monotonicNanoseconds = () => 0n;
export const timeZoneIdentifier = () => "UTC";
export const random = () => 0.99;`,
        },
        output: { text: "1889-05-06T18:30 roll: 20", tone: "passed" },
      },
    ],
    more: "The docs explain how to [supply your own time and random numbers](/docs/host-environment).",
  },
];

/** One thing to build with the engine, with a clip of it. Its video and its
 *  picture are `public/home/<id>.mp4` and `.webp`. */
export type UseCase = {
  id: string;
  title: string;
  text: string;
  /** What the clip shows, for who does not see it. */
  clip: string;
};

/** What people build in one place, such as games or servers. */
export type UseGroup = {
  id: string;
  title: string;
  text: string;
  uses: readonly UseCase[];
};

/** The folder of the programs behind the cards without a page of their own. */
const PROGRAMS = `${GITHUB_REPO_URL}/tree/main/examples/uses`;

export const USES_TITLE = "What you can build with it";
export const USES_TEXT =
  "Each clip shows a real program, and every card links to its source or its guide.";
export const USE_GROUPS: readonly UseGroup[] = [
  {
    id: "games",
    title: "Games and desktop apps",
    text: "You can script a game or a desktop app, and change the scripts while it runs.",
    uses: [
      {
        id: "doom",
        title: "Game scripting with hot reload",
        text: "Save a script and the running game picks it up on the next frame. If the script has an error, the last working version stays. And yes, it can run DOOM. The clip comes from [the DOOM port](https://github.com/frostney/GocciaScript-Raylib-DOOM).",
        clip: "DOOM runs while its script rules.ts is edited. The pistol fires bullets, the file is saved, and the next shot is five rockets side by side.",
      },
      {
        id: "clibrary",
        title: "C libraries, from their headers",
        text: `A script can call the functions of a C library, including the ones that take or return structs, and you don't write any C. [This game](${PROGRAMS}/c-library) gets its physics from Box2D and its window from raylib, and [this script](${PROGRAMS}/llama-cpp) runs a language model with llama.cpp. Both use clang to read the libraries' own headers, so there are no bindings to write. A script can only open a library when you allow it.`,
        clip: "A script loads raylib and Box2D from their headers, and a ball knocks over a wall of boxes. Another loads llama.cpp, and a small model writes a story about a robot named Bobo.",
      },
      {
        id: "lockstep",
        title: "Lockstep multiplayer",
        text: `Players only send each other their orders, and every machine works out the whole battle for itself. With \`--deterministic\`, the result is the same to the last bit on macOS and in WebAssembly. Here is [the source of this battle](${PROGRAMS}/lockstep).`,
        clip: "The same battle on two machines, one on macOS and one in WebAssembly. Orders pass between them, and the checksums of both battles stay equal.",
      },
      {
        id: "takt",
        title: "Decisions from a local model",
        text: "A decision model picks one of the answers you give it, instead of writing text. [takt](https://github.com/frostney/takt) runs one on your own machine and adds a `decide` function to your scripts. You pass it a text, a question and the possible answers, and it returns its choice and how confident it is. [This file sorter](https://github.com/frostney/takt/blob/main/packages/goccia/examples/sort_files.mjs) picks a folder when the confidence is above 0.5 and leaves the other files to you.",
        clip: "For each file, a decision model picks one of four folders: receipts, photos, travel or notes. It is confident about an invoice, at 0.81, and a boarding pass, at 0.68, and the script chooses to move both. A concert ticket gets 0.03, so the script leaves it where it is.",
      },
    ],
  },
  {
    id: "servers",
    title: "Servers",
    text: "You can give every workflow or request its own engine and decide what it can use.",
    uses: [
      {
        id: "durable",
        title: "Durable workflows",
        text: "[This refund](/examples#durable-refund) is an `async` function that sleeps for three days. Its process ends while it waits, and a journal records the steps that are done. When the mail fails after the payment, the next run sends the mail and doesn't pay again.",
        clip: "A refund starts on 1 December and sleeps, and its process ends. The one on 4 December pays, but its mail fails. The one on 5 December sends the mail and does not pay again.",
      },
      {
        id: "requests",
        title: "A new engine for every request",
        text: `Each request gets its own engine with its own globals and files. In [this Hono app](${PROGRAMS}/requests), one route overwrites \`Array.prototype.map\` and the next request still works.`,
        clip: "Three requests with one engine for all: the second patches Array, and the third gets an empty answer. With a new engine for each, the third is right.",
      },
      {
        id: "dialect",
        title: "Your own dialect of TypeScript",
        text: "You can build a domain-specific language out of TypeScript's syntax. You keep the subset you want, give operators your own meaning and refuse everything else with a clear error. [This rule language](/examples#rule-language) calculates in currencies and names the line where someone adds dollars to euros. The parser module behind it is still experimental.",
        clip: "Three price rules. The first gives 44.40 EUR. The second adds dollars to euros and is refused with its line and column, and so is the third, for a function.",
      },
    ],
  },
  {
    id: "developer-tools",
    title: "Developer tools",
    text: "You can make a run repeat exactly, and scripts can read, check and change other code.",
    uses: [
      {
        id: "simulation",
        title: "Deterministic simulation testing",
        text: "One seed decides every delay and every lost packet, so you can replay a failure as often as you need to. [This payment simulation](/examples#deterministic-simulation) tests a provider over fibre, 4G and the Wi-Fi on a train. Nobody pays twice, except on the train.",
        clip: "1,000 customers pay €40 over each connection. Nobody pays twice over fibre or 4G, but 89 do on the train. The replay of seed 5 shows how: the shop gets no answer in three seconds and asks again, and the bank charges both requests.",
      },
      {
        id: "mutation",
        title: "Linters, codemods and mutation tests",
        text: `A script can read a file's syntax tree, change the code and run the result in a new engine. [This mutation test](${PROGRAMS}/mutation-test) changes one operator at a time to see if your tests notice. The parser module it uses is still experimental. There's also [a linter](/examples#lint-and-format) that uses ESLint's rules and Prettier's printer.`,
        clip: "Three mutants of a price function. The checks kill two, and the one that turns >= into > survives.",
      },
    ],
  },
  {
    id: "agents",
    title: "AI agents",
    text: "You can run code that a model wrote, give it typed functions to call and limit what it can do.",
    uses: [
      {
        id: "codemode",
        title: "Code mode over typed tools",
        text: `The model writes one script that calls your functions, instead of making one tool call after another. If the script passes a wrong type, tries another host or never finishes, the model gets an error it can act on. Here are [four example scripts](${PROGRAMS}/code-mode) and [how the sandbox works](/sandbox).`,
        clip: "Four scripts a model could write. The first sends two reminders. The others stop with a type error, a refused host and the instruction limit.",
      },
      {
        id: "pages",
        title: "Web pages without a browser",
        text: "[Shotcup](https://shotcup.dev) is a hosted sandbox built on GocciaScript. It can open a web page and run the page's scripts without a browser. Your own script can then click, type and read what's on the page. Its docs explain [how to open pages](https://shotcup.dev/docs/open-pages).",
        clip: "A script opens a coffee shop's page and clicks “Add a flat white” twice. The page's total becomes 7.60, and the script reads it.",
      },
      {
        id: "sentinel",
        title: "A sentinel for coding agents",
        text: "An agent writes a script, and [the sentinel](/examples#sentinel) runs it, watches what it does and checks the result. It sends back a note that steers the agent's next draft, until the script does the right thing. A model wrote the four drafts you see here.",
        clip: "Four drafts of one script. The sentinel's notes: it reminded nobody, it reminded ada twice, it contacted cy about a deal on legal hold, and good.",
      },
    ],
  },
];
export const USES = USE_GROUPS.flatMap(({ uses }) => uses);

export const EVIDENCE_TITLE = "Tests, speed and platforms";

/** Where the parts the home page had before this one are now. */
export const MOVED_SECTIONS: ReadonlyMap<string, string> = new Map([
  [
    "recommended-profile",
    "/docs/language-tables#recommended-profile-compatibility-paths",
  ],
  ["runtime-globals", "/docs/built-ins"],
  ["native-platform", "/docs/embedding"],
  ["compiler-pipeline", "/docs/architecture"],
  ["faq", "/docs/questions"],
]);
