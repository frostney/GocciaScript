// The words and the code of the home page, shared by the page and its Markdown
// alternate. Every example printed what is shown here when it ran on 0.23.0; for
// an error, the page has its first line, and the runner may add a suggestion
// and the place in the code. The Pascal samples are parts of one program.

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
  "This installs GocciaRunner and the other command-line programs.";

/** A program and a script that use each other's functions, one step at a time.
 *  The steps are parts of one program. */
export const EXAMPLE = {
  title: "Run a script, and let it use your code",
  text: "Your program and the script can call each other's functions. These are parts of one program in Free Pascal; the guide to embedding has whole programs.",
  steps: [
    {
      step: "Run a line of JavaScript.",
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
      step: "Give it a function of your own.",
      sample: {
        id: "say",
        label: "Give it a function of your own",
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
      step: "Call a function the script gives you.",
      sample: {
        id: "shout",
        label: "Call a function the script gives you",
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
  link: { href: "/docs/embedding", label: "The guide to embedding" },
} as const satisfies {
  steps: readonly { step: string; sample: CodeSample }[];
  [key: string]: unknown;
};

/** The engine without a program of your own around it. Both commands also print
 *  two lines, with the script's name and the times; the text names the times. */
export const OTHER_WAYS_TITLE = "Other ways to run it";
export const OTHER_WAYS_TEXT =
  "The same engine comes as a program for the command line and as WebAssembly. Both also print how long the run took.";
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
  flag: string;
  text: string;
  script: string;
  code: string;
  choices: readonly Choice[];
  links: readonly { href: string; label: string }[];
};

/** The command that runs a control's script the chosen way. */
export const choiceCommand = (
  { script }: Pick<Control, "script">,
  { options }: Pick<Choice, "options">,
) => ["GocciaRunner", script, options].filter(Boolean).join(" ");

export const CONTROLS_TITLE = "Make it yours";
export const CONTROLS_TEXT =
  "You choose each of these in your program, or on the command line. Each script here runs in more than one way.";

const PERMISSIONS = {
  href: "/docs/permissions",
  label: "Permissions and limits",
} as const;

export const CONTROLS: readonly Control[] = [
  {
    id: "functions",
    label: "Your own functions and modules",
    flag: "--globals, --module",
    text: "Scripts call the functions and import the modules you give them.",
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
    links: [
      {
        href: "/docs/embedding#injecting-custom-globals",
        label: "Functions of your own",
      },
      { href: "/docs/virtual-modules", label: "Modules of your own" },
    ],
  },
  {
    id: "language",
    label: "Language features",
    flag: "--compat-loose-equality, --strict-types",
    text: "It runs .js, .ts, .jsx and .tsx without a build step. Older forms such as var, function declarations and == are off until you turn them on, each with an option of its own. Types can be checked while the script runs.",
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
          text: "SyntaxError: '==' (loose equality) is not supported in GocciaScript",
          tone: "failed",
        },
      },
      {
        id: "loose",
        label: "== allowed",
        options: "--compat-loose-equality",
        output: { text: "18", tone: "passed" },
      },
      {
        id: "types",
        label: "Types checked too",
        options: "--compat-loose-equality --strict-types",
        output: {
          text: "TypeError: Type 'string' is not assignable to type 'number'",
          tone: "failed",
        },
      },
    ],
    links: [{ href: "/docs/language", label: "What the language supports" }],
  },
  {
    id: "network",
    label: "Files and network",
    flag: "--allow-read, --allow-net",
    text: "On the command line, a script can import its own project's modules; in your program, you name their folder. Any other file, and every host, is closed until you allow it.",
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
    links: [PERMISSIONS],
  },
  {
    id: "time",
    label: "Time and memory",
    flag: "--max-instructions, --timeout, --max-memory",
    text: "A script that does more work than you allow, or takes longer, is stopped. One whose heap grows past your limit gets an error. For the memory of the whole process, add a limit of the operating system.",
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
    links: [PERMISSIONS],
  },
  {
    id: "clock",
    label: "Clock and randomness",
    flag: "--deterministic, --host-environment",
    text: "A script gets the machine's time and random numbers, the same fixed ones on every run, or those your program makes up.",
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
    links: [
      {
        href: "/docs/host-environment",
        label: "Time and randomness of your own",
      },
    ],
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
  links?: readonly { href: string; label: string }[];
};

export const USES_TITLE = "What you can build with it";
export const USES_TEXT = "Your program decides what its scripts can do.";
export const USES: readonly UseCase[] = [
  {
    id: "plugins",
    title: "Plugins for a desktop app",
    text: "Each plugin is a script. The app gives it functions, such as one that shows a notification.",
    clip: "A short script becomes a tea timer in an app's list of plugins. It counts down and shows the notification “Tea is ready”.",
  },
  {
    id: "database",
    title: "Functions inside a database",
    text: "A query is a script that runs next to the data, with a limit on the work it may do.",
    clip: "A script looks at six people in a table and returns the three who live in Berlin.",
  },
  {
    id: "tests",
    title: "Tools for developers",
    text: "GocciaTestRunner runs tests written with test and expect, as in Vitest and Jest.",
    clip: "A test fails because a list is in the wrong order. The code is corrected, and the test passes.",
    links: [{ href: "/docs/testing-api", label: "Writing tests" }],
  },
  {
    id: "sandbox",
    title: "A sandbox for an agent's code",
    text: "GocciaRunner runs a script on copies of your files, and shows what it changed. Shotcup runs agents' scripts with the same engine.",
    clip: "GocciaRunner runs a script on a copy of a file. It prints “4 checked, 1 unusual” and the report the script wrote.",
    links: [
      { href: "/sandbox", label: "How the sandbox works" },
      { href: "https://shotcup.dev", label: "Shotcup" },
    ],
  },
];

export const EVIDENCE_TITLE = "Check it before you rely on it";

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
