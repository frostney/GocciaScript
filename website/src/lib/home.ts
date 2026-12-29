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

/** What a host can set, with the code that shows it. */
export type Control = CodeSample & {
  flag: string;
  text: string;
  link: { href: string; label: string };
};

export const CONTROLS_TITLE = "Make it yours";
export const CONTROLS_TEXT =
  "You choose each of these in your program, or on the command line.";

const PERMISSIONS = {
  href: "/docs/permissions",
  label: "Permissions and limits",
} as const;

export const CONTROLS: readonly Control[] = [
  {
    id: "functions",
    label: "Your own functions and modules",
    flag: "--module",
    text: "Scripts call the functions and import the modules you define.",
    language: "pascal",
    code: `if not Engine.DefineInlineVirtualModule('app:units=' +
  'export const toFahrenheit = (c) => c * 1.8 + 32;',
  '.', Err) then
  WriteLn(Err);

Engine.Run('main.js',
  'import { toFahrenheit } from "app:units";' +
  'say(toFahrenheit(20));');`,
    output: [{ text: "The script says: 68" }],
    link: { href: "/docs/virtual-modules", label: "Modules of your own" },
  },
  {
    id: "language",
    label: "Language features",
    flag: "--compat-var",
    text: "It runs .js, .ts, .jsx and .tsx without a build step. Older forms such as var, function declarations and == are off until you turn them on, each with an option of its own.",
    language: "ts",
    code: `var total: number = 6 * 7;
console.log(total);`,
    output: [{ text: "42", tone: "passed" }],
    link: { href: "/docs/language", label: "What the language supports" },
  },
  {
    id: "network",
    label: "Files and network",
    flag: "--allow-read, --allow-net",
    text: "On the command line, a script can import its own project's modules; in your program, you name their folder. Any other file, and every host, is closed until you allow it.",
    language: "ts",
    code: `const res = await fetch("https://icanhazdadjoke.com/");
console.log(res.status);`,
    output: [
      { text: "PermissionDenied: net: icanhazdadjoke.com", tone: "failed" },
    ],
    link: PERMISSIONS,
  },
  {
    id: "time",
    label: "Time and memory",
    flag: "--timeout=500, --max-memory",
    text: "Set a time limit, and an endless script is stopped. The memory limit is for the engine's heap; for the whole process, add one of the operating system.",
    language: "ts",
    code: `const forever = { [Symbol.iterator]: () => ({
  next: () => ({ value: 1, done: false }),
}) };
for (const x of forever) {}`,
    output: [
      { text: "Fatal error: file timed out after 500ms", tone: "failed" },
    ],
    link: PERMISSIONS,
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
