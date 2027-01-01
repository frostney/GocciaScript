import type { OutputLine } from "@/lib/home";

// A script that a page shows with its output, and can run again.

/** What one run left behind: what it printed, the code it exited with and, for
 *  a host that gets them, the script's last value as a text and the text files
 *  it wrote. */
export type RunOutput = {
  stdout: string;
  stderr: string;
  exitCode: number;
  value?: string;
  written?: Readonly<Record<string, string>>;
};

export type SandboxFile = {
  name: string;
  language: "ts" | "json" | "text";
  text: string;
};

/** What a visitor can choose, with what the script prints then. */
export type RunOption = { label: string; output: RunOutput };

/** A script with its files, the first of which is run. */
export type RunSample<Option extends RunOption = RunOption> = {
  id: string;
  files: readonly SandboxFile[];
  options: readonly [Option, ...Option[]];
  /** The part of the page's own program that the script calls. */
  program?: SandboxFile;
  /** What the options are, when there are several. */
  choice?: string;
};

/** What most of the pages' scripts read. */
export const BATCH: SandboxFile = {
  name: "batch.json",
  language: "json",
  text: `{
  "batch": [
    { "id": "t-101", "amount": 120 },
    { "id": "t-102", "amount": 95 },
    { "id": "t-103", "amount": 910 },
    { "id": "t-104", "amount": 140 }
  ]
}
`,
};

export const printed = (stdout: string): RunOutput => ({
  stdout,
  stderr: "",
  exitCode: 0,
});
export const failed = (stderr: string): RunOutput => ({
  stdout: "",
  stderr,
  exitCode: 1,
});

/** The most characters of a value that a panel shows. */
const VALUE_LENGTH = 1000;

/** Any value a script can return. JSON has no form for `NaN`, `undefined`, a
 *  BigInt, an error or bytes. */
function show(value: unknown): string {
  if (typeof value === "string") return JSON.stringify(value);
  if (typeof value === "bigint") return `${value}n`;
  if (Object.is(value, -0)) return "-0";
  if (typeof value !== "object" || value === null) return String(value);
  if (value instanceof Error) return String(value);
  if (value instanceof Date)
    return Number.isNaN(value.getTime()) ? String(value) : value.toISOString();
  if (value instanceof Uint8Array) return `Uint8Array [${value}]`;
  if (Array.isArray(value)) return `[${value.map(show)}]`;
  const properties = Object.entries(value).map(
    ([key, one]) => `${JSON.stringify(key)}:${show(one)}`,
  );
  return `{${properties}}`;
}

/** A script's last value as a panel shows it. */
export function valueText(value: unknown): string {
  const text = show(value);
  return text.length > VALUE_LENGTH ? `${text.slice(0, VALUE_LENGTH)}…` : text;
}

/** The lines a run printed, coloured by what they say: standard error of a
 *  failed run, the lines of a diff, the script's value and the files it wrote. */
export function outputLines({
  stdout,
  stderr,
  exitCode,
  value,
  written = {},
}: RunOutput): OutputLine[] {
  const lines = (text: string) =>
    text.trimEnd() === "" ? [] : text.trimEnd().split("\n");
  return [
    ...lines(stdout).map((text): OutputLine => {
      if (/^(---|\+\+\+|@@) /.test(text)) return { text, tone: "dimmed" };
      if (text.startsWith("+")) return { text, tone: "passed" };
      return { text };
    }),
    ...lines(stderr).map(
      (text): OutputLine => ({
        text,
        tone: exitCode === 0 ? "dimmed" : "failed",
      }),
    ),
    ...(value === undefined
      ? []
      : [{ text: `value: ${value}`, tone: "passed" } as const]),
    ...Object.entries(written).map(
      ([path, text]): OutputLine => ({
        text: `${path}: ${text}`,
        tone: "passed",
      }),
    ),
  ];
}
