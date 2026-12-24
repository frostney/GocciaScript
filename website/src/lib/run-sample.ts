import type { OutputLine } from "@/lib/home";

// A script that a page shows with its output, and can run again.

/** What one run left behind: what it printed, the code it exited with and, for
 *  a host that gets them, the text files it wrote. */
export type RunOutput = {
  stdout: string;
  stderr: string;
  exitCode: number;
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

/** The lines a run printed, coloured by what they say: standard error of a
 *  failed run, the lines of a diff, and the files it wrote. */
export function outputLines({
  stdout,
  stderr,
  exitCode,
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
    ...Object.entries(written).map(
      ([path, text]): OutputLine => ({
        text: `${path}: ${text}`,
        tone: "passed",
      }),
    ),
  ];
}
