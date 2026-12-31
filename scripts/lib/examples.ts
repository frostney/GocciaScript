/**
 * Reads the example programs under `examples/`: every folder with an
 * `example.json`. scripts/test-examples.ts runs them, and the website shows
 * them (website/scripts/build-examples.ts), so what a visitor reads is what
 * the check ran. examples/README.md describes the file.
 */

import { existsSync, readdirSync, readFileSync } from "node:fs";
import { join } from "node:path";

export const EXAMPLE_FILE = "example.json";

/** A line of output, or `{ varies }`: one whose numbers differ on each run. */
export type OutputLine = string | { varies: string };

export interface Run {
  /** As a person types it: a program and its arguments, without a pipe. */
  command: string;
  /** What it prints on standard output, without the lines GocciaRunner adds. */
  output: OutputLine[];
  /** What it prints on standard error; not compared when it is left out. */
  errors?: OutputLine[];
  /** 0 when it is left out. */
  exitCode?: number;
  /** Commands for a second terminal, for a program that runs until it is
   *  stopped. They start when it has printed its `output`. */
  meanwhile?: Run[];
  /** Whether it opens a window, and runs until a person closes that. */
  window?: true;
}

export interface Example {
  title: string;
  text: string;
  /** Every file of the example, the one to read first in front. */
  files: string[];
  /** A command to give once, before the others. */
  setup?: string;
  /** A URL the example needs. The check leaves the example out, and says so,
   *  when it does not answer. */
  network?: string;
  page?: PageRun;
  /** The systems it runs on, when not on all: "darwin", "linux", "win32", or
   *  one with its processor, "arm64", "x64" or "ia32", such as "win32-x64". */
  systems?: string[];
  runs: Run[];
}

/** How the website runs an example in the visitor's browser. */
export interface PageRun {
  /** The first version whose browser build runs it; any when left out. */
  from?: string;
  /** What a browser does not have, for the visitor. */
  note?: string;
  /** Files that take the place of others there, such as `tcp.page.ts` for
   *  `tcp.ts`. They lie in the folder, and a visitor does not download them. */
  instead?: Record<string, string>;
  /** A file the commands write, to show as a page. */
  shows?: string;
  /** Requests to send to a server, for its address bar. */
  requests?: { method: string; path: string; body?: string }[];
  /** The people whose windows show a server's page side by side. */
  visitors?: string[];
}

/** An example and its folder's path below `examples/`, with `/` in it. */
export type ExampleFolder = Example & { folder: string };

type Kind = (value: unknown) => boolean;
const isText: Kind = (value) => typeof value === "string" && value !== "";
const isNumber: Kind = (value) => typeof value === "number";
const isSystem: Kind = (value) => typeof value === "string" && /^(darwin|linux|win32)(-(arm64|x64|ia32))?$/.test(value);
const listOf = (kind: Kind): Kind => (value) => Array.isArray(value) && value.every(kind);
const someOf = (kind: Kind): Kind => (value) => listOf(kind)(value) && (value as unknown[]).length > 0;
const isLine: Kind = (value) =>
  typeof value === "string" || (typeof value === "object" && value !== null && hasShape(value, { varies: isText }));

/** Whether `value` has each key of `needed`, perhaps some of `optional`, and no other. */
const hasShape = (value: unknown, needed: Record<string, Kind>, optional: Record<string, Kind> = {}): boolean => {
  if (typeof value !== "object" || value === null) return false;
  const kinds = { ...needed, ...optional };
  return Object.keys(needed).every((key) => key in value) &&
    Object.entries(value).every(([key, one]) => Object.hasOwn(kinds, key) && kinds[key](one));
};
const isRun: Kind = (value) =>
  hasShape(value, { command: isText, output: listOf(isLine) }, { errors: listOf(isLine), exitCode: isNumber }) ||
  // A program that runs until it is stopped has no exit code of its own.
  hasShape(value, { command: isText, output: listOf(isLine), meanwhile: someOf(isRun) }) ||
  hasShape(value, { command: isText, output: listOf(isLine), window: (one) => one === true });
const isRequest: Kind = (value) => hasShape(value, { method: isText, path: isText }, { body: isText });
const isFileMap: Kind = (value) => typeof value === "object" && value !== null && Object.values(value).every(isText);
const isPageRun: Kind = (value) =>
  hasShape(value, {}, { from: isText, note: isText, instead: isFileMap, shows: isText, requests: someOf(isRequest), visitors: someOf(isText) });
const isExample: Kind = (value) =>
  hasShape(
    value,
    { title: isText, text: isText, files: someOf(isText), runs: someOf(isRun) },
    { setup: isText, network: isText, page: isPageRun, systems: someOf(isSystem) },
  );

/** Every example below `root`, the repository's `examples/`, by path. */
export function readExamples(root: string): ExampleFolder[] {
  const read = (folder: string): ExampleFolder[] => {
    const file = join(root, folder, EXAMPLE_FILE);
    if (existsSync(file)) {
      const example = JSON.parse(readFileSync(file, "utf8"));
      if (!isExample(example)) throw new Error(`examples/${folder}/${EXAMPLE_FILE} is not as examples/README.md describes it`);
      return [{ ...example, folder }];
    }
    return readdirSync(join(root, folder), { withFileTypes: true })
      .filter((entry) => entry.isDirectory() && entry.name !== "node_modules")
      .map((entry) => entry.name)
      .sort()
      .flatMap((name) => read(folder === "" ? name : `${folder}/${name}`));
  };
  return read("");
}
