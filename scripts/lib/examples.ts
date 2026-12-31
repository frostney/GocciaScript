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
  /** The systems it runs on, when not on all: "darwin", "linux", "win32", or
   *  one with its processor, "arm64", "x64" or "ia32", such as "win32-x64". */
  systems?: string[];
  runs: Run[];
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
  hasShape(value, { command: isText, output: listOf(isLine), meanwhile: someOf(isRun) });
const isExample: Kind = (value) =>
  hasShape(
    value,
    { title: isText, text: isText, files: someOf(isText), runs: someOf(isRun) },
    { setup: isText, network: isText, systems: someOf(isSystem) },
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
