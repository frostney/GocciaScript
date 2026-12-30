// The example programs of the repository's `examples/`, as
// `scripts/build-examples.ts` read them. `scripts/test-examples.ts`, at the
// root, runs each one and compares what it prints with what is shown.

import folders from "@/generated/example-folders.json";
import type { ExampleFolder, OutputLine } from "../../../scripts/lib/examples";
import { GITHUB_REPO_URL } from "./github";
import { CANONICAL_SITE_URL } from "./site-url";

export type { PageRun, Run } from "../../../scripts/lib/examples";

export type SourceFile = { name: string; text: string };

export type ShownExample = Omit<ExampleFolder, "files"> & {
  /** The name of its folder. */
  id: string;
  files: SourceFile[];
  /** The commands that bring it to the visitor's machine. */
  get: string;
  getOnWindows: string;
  sourceUrl: string;
  /** Where a page gets the files it needs and does not show, if any. */
  pageFilesUrl?: string;
};

type Folder = Omit<ExampleFolder, "files"> & {
  files: SourceFile[];
  hasPageFiles: boolean;
};

/** The examples directly in `examples/`, or in a folder of it such as `uses`,
 *  by the name of their own folder. */
export function examplesOf(group = ""): Map<string, ShownExample> {
  const start = group === "" ? "" : `${group}/`;
  return new Map(
    (folders as Folder[])
      .filter(({ folder }) => folder.startsWith(start))
      .filter(({ folder }) => !folder.slice(start.length).includes("/"))
      .map(({ hasPageFiles, ...example }) => {
        const id = example.folder.slice(start.length);
        const archive = `${CANONICAL_SITE_URL}examples/${example.folder}.tgz`;
        const setup = example.setup ? [example.setup] : [];
        const enter = `cd ${id}`;
        const get = [`curl -L ${archive} | tar xz`, enter, ...setup].join("\n");
        // PowerShell changes the bytes that go through a pipe, and its `curl`
        // is another program in Windows.
        const getOnWindows = [
          `curl.exe -LO ${archive}`,
          `tar -xf ${id}.tgz`,
          enter,
          ...setup.map(commandOnWindows),
        ].join("\n");
        const sourceUrl = `${GITHUB_REPO_URL}/tree/main/examples/${example.folder}`;
        const shown = { ...example, id, get, getOnWindows, sourceUrl };
        if (!hasPageFiles) return [id, shown];
        const pageFilesUrl = `/examples/${example.folder}.page.json`;
        return [id, { ...shown, pageFilesUrl }];
      }),
  );
}

/** A command as PowerShell needs it: `curl` alone is a command of its own, and
 *  `npm` alone is a script, which Windows does not allow unless told to. */
export const commandOnWindows = (command: string): string =>
  command.replace(/^curl /, "curl.exe ").replace(/^npm /, "npm.cmd ");

export const outputText = (line: OutputLine): string =>
  typeof line === "string" ? line : line.varies;
