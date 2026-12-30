// The example programs of the repository's `examples/`, as
// `scripts/build-examples.ts` read them. `scripts/test-examples.ts`, at the
// root, runs each one and compares what it prints with what is shown.

import folders from "@/generated/example-folders.json";
import type { ExampleFolder, OutputLine } from "../../../scripts/lib/examples";
import { GITHUB_REPO_URL } from "./github";
import { CANONICAL_SITE_URL } from "./site-url";

export type { Run } from "../../../scripts/lib/examples";

export type SourceFile = { name: string; text: string };

export type ShownExample = Omit<ExampleFolder, "files"> & {
  /** The name of its folder. */
  id: string;
  files: SourceFile[];
  /** The commands that bring it to the visitor's machine. */
  get: string;
  sourceUrl: string;
};

type Folder = Omit<ExampleFolder, "files"> & { files: SourceFile[] };

/** The examples directly in `examples/`, or in a folder of it such as `uses`,
 *  by the name of their own folder. */
export function examplesOf(group = ""): Map<string, ShownExample> {
  const start = group === "" ? "" : `${group}/`;
  return new Map(
    (folders as Folder[])
      .filter(({ folder }) => folder.startsWith(start))
      .filter(({ folder }) => !folder.slice(start.length).includes("/"))
      .map((example) => {
        const id = example.folder.slice(start.length);
        const get = [
          `curl -L ${CANONICAL_SITE_URL}examples/${example.folder}.tgz | tar xz`,
          `cd ${id}`,
          ...(example.setup ? [example.setup] : []),
        ].join("\n");
        const sourceUrl = `${GITHUB_REPO_URL}/tree/main/examples/${example.folder}`;
        return [id, { ...example, id, get, sourceUrl }];
      }),
  );
}

export const outputText = (line: OutputLine): string =>
  typeof line === "string" ? line : line.varies;
