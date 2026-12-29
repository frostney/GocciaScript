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

/** Every example of a group, such as `snippets`, by the name of its folder. */
export function examplesOf(group: string): Map<string, ShownExample> {
  return new Map(
    (folders as Folder[])
      .filter(({ folder }) => folder.startsWith(`${group}/`))
      .map((example) => {
        const id = example.folder.slice(group.length + 1);
        const get = [
          `curl -L ${CANONICAL_SITE_URL}${example.folder}.tgz | tar xz`,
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
