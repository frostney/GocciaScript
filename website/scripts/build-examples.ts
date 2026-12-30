/**
 * Writes what the site shows of the repository's `examples/`, from the files
 * `scripts/test-examples.ts` runs:
 *
 *   - `src/generated/example-folders.json`, every example with the text of its
 *     files, which `src/lib/example-folders.ts` imports;
 *   - `public/examples/<folder>.tgz`, such as `public/examples/web-server.tgz`, the
 *     folder to download.
 *
 * `postinstall`, `dev`, `build`, `test` and `typecheck` run it.
 */
import { spawnSync } from "node:child_process";
import { mkdirSync, readFileSync, writeFileSync } from "node:fs";
import path from "node:path";
import { readExamples } from "../../scripts/lib/examples";

const EXAMPLES = path.join(import.meta.dirname, "../../examples");
const PUBLIC = path.join(import.meta.dirname, "../public/examples");
const OUTPUT = path.join(
  import.meta.dirname,
  "../src/generated/example-folders.json",
);

const examples = readExamples(EXAMPLES).map((example) => ({
  ...example,
  files: example.files.map((name) => ({
    name,
    text: readFileSync(path.join(EXAMPLES, example.folder, name), "utf8"),
  })),
}));
mkdirSync(path.dirname(OUTPUT), { recursive: true });
writeFileSync(OUTPUT, JSON.stringify(examples));

for (const { folder, files } of examples) {
  const archive = path.join(PUBLIC, `${folder}.tgz`);
  const { dir, base } = path.parse(folder);
  mkdirSync(path.dirname(archive), { recursive: true });
  const tar = spawnSync(
    "tar",
    ["-czf", archive, ...files.map(({ name }) => `${base}/${name}`)],
    // Without the files macOS adds for its own attributes.
    {
      cwd: path.join(EXAMPLES, dir),
      env: { ...process.env, COPYFILE_DISABLE: "1" },
    },
  );
  if (tar.status !== 0) {
    throw new Error(`${folder}: ${tar.error?.message ?? tar.stderr}`);
  }
}
console.log(`examples: ${examples.map(({ folder }) => folder).join(", ")}`);
