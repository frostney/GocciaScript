/**
 * Temp-directory helpers shared across the scripts/test-cli*.ts harnesses.
 */

import { randomInt } from "crypto";
import { mkdirSync, rmSync } from "fs";
import { join } from "path";
import { tmpdir } from "os";

const NAME_LETTERS = "bjkqvz";
const NAME_LENGTH = 10;

/**
 * Creates a fresh temp directory under the OS tmpdir for a given prefix.
 *
 * Its random part holds only letters that spell no word and no number.
 * Programs print their paths, and the harnesses check that output for words
 * such as `RAN`; a name from `fs.mkdtempSync` can contain one.
 */
export const mkdtemp = (prefix: string): string => {
  for (;;) {
    const name = Array.from({ length: NAME_LENGTH }, () => NAME_LETTERS[randomInt(NAME_LETTERS.length)]).join("");
    const dir = join(tmpdir(), prefix + name);
    try {
      mkdirSync(dir, { mode: 0o700 });
      return dir;
    } catch (error) {
      if ((error as NodeJS.ErrnoException).code !== "EEXIST") throw error;
    }
  }
};

/**
 * Returns a 0-arg function that calls {@link mkdtemp} with `prefix` each
 * time. Bind once per harness when every block in the file shares the
 * same prefix; use {@link mkdtemp} directly when prefixes differ per call.
 */
export const makeTmpFactory = (prefix: string) => (): string => mkdtemp(prefix);

/** Recursively deletes a directory, ignoring missing paths. */
export const clean = (dir: string): void =>
  rmSync(dir, { recursive: true, force: true });
