/** The engine side of the Examples page, which a browser loads for a visitor
 *  who presses Run. */

import type { RunHooks } from "@/lib/browser-engine";
import type { ShownExample } from "@/lib/example-folders";
import type { Execute, Files } from "@/lib/example-run";
import { pageRunner, type SandboxEngine } from "@/lib/sandbox-engine";

export { serve } from "@/lib/example-connections";
export { runCommands } from "@/lib/example-run";

/** Longer than a playground's: these programs do more, and the visitor can read
 *  what they do. A download does not count. */
const run = pageRunner(30_000);

/** Settles when the runs asked for so far have ended; null when they have. */
let last: Promise<unknown> | null = null;

/** Runs requests on the page's engine until `signal` aborts. The examples take
 *  turns, so that a chat goes on after another one has run. */
export const executeOn =
  (
    engine: SandboxEngine,
    signal: AbortSignal,
    { onTurn, ...hooks }: RunHooks & { onTurn?: (isMine: boolean) => void },
  ): Execute =>
  async (request) => {
    const before = last;
    const { promise, resolve } = Promise.withResolvers<void>();
    last = promise;
    try {
      if (before) {
        onTurn?.(false);
        await before;
        onTurn?.(true);
      }
      return await run(engine, request, signal, hooks);
    } finally {
      if (last === promise) last = null;
      resolve();
    }
  };

/** What the example's folder holds in the page: the visitor's files and those
 *  the page adds. */
export async function filesInPage(
  { files, pageFilesUrl }: Pick<ShownExample, "files" | "pageFilesUrl">,
  signal: AbortSignal,
): Promise<Files> {
  const own = Object.fromEntries(files.map(({ name, text }) => [name, text]));
  if (!pageFilesUrl) return own;
  const response = await fetch(pageFilesUrl, { signal });
  if (!response.ok)
    throw new Error("the packages of this example did not load");
  return { ...own, ...(await response.json()) };
}
