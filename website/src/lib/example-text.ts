// Words and commands of the Examples page that its panels need in the browser.
// It imports no example, so that none is in the page's first JavaScript.

import type { OutputLine, Run } from "../../../scripts/lib/examples";
import { formatBytes } from "./format-memory";

export const FIRST_ON_MACHINE =
  "To run it on your machine, get the folder, then give the commands under its files:";
export const SECOND_TERMINAL =
  "In a second terminal, in the same folder, while it runs:";

/** A command as PowerShell needs it: `curl` alone is a command of its own, and
 *  `npm` alone is a script, which Windows does not allow unless told to. */
export const commandOnWindows = (command: string): string =>
  command.replace(/^curl /, "curl.exe ").replace(/^npm /, "npm.cmd ");

export const outputText = (line: OutputLine): string =>
  typeof line === "string" ? line : line.varies;

/** What a panel says before the first run. `bytes` is what a browser downloads
 *  from this site; a program can take packages from another one. */
export function runsInPage(runs: readonly Run[], bytes = 0): string {
  const hosts = new Set(
    runs.flatMap(
      ({ command }) => command.match(/--allow-net=(\S+)/)?.[1].split(",") ?? [],
    ),
  );
  const packages =
    hosts.size > 0 ? `, and of packages from ${[...hosts].join(" and ")}` : "";
  return bytes > 0
    ? `Runs in this page, after a download of ${formatBytes(bytes)}${packages}`
    : "Runs in this page";
}
