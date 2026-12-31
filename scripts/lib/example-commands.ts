/**
 * How the commands of an `example.json` are read, and what they print. For
 * scripts/test-examples.ts and for the website, which runs them in a browser:
 * nothing of Node here.
 */

/** The words of a command, as a shell without variables or globs reads them. */
export const words = (command: string): string[] =>
  [...command.matchAll(/(?:'[^']*'|"[^"]*"|[^\s'"])+/g)].map(([word]) => word.replace(/'([^']*)'|"([^"]*)"/g, "$1$2"));

/** The lines a program printed, without the two GocciaRunner adds for each script and the blank ones at the end. */
export const linesOf = (text: string): string[] =>
  text
    .replace(/\r\n/g, "\n")
    .replace(/^Running script \(bytecode\): .*\n {2}Lex: .*\n/gm, "")
    .trimEnd()
    .split("\n");
