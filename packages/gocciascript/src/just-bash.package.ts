/** The package's own `just-bash` entry, as its other entries import it: from the
 *  package's name, so that a program has one set of workers whichever entries
 *  it uses. `scripts/build.ts` does not bundle it. */
export * from "./just-bash";
