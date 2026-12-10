/** Which variable the build's scripts read a GitHub API token from: the
 *  vendoring step's release lookups (`release-lookup.ts`) and the test262
 *  backfill. `scripts/vercel-ignore.sh` keeps the same order in shell. The
 *  pages' own lookups at request time (`src/lib/github.ts`) are not part of
 *  this: they read `GITHUB_TOKEN` only. */

/** In order: `GITHUB_TOKEN` wins when both are set. The site's hosting
 *  project sets `GITHUB_ARTIFACT_TOKEN`. */
export const GITHUB_TOKEN_VARIABLES = [
  "GITHUB_TOKEN",
  "GITHUB_ARTIFACT_TOKEN",
] as const;

export type GithubToken = {
  /** The variable the token came from, for logs. Never log `value`. */
  variable: (typeof GITHUB_TOKEN_VARIABLES)[number];
  value: string;
};

/** The first of `GITHUB_TOKEN_VARIABLES` that is set and not empty, or `null`
 *  when none is. */
export function githubToken(
  env: Record<string, string | undefined> = process.env,
): GithubToken | null {
  for (const variable of GITHUB_TOKEN_VARIABLES) {
    const value = env[variable];
    if (value) return { variable, value };
  }
  return null;
}
