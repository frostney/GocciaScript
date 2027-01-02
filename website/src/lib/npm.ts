/** The newest version of the npm package `gocciascript`, or `null` when npm
 *  does not say. */
export async function fetchNpmVersion(): Promise<string | null> {
  try {
    const response = await fetch(
      "https://registry.npmjs.org/gocciascript/latest",
      { next: { revalidate: 1800 }, signal: AbortSignal.timeout(5000) },
    );
    if (!response.ok) return null;
    const { version } = (await response.json()) as { version?: unknown };
    return typeof version === "string" ? version : null;
  } catch {
    return null;
  }
}
