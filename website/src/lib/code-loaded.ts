/** How long code that a page loads after itself may take, a few kilobytes. */
const CODE_LIMIT_MS = 20_000;

/** Waits for that code. A browser that waits for a script cannot be told to
 *  ask for it again. */
export async function codeLoaded<Code>(code: Promise<Code>): Promise<Code> {
  let timer: ReturnType<typeof setTimeout> | undefined;
  const late = new Promise<never>((_, reject) => {
    timer = setTimeout(reject, CODE_LIMIT_MS);
  });
  try {
    return await Promise.race([code, late]);
  } catch {
    throw new Error(
      "the code of this page did not load; reload the page to run the script",
    );
  } finally {
    clearTimeout(timer);
  }
}
