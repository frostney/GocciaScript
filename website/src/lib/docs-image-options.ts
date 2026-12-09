import type { RemarkImageOptions } from "fumadocs-core/mdx-plugins";

/**
 * How long the docs build waits for an external image before it gives up on
 * reading the image's size. The badges in README.md answer in well under a
 * second normally and have taken 5 to 6 s when their host was slow (#2807).
 */
export const EXTERNAL_IMAGE_TIMEOUT_MS = 10_000;

/**
 * How much of a failure's cause the warning prints. For an error status the
 * plugin puts the whole response body into the cause, and an error page can
 * be thousands of lines, or one line of many kilobytes.
 */
const CAUSE_MAX_LENGTH = 200;

/** The cause's first line, cut at `CAUSE_MAX_LENGTH`, without the punctuation it ends in. */
function causeOf(error: Error): string {
  if (!(error.cause instanceof Error)) return "";
  const firstLine = error.cause.message.split(/\r?\n/, 1)[0] ?? "";
  const text = firstLine.slice(0, CAUSE_MAX_LENGTH).replace(/[\s.:?!]+$/, "");
  if (!text) return "";
  return `: ${text}${firstLine.length > CAUSE_MAX_LENGTH ? "…" : ""}`;
}

/**
 * Prints an image the build could not size, on one line, and lets the build
 * go on. The plugin's message names the image's URL, and its cause says why
 * (refused, timed out, an error status, not an image).
 */
export function warnUnsizedImage(error: Error): void {
  console.warn(
    `${error.message}${causeOf(error)}. The page keeps the image without a width and height.`,
  );
}

/**
 * Options for Fumadocs' image plugin, which reads the size of each external
 * Markdown image at build time so that its `<img>` can carry `width` and
 * `height`: a request to the image's host while the site builds. By default
 * the plugin waits on that request without a limit and fails the build when
 * it fails (#2807); here it waits at most `EXTERNAL_IMAGE_TIMEOUT_MS`, and an
 * image it could not size is rendered without its size and named in the log.
 * The plugin itself skips a failed URL that ends in `.svg` without calling
 * `onError`, so that image is left unsized with no warning. Images in the
 * repository are bundled by the build and need no request.
 */
export const docsImageOptions = {
  external: { timeout: EXTERNAL_IMAGE_TIMEOUT_MS },
  onError: warnUnsizedImage,
} satisfies RemarkImageOptions;
