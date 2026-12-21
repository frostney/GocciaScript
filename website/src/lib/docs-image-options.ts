import type { RemarkImageOptions } from "fumadocs-core/mdx-plugins";

/**
 * How long the docs build waits for an external image before it gives up on
 * reading the image's size. The badges in README.md answer in well under a
 * second normally and have taken 5 to 6 s when their host was slow (#2807).
 */
export const EXTERNAL_IMAGE_TIMEOUT_MS = 10_000;

/**
 * How many characters of a failure's reason the warning prints. For an error
 * status the plugin puts the whole response body into the reason, and an
 * error page can be thousands of lines, or one line of many kilobytes.
 */
const REASON_MAX_LENGTH = 200;

/**
 * What the plugin puts in front of an error status: the image's URL a second
 * time, which would use up most of the reason's length.
 */
const FETCH_PREFIX = /^\[Remark Image\] Failed to fetch \S+ /;

/**
 * One line of at most `max` characters for the build log: the text up to its
 * first line break, each control character as a space, without the white
 * space, full stops and colons it ends in. A host's answer must not move the
 * cursor of whoever reads the log, or send their terminal an escape sequence.
 * `…` marks a cut.
 */
function oneLine(text: string, max: number): string {
  const first = text.split(/[\r\n\v\f\u0085\u2028\u2029]/, 1)[0] ?? "";
  const characters = Array.from(first.replace(/\p{Cc}/gu, " "));
  const kept = characters
    .slice(0, max)
    .join("")
    .replace(/[\s.:]+$/, "");
  return kept && characters.length > max ? `${kept}…` : kept;
}

/** Why the image could not be requested or read, when the error says. */
function causeOf(error: Error): string {
  if (!(error.cause instanceof Error)) return "";
  const reason = oneLine(
    error.cause.message.replace(FETCH_PREFIX, ""),
    REASON_MAX_LENGTH,
  );
  return reason ? `: ${reason}` : "";
}

/**
 * Prints an image the build could not size, on one line, and lets the build
 * go on. For a request that failed, the plugin's message names the image's
 * URL, and its cause says why (refused, timed out, an error status, not an
 * image). An error from further on in the plugin names no image: a host that
 * answers with an image whose size cannot be read from it ends there, and
 * the handler is not given the image, so the warning says that much.
 */
export function warnUnsizedImage(error: Error): void {
  const what = error.message.startsWith("[Remark Image]")
    ? error.message
    : `[Remark Image] An image could not be sized, and the error does not name it: ${oneLine(error.message, REASON_MAX_LENGTH)}`;
  const line = `${what}${causeOf(error)}`;
  console.warn(
    `${line}${/[?!]$/.test(line) ? "" : "."} The build goes on, and the page keeps the image without its size.`,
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
