import type { RemarkImageOptions } from "fumadocs-core/mdx-plugins";

/**
 * How long the docs build waits for an external image before it gives up on
 * reading the image's size. The badges in README.md answer in well under a
 * second normally and have taken 5 to 6 s when their host was slow (#2807).
 */
export const EXTERNAL_IMAGE_TIMEOUT_MS = 10_000;

/**
 * Prints an image the build could not size and lets the build go on. The
 * plugin's message names the image's URL, and its cause says why (refused,
 * timed out, not an image).
 */
export function warnUnsizedImage(error: Error): void {
  const cause =
    error.cause instanceof Error
      ? `: ${error.cause.message.replace(/\.+$/, "")}`
      : "";
  console.warn(
    `${error.message}${cause}. The page keeps the image without a width and height.`,
  );
}

/**
 * Options for Fumadocs' image plugin, which reads each Markdown image's size
 * at build time so the page can carry `width` and `height`. For an external
 * image that means a request to its host while the site builds. By default
 * the plugin waits on that request without a limit and fails the build when
 * it fails (#2807); here it waits at most `EXTERNAL_IMAGE_TIMEOUT_MS`, and an
 * image it could not size is rendered without its size and named in the log.
 * Images in the repository are bundled by the build and need no request.
 */
export const docsImageOptions = {
  external: { timeout: EXTERNAL_IMAGE_TIMEOUT_MS },
  onError: warnUnsizedImage,
} satisfies RemarkImageOptions;
