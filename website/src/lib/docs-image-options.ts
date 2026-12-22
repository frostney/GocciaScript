import type { RemarkImageOptions } from "fumadocs-core/mdx-plugins";
import type { Image, Nodes, Root } from "mdast";
import { readImageDimensions } from "./image-size";

/**
 * How long the docs build waits for an external image (headers and body read)
 * before it gives up on reading the image's size. The badges in README.md
 * answer in well under a second normally and have taken 5 to 6 s when their
 * host was slow (#2807).
 */
export const EXTERNAL_IMAGE_TIMEOUT_MS = 10_000;

/**
 * Maximum bytes read from an external image response before stopping the
 * stream and reading its header. Standard web image headers (PNG, GIF, WebP,
 * JPEG, SVG) sit within this window, and capping the read keeps an oversized
 * or hostile response from exhausting memory or stalling the build (#2905).
 */
export const MAX_EXTERNAL_IMAGE_BYTES = 512 * 1024;

/**
 * Maximum bytes read from a non-OK response body for the one-line warning's
 * reason: enough for `REASON_MAX_LENGTH` characters of up to four UTF-8 bytes
 * each, without buffering a multi-megabyte error page.
 */
const MAX_ERROR_BODY_BYTES = 4 * 1024;

/**
 * How many characters of a failure's reason the warning prints. For an error
 * status the error body can be thousands of lines, or one line of many
 * kilobytes.
 */
const REASON_MAX_LENGTH = 200;

/**
 * What an error-status failure puts in front of the response status: the
 * image's URL a second time, which would use up most of the reason's length.
 */
const FETCH_PREFIX = /^\[Remark Image\] Failed to fetch \S+ /;

const EXTERNAL_URL_REGEX = /^https?:\/\//i;
const utf8Decoder = new TextDecoder("utf-8");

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
 * go on. For a request or size-read failure, the error's message names the
 * image's URL, and its cause says why (refused, timed out, an error status,
 * unsupported or unreadable dimensions). Any unexpected error without the
 * plugin prefix still logs on one line without failing the build.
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

function abortReason(signal: AbortSignal): Error {
  return signal.reason instanceof Error
    ? signal.reason
    : new Error(String(signal.reason ?? "The operation timed out."));
}

/**
 * Reads at most `maxBytes` from `body`, in at most `maxBytes` reads, while
 * `signal` has not aborted. An abort cancels the stream, which ends a pending
 * read, so a stalled body cannot hang even if its `ReadableStream` ignores
 * `fetch`'s signal. (Racing every read against one promise that settles only
 * on abort kept each read's result alive until the image was done: about
 * 300 MB for a body sent in 1-byte chunks.) The reads are counted as well as
 * the bytes because a body can answer every read with an empty chunk, and
 * such reads can settle one after another without the timer that aborts
 * `signal` ever running.
 */
async function readBoundedBytes(
  body: ReadableStream<Uint8Array> | null,
  maxBytes: number,
  signal: AbortSignal,
): Promise<Uint8Array> {
  if (signal.aborted) throw abortReason(signal);
  if (!body || maxBytes <= 0) return new Uint8Array(0);

  const reader = body.getReader();
  const onAbort = () => {
    void reader.cancel().catch(() => {});
  };
  signal.addEventListener("abort", onAbort, { once: true });

  let buffer = new Uint8Array(Math.min(16_384, maxBytes));
  let total = 0;
  let reads = 0;
  try {
    while (total < maxBytes) {
      if (reads++ >= maxBytes) {
        void reader.cancel().catch(() => {});
        break;
      }
      const step = await reader.read();
      // Checked before `done`: a cancel on abort ends the read as done.
      if (signal.aborted) throw abortReason(signal);
      if (step.done) break;
      const chunk = step.value;
      if (!chunk || chunk.byteLength === 0) continue;
      const take = Math.min(chunk.byteLength, maxBytes - total);
      const required = total + take;
      if (required > buffer.byteLength) {
        let capacity = buffer.byteLength;
        while (capacity < required) {
          capacity = Math.min(capacity * 2, maxBytes);
        }
        const grown = new Uint8Array(capacity);
        grown.set(buffer.subarray(0, total));
        buffer = grown;
      }
      buffer.set(chunk.subarray(0, take), total);
      total = required;
      if (total >= maxBytes) {
        void reader.cancel().catch(() => {});
        break;
      }
    }
  } finally {
    signal.removeEventListener("abort", onAbort);
    try {
      reader.releaseLock();
    } catch {
      // Lock may already be released after cancel.
    }
  }
  return buffer.subarray(0, total);
}

function collectExternalImages(node: Nodes, out: Image[]): void {
  if (node.type === "image") {
    if (EXTERNAL_URL_REGEX.test(node.url)) out.push(node);
    return;
  }
  if ("children" in node) {
    for (const child of node.children) {
      collectExternalImages(child as Nodes, out);
    }
  }
}

async function sizeExternalImage(
  node: Image,
  timeoutMs: number,
  maxBytes: number,
): Promise<void> {
  const url = new URL(node.url);
  const signal = AbortSignal.timeout(timeoutMs);
  const res = await fetch(url, { signal });
  if (!res.ok) {
    const errorBytes = await readBoundedBytes(
      res.body,
      MAX_ERROR_BODY_BYTES,
      signal,
    ).catch(() => new Uint8Array(0));
    const body = utf8Decoder.decode(errorBytes);
    throw new Error(
      `[Remark Image] Failed to fetch ${url} (${res.status}): ${body}`,
    );
  }
  const bytes = await readBoundedBytes(res.body, maxBytes, signal);
  const size = readImageDimensions(bytes);
  if (!size) {
    // A size the image keeps further in (such as a JPEG frame header after
    // large metadata) is not read: say so when the read stopped at the cap.
    throw new Error(
      bytes.byteLength >= maxBytes
        ? `No readable image dimensions in the first ${maxBytes} bytes`
        : "Unsupported or unreadable image dimensions",
    );
  }
  const data = node.data ?? {};
  node.data = data;
  const hProperties = data.hProperties ?? {};
  data.hProperties = hProperties;
  hProperties.src = url.href;
  hProperties.width = String(size.width);
  hProperties.height = String(size.height);
}

export type ExternalImagePluginOptions = {
  timeoutMs?: number;
  maxBytes?: number;
  onError?: (error: Error) => void;
};

/**
 * Remark plugin that reads `width` and `height` for external Markdown images
 * under one time limit (`EXTERNAL_IMAGE_TIMEOUT_MS`) and byte cap
 * (`MAX_EXTERNAL_IMAGE_BYTES`) with a bounded linear-time reader
 * (`readImageDimensions`), replacing Fumadocs' built-in external image fetch
 * whose bundled image-size 2.0.2 reader stalls on crafted answers (#2905).
 */
export function remarkExternalImages({
  timeoutMs = EXTERNAL_IMAGE_TIMEOUT_MS,
  maxBytes = MAX_EXTERNAL_IMAGE_BYTES,
  onError = warnUnsizedImage,
}: ExternalImagePluginOptions = {}) {
  return async (tree: Root): Promise<void> => {
    const images: Image[] = [];
    collectExternalImages(tree, images);
    await Promise.all(
      images.map(async (node) => {
        try {
          await sizeExternalImage(node, timeoutMs, maxBytes);
        } catch (cause) {
          onError(
            new Error(
              `[Remark Image] Failed obtain image size for ${node.url}`,
              {
                cause,
              },
            ),
          );
        }
      }),
    );
  };
}

/**
 * Options for Fumadocs' built-in image plugin. Local repository images stay
 * bundled by Fumadocs (`useImport: true`) without network requests. External
 * image sizing is disabled here (`external: false`) and handled instead by
 * `remarkExternalImages`, which bounds both the request/body read and the
 * dimension parser (#2807, #2905).
 */
export const docsImageOptions = {
  external: false,
  onError: warnUnsizedImage,
} satisfies RemarkImageOptions;
