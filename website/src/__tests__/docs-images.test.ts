import { afterEach, describe, expect, spyOn, test } from "bun:test";
import { readFileSync } from "node:fs";
import { join, resolve } from "node:path";
import { remarkImage } from "fumadocs-core/mdx-plugins";
import { applyMdxPreset } from "fumadocs-mdx/config";
import type { Image, Nodes, Root } from "mdast";
import { fromMarkdown } from "mdast-util-from-markdown";
import {
  EXTERNAL_IMAGE_TIMEOUT_MS,
  MAX_EXTERNAL_IMAGE_BYTES,
  remarkExternalImages,
  warnUnsizedImage,
} from "@/lib/docs-image-options";
import { readImageDimensions } from "@/lib/image-size";
import sourceConfig from "../../source.config";

// The website compiles the repository's Markdown during `next build`.
// Fumadocs' image plugin handles local repository images (`external: false`),
// and `remarkExternalImages` sizes external images under a time limit, byte
// cap, and linear-time parser (#2807, #2905). These tests run both configured
// plugins on README.md and synthetic inputs with the network replaced.

const REPO_ROOT = resolve(import.meta.dir, "../../..");
const README = join(REPO_ROOT, "README.md");

type Transformer = (tree: Root, file: { dirname: string }) => Promise<void>;

async function buildImageStep(): Promise<Transformer> {
  const options = sourceConfig.mdxOptions;
  if (!options || typeof options === "function") {
    throw new Error("source.config.ts sets no MDX options object");
  }
  const preset = await applyMdxPreset(options)("bundler");
  const plugins = preset.remarkPlugins;
  if (!Array.isArray(plugins)) throw new Error("no remark plugin list");

  const remarkImageEntry = plugins.find(
    (plugin) => Array.isArray(plugin) && plugin[0] === remarkImage,
  );
  if (!Array.isArray(remarkImageEntry)) {
    throw new Error("Fumadocs' remarkImage plugin is not on");
  }
  const externalEntry = plugins.find(
    (plugin) =>
      plugin === remarkExternalImages ||
      (Array.isArray(plugin) && plugin[0] === remarkExternalImages),
  );
  if (!externalEntry) {
    throw new Error("remarkExternalImages plugin is not on");
  }

  const localStep = remarkImage(remarkImageEntry[1]) as unknown as Transformer;
  const externalStep = (Array.isArray(externalEntry)
    ? remarkExternalImages(externalEntry[1])
    : remarkExternalImages()) as unknown as Transformer;

  return async (tree, file) => {
    await localStep(tree, file);
    await externalStep(tree, file);
  };
}

function readmeTree(): Root {
  return fromMarkdown(readFileSync(README, "utf8"));
}

function externalImages(node: Nodes): Image[] {
  if (node.type === "image")
    return /^https?:\/\//i.test(node.url) ? [node] : [];
  return "children" in node ? node.children.flatMap(externalImages) : [];
}

function sizeOf(image: Image): unknown {
  const props = image.data?.hProperties as Record<string, unknown> | undefined;
  return props && { width: props.width, height: props.height };
}

function writeAscii(target: Uint8Array, offset: number, text: string): void {
  for (let i = 0; i < text.length; i++) {
    target[offset + i] = text.charCodeAt(i);
  }
}

function makePng(
  width: number,
  height: number,
  extraBytes = 0,
): Uint8Array<ArrayBuffer> {
  const buf = new Uint8Array(24 + extraBytes);
  buf.set([0x89, 0x50, 0x4e, 0x47, 0x0d, 0x0a, 0x1a, 0x0a], 0);
  const view = new DataView(buf.buffer);
  view.setUint32(8, 13, false);
  writeAscii(buf, 12, "IHDR");
  view.setUint32(16, width, false);
  view.setUint32(20, height, false);
  return buf;
}

function makeCgbiPng(width: number, height: number): Uint8Array {
  const buf = new Uint8Array(40);
  buf.set([0x89, 0x50, 0x4e, 0x47, 0x0d, 0x0a, 0x1a, 0x0a], 0);
  const view = new DataView(buf.buffer);
  view.setUint32(8, 4, false);
  writeAscii(buf, 12, "CgBI");
  view.setUint32(24, 13, false);
  writeAscii(buf, 28, "IHDR");
  view.setUint32(32, width, false);
  view.setUint32(36, height, false);
  return buf;
}

function makeGif(
  width: number,
  height: number,
  version: "87a" | "89a" = "89a",
): Uint8Array {
  const buf = new Uint8Array(10);
  writeAscii(buf, 0, `GIF${version}`);
  const view = new DataView(buf.buffer);
  view.setUint16(6, width, true);
  view.setUint16(8, height, true);
  return buf;
}

function makeJpeg(width: number, height: number): Uint8Array {
  // SOI + APP0 (length 4) + fill 0xFF + SOF0 (length 7 + width/height)
  const buf = new Uint8Array(20);
  const view = new DataView(buf.buffer);
  buf[0] = 0xff;
  buf[1] = 0xd8;
  buf[2] = 0xff;
  buf[3] = 0xe0;
  view.setUint16(4, 4, false); // APP0 total length 4 (2 len + 2 data)
  buf[8] = 0xff;
  buf[9] = 0xff; // fill byte
  buf[10] = 0xc0; // SOF0
  view.setUint16(11, 7, false);
  buf[13] = 8; // precision
  view.setUint16(14, height, false);
  view.setUint16(16, width, false);
  return buf;
}

function makeWebpLossy(width: number, height: number): Uint8Array {
  const buf = new Uint8Array(30);
  const view = new DataView(buf.buffer);
  writeAscii(buf, 0, "RIFF");
  view.setUint32(4, 22, true);
  writeAscii(buf, 8, "WEBP");
  writeAscii(buf, 12, "VP8 ");
  view.setUint32(16, 10, true);
  buf[20] = 0x00; // keyframe
  buf[23] = 0x9d;
  buf[24] = 0x01;
  buf[25] = 0x2a;
  view.setUint16(26, width, true);
  view.setUint16(28, height, true);
  return buf;
}

function makeWebpLossless(width: number, height: number): Uint8Array {
  const buf = new Uint8Array(25);
  const view = new DataView(buf.buffer);
  writeAscii(buf, 0, "RIFF");
  view.setUint32(4, 17, true);
  writeAscii(buf, 8, "WEBP");
  writeAscii(buf, 12, "VP8L");
  view.setUint32(16, 5, true);
  buf[20] = 0x2f;
  const bits = ((width - 1) & 0x3fff) | (((height - 1) & 0x3fff) << 14);
  view.setUint32(21, bits >>> 0, true);
  return buf;
}

function makeWebpExtended(
  width: number,
  height: number,
  flags = 0x00,
): Uint8Array {
  // Include a leading unknown chunk to verify chunk walking advances past it.
  const buf = new Uint8Array(40);
  const view = new DataView(buf.buffer);
  writeAscii(buf, 0, "RIFF");
  view.setUint32(4, 32, true);
  writeAscii(buf, 8, "WEBP");
  writeAscii(buf, 12, "JUNK");
  view.setUint32(16, 1, true); // odd size -> padded to 2 bytes (total 10 bytes)
  writeAscii(buf, 22, "VP8X");
  view.setUint32(26, 10, true);
  buf[30] = flags;
  const w = width - 1;
  const h = height - 1;
  buf[34] = w & 0xff;
  buf[35] = (w >> 8) & 0xff;
  buf[36] = (w >> 16) & 0xff;
  buf[37] = h & 0xff;
  buf[38] = (h >> 8) & 0xff;
  buf[39] = (h >> 16) & 0xff;
  return buf;
}

function makeHeifZeroIspe(): Uint8Array<ArrayBuffer> {
  const u = new Uint8Array(64);
  const v = new DataView(u.buffer);
  v.setUint32(0, 16);
  writeAscii(u, 4, "ftyp");
  writeAscii(u, 8, "avif");
  v.setUint32(16, 48);
  writeAscii(u, 20, "meta");
  v.setUint32(28, 36);
  writeAscii(u, 32, "iprp");
  v.setUint32(36, 28);
  writeAscii(u, 40, "ipco");
  v.setUint32(44, 0);
  writeAscii(u, 48, "ispe");
  return u;
}

function makeJxlZeroJxlp(): Uint8Array<ArrayBuffer> {
  const u = new Uint8Array(44);
  const v = new DataView(u.buffer);
  v.setUint32(0, 12);
  writeAscii(u, 4, "JXL ");
  v.setUint32(12, 16);
  writeAscii(u, 16, "ftyp");
  writeAscii(u, 20, "jxl ");
  v.setUint32(28, 0);
  writeAscii(u, 32, "jxlp");
  return u;
}

const realFetch = globalThis.fetch;
const realTimeout = AbortSignal.timeout;
afterEach(() => {
  globalThis.fetch = realFetch;
  AbortSignal.timeout = realTimeout;
});

function replaceFetch(
  answer: (url: string, init?: RequestInit) => Promise<Response>,
): string[] {
  const requested: string[] = [];
  globalThis.fetch = ((input: string | URL | Request, init?: RequestInit) => {
    requested.push(String(input));
    return answer(String(input), init);
  }) as typeof fetch;
  return requested;
}

describe("image-size reader", () => {
  test("reads SVG, PNG, GIF, JPEG, and WebP dimensions", () => {
    expect(
      readImageDimensions(
        new TextEncoder().encode(
          '<?xml version="1.0"?><!-- banner --><!DOCTYPE svg [<!ENTITY x ">">]><svg xmlns="http://www.w3.org/2000/svg" stroke-width="2" aria-label="a > b" width="150" height="20"></svg>',
        ),
      ),
    ).toEqual({ width: 150, height: 20 });
    expect(
      readImageDimensions(
        new TextEncoder().encode(
          '<svg:svg xmlns:svg="http://www.w3.org/2000/svg" viewBox="0, 0, 200, 100"/>',
        ),
      ),
    ).toEqual({ width: 200, height: 100 });
    expect(
      readImageDimensions(
        new TextEncoder().encode(
          '<svg xmlns="http://www.w3.org/2000/svg" width="2in" viewBox="0 0 100 50"></svg>',
        ),
      ),
    ).toEqual({ width: 192, height: 96 });
    // A length's exponent counts, and a number may end in its decimal point,
    // as Fumadocs' bundled reader read them.
    expect(
      readImageDimensions(
        new TextEncoder().encode('<svg width="1e2" height="2.5E+1px"/>'),
      ),
    ).toEqual({ width: 100, height: 25 });
    expect(
      readImageDimensions(
        new TextEncoder().encode('<svg width="10." height="20"/>'),
      ),
    ).toEqual({ width: 10, height: 20 });
    // A pica is 16 px, as CSS has it; Fumadocs' bundled reader took 1/9 px.
    expect(
      readImageDimensions(
        new TextEncoder().encode('<svg width="1pc" height="2pc"/>'),
      ),
    ).toEqual({ width: 16, height: 32 });
    // A comment or processing instruction in a doctype's internal subset is
    // skipped whole, quotes and brackets in its text included.
    expect(
      readImageDimensions(
        new TextEncoder().encode(
          `<!DOCTYPE svg [ <!-- it's ] --> <?pi " ?> <!ENTITY x "a"> ]><svg width="10" height="20"/>`,
        ),
      ),
    ).toEqual({ width: 10, height: 20 });
    expect(readImageDimensions(makePng(320, 180))).toEqual({
      width: 320,
      height: 180,
    });
    expect(readImageDimensions(makeCgbiPng(64, 48))).toEqual({
      width: 64,
      height: 48,
    });
    expect(readImageDimensions(makeGif(88, 31, "87a"))).toEqual({
      width: 88,
      height: 31,
    });
    expect(readImageDimensions(makeGif(120, 60, "89a"))).toEqual({
      width: 120,
      height: 60,
    });
    expect(readImageDimensions(makeJpeg(640, 480))).toEqual({
      width: 640,
      height: 480,
    });
    expect(readImageDimensions(makeWebpLossy(400, 300))).toEqual({
      width: 400,
      height: 300,
    });
    expect(readImageDimensions(makeWebpLossless(512, 256))).toEqual({
      width: 512,
      height: 256,
    });
    expect(readImageDimensions(makeWebpExtended(1920, 1080))).toEqual({
      width: 1920,
      height: 1080,
    });
    // Readers ignore VP8X's reserved flag bits (RFC 9649, section 2.7).
    expect(readImageDimensions(makeWebpExtended(64, 32, 0xc1))).toEqual({
      width: 64,
      height: 32,
    });
  });

  test("rejects zero-dimension, percentage, truncated, and non-image inputs without looping", () => {
    expect(readImageDimensions(new Uint8Array(0))).toBeUndefined();
    expect(readImageDimensions(makePng(0, 10))).toBeUndefined();
    expect(readImageDimensions(makeGif(10, 0))).toBeUndefined();
    expect(
      readImageDimensions(
        new TextEncoder().encode(
          '<svg xmlns="http://www.w3.org/2000/svg" width="100%" height="20"></svg>',
        ),
      ),
    ).toBeUndefined();
    expect(
      readImageDimensions(
        new TextEncoder().encode(
          "<html><body><svg width='10' height='10'/></body></html>",
        ),
      ),
    ).toBeUndefined();
    // JPEG with malformed segment length 0 or 1 must reject instead of scanning further
    expect(
      readImageDimensions(
        new Uint8Array([
          0xff, 0xd8, 0xff, 0xe0, 0x00, 0x00, 0xff, 0xc0, 0x00, 0x07, 0x08,
          0x00, 0x10, 0x00, 0x20,
        ]),
      ),
    ).toBeUndefined();
    expect(
      readImageDimensions(
        new Uint8Array([
          0xff, 0xd8, 0xff, 0xe0, 0x00, 0x01, 0xff, 0xc0, 0x00, 0x07, 0x08,
          0x00, 0x10, 0x00, 0x20,
        ]),
      ),
    ).toBeUndefined();
  });
});

describe("docs images", () => {
  test("README.md has the external images these tests stand for", () => {
    expect(externalImages(readmeTree()).length).toBeGreaterThan(0);
  });

  test("sizes external SVG and PNG images when their host answers", async () => {
    const svg =
      '<svg xmlns="http://www.w3.org/2000/svg" width="104" height="20"></svg>';
    replaceFetch(
      async () =>
        new Response(svg, { headers: { "Content-Type": "image/svg+xml" } }),
    );
    const tree = readmeTree();
    await (await buildImageStep())(tree, { dirname: REPO_ROOT });

    const sizes = externalImages(tree).map(sizeOf);
    expect(sizes.length).toBeGreaterThan(0);
    for (const size of sizes) {
      expect(size).toEqual({ width: "104", height: "20" });
    }

    replaceFetch(
      async () =>
        new Response(makePng(240, 80), {
          headers: { "Content-Type": "image/png" },
        }),
    );
    const pngTree = fromMarkdown("![shot](https://img.example/shot.png)\n");
    await (await buildImageStep())(pngTree, { dirname: REPO_ROOT });
    expect(externalImages(pngTree).map(sizeOf)).toEqual([
      { width: "240", height: "80" },
    ]);
  });

  test("local repository images stay bundled by Fumadocs without any network request", async () => {
    const requested = replaceFetch(() =>
      Promise.reject(new Error("local image must not trigger fetch")),
    );
    const tree = fromMarkdown(
      "![local](./docs/assets/issue-858/performance-before.png)\n",
    );
    await (await buildImageStep())(tree, { dirname: REPO_ROOT });

    expect(requested).toEqual([]);
    expect(tree.children[0]?.type).toBe("mdxjsEsm");
  });

  test("a refused image host does not fail the build, and the log names each image", async () => {
    const requested = replaceFetch(() =>
      Promise.reject(new Error("Proxy refused to open a tunnel: 503")),
    );
    const warn = spyOn(console, "warn").mockImplementation(() => {});
    try {
      const tree = readmeTree();
      await (await buildImageStep())(tree, { dirname: REPO_ROOT });

      const images = externalImages(tree);
      expect(requested.length).toBe(images.length);
      for (const image of images) expect(sizeOf(image)).toBeUndefined();
      const logged = warn.mock.calls.map((call) => String(call[0]));
      for (const image of images) {
        expect(logged.some((line) => line.includes(image.url))).toBe(true);
      }
      expect(logged.every((line) => line.includes("refused"))).toBe(true);
    } finally {
      warn.mockRestore();
    }
  });

  test("an error answer from the host is one short warning line, whatever its body", async () => {
    const bodies: [status: number, body: string, expected: string][] = [
      [
        404,
        `<!DOCTYPE html>\n${"<p>Not found</p>\n".repeat(5_000)}`,
        ": (404): <!DOCTYPE html>. The build goes on",
      ],
      [500, "x".repeat(100_000), "…. The build goes on"],
      [503, "", ": (503). The build goes on"],
      [404, "Not Found\rInjected", ": (404): Not Found. The build goes on"],
      [
        500,
        "\u001b[2J\u001b]0;title\u0007boom\u2028next",
        ": (500):  [2J ]0;title boom. The build goes on",
      ],
    ];
    for (const [status, body, expected] of bodies) {
      const requested = replaceFetch(
        async () => new Response(body, { status }),
      );
      const warn = spyOn(console, "warn").mockImplementation(() => {});
      try {
        const tree = readmeTree();
        const urls = externalImages(tree).map((image) => image.url);
        await (await buildImageStep())(tree, { dirname: REPO_ROOT });

        const images = externalImages(tree);
        expect(images.map((image) => image.url)).toEqual(urls);
        expect(requested.length).toBe(urls.length);
        for (const image of images) expect(sizeOf(image)).toBeUndefined();
        const logged = warn.mock.calls.map((call) => String(call[0]));
        expect(logged.length).toBe(urls.length);
        for (const url of urls) {
          expect(logged.some((line) => line.includes(url))).toBe(true);
        }
        for (const line of logged) {
          expect(line).not.toMatch(/[\p{Cc}\u2028\u2029]/u);
          expect(line.length).toBeLessThan(1_000);
          expect(line).toContain(expected);
        }
      } finally {
        warn.mockRestore();
      }
    }
  });

  test("the warning keeps the status after a long URL, never half a character, and a reason's question mark", () => {
    const url = `https://example.com/${"a".repeat(300)}.png`;
    const warn = spyOn(console, "warn").mockImplementation(() => {});
    try {
      warnUnsizedImage(
        new Error(`[Remark Image] Failed obtain image size for ${url}`, {
          cause: new Error(
            `[Remark Image] Failed to fetch ${url} (429): slow down`,
          ),
        }),
      );
      warnUnsizedImage(
        new Error("[Remark Image] Failed obtain image size for /a.png", {
          cause: new Error(`${"x".repeat(199)}${"😀".repeat(5)}`),
        }),
      );
      warnUnsizedImage(
        new Error("[Remark Image] Failed obtain image size for /a.png", {
          cause: new Error(
            "Unable to connect. Is the computer able to access the url?",
          ),
        }),
      );
      warnUnsizedImage(new Error("unexpected parser failure"));
      const [long, cut, asked, unnamed] = warn.mock.calls.map((call) =>
        String(call[0]),
      );
      expect(long).toEndWith(
        `${url}: (429): slow down. The build goes on, and the page keeps the image without its size.`,
      );
      expect(cut).toContain(`: ${"x".repeat(199)}😀…. The build goes on`);
      expect(asked).toEndWith(
        "/a.png: Unable to connect. Is the computer able to access the url? The build goes on, and the page keeps the image without its size.",
      );
      expect(unnamed).toBe(
        "[Remark Image] An image could not be sized, and the error does not name it: unexpected parser failure. The build goes on, and the page keeps the image without its size.",
      );
    } finally {
      warn.mockRestore();
    }
  });

  test("an unreadable image or a failing .svg URL logs a warning naming the image", async () => {
    const requested = replaceFetch(
      async () =>
        new Response(
          '<svg xmlns="http://www.w3.org/2000/svg" viewBox="0 0 x 10"></svg>',
          { headers: { "Content-Type": "image/svg+xml" } },
        ),
    );
    const warn = spyOn(console, "warn").mockImplementation(() => {});
    try {
      const tree = fromMarkdown(
        "![a](https://img.example/a.svg)\n![b](https://img.example/b.png)\n",
      );
      await (await buildImageStep())(tree, { dirname: REPO_ROOT });

      const images = externalImages(tree);
      expect(requested.length).toBe(images.length);
      for (const image of images) expect(sizeOf(image)).toBeUndefined();
      const logged = warn.mock.calls.map((call) => String(call[0]));
      expect(logged.length).toBe(images.length);
      for (const image of images) {
        expect(
          logged.some(
            (line) =>
              line.startsWith(
                `[Remark Image] Failed obtain image size for ${image.url}`,
              ) &&
              line.endsWith(
                ". The build goes on, and the page keeps the image without its size.",
              ),
          ),
        ).toBe(true);
      }
    } finally {
      warn.mockRestore();
    }
  });

  test("crafted stall payloads (ICNS, HEIF, JXL, quadratic JPEG, quadratic TIFF) do not stall and name the image", async () => {
    const jpgQuad = new Uint8Array(2 * 1024 * 1024);
    jpgQuad[0] = 0xff;
    jpgQuad[1] = 0xd8;
    jpgQuad[2] = 0xff;
    jpgQuad[3] = 0xe0;
    for (let i = 4; i < jpgQuad.length; i += 2) {
      jpgQuad[i] = 0x00;
      jpgQuad[i + 1] = 0x04;
    }
    const tiffQuad = new Uint8Array(2 * 1024 * 1024);
    tiffQuad.set([0x49, 0x49, 0x2a, 0x00, 8, 0, 0, 0], 0);
    for (let i = 10; i < tiffQuad.length; i += 12) tiffQuad[i] = 1;

    const payloads: [name: string, bytes: Uint8Array<ArrayBuffer>][] = [
      // Issue #2905: "icns", file length 16, entry "ic07", entry length 0
      [
        "icns-zero-entry",
        new Uint8Array([
          0x69, 0x63, 0x6e, 0x73, 0, 0, 0, 16, 0x69, 0x63, 0x30, 0x37, 0, 0, 0,
          0,
        ]),
      ],
      ["heif-zero-ispe", makeHeifZeroIspe()],
      ["jxl-zero-jxlp", makeJxlZeroJxlp()],
      ["jpg-quadratic", jpgQuad],
      ["tiff-quadratic", tiffQuad],
    ];

    for (const [name, bytes] of payloads) {
      const url = `https://img.example/${name}.png`;
      replaceFetch(async () => new Response(bytes));
      const warn = spyOn(console, "warn").mockImplementation(() => {});
      try {
        const tree = fromMarkdown(`![${name}](${url})\n`);
        await (await buildImageStep())(tree, { dirname: REPO_ROOT });

        const images = externalImages(tree);
        expect(images.length).toBe(1);
        expect(sizeOf(images[0])).toBeUndefined();
        const logged = warn.mock.calls.map((call) => String(call[0]));
        expect(logged.length).toBe(1);
        expect(logged[0]).toContain(url);
        // The cause says whether the read stopped at the cap.
        expect(logged[0]).toContain(
          bytes.byteLength > MAX_EXTERNAL_IMAGE_BYTES
            ? `: No readable image dimensions in the first ${MAX_EXTERNAL_IMAGE_BYTES} bytes.`
            : ": Unsupported or unreadable image dimensions.",
        );
        expect(logged[0]).toEndWith(
          ". The build goes on, and the page keeps the image without its size.",
        );
      } finally {
        warn.mockRestore();
      }
    }
  }, 5_000);

  test("caps response bytes without buffering unbounded streams and handles 1-byte chunks", async () => {
    // 1. Oversized stream with valid PNG header stops at MAX_EXTERNAL_IMAGE_BYTES and still sizes it.
    let bytesDelivered = 0;
    let cancelled = false;
    const pngHeader = makePng(128, 64);
    replaceFetch(async () => {
      const chunk = new Uint8Array(64 * 1024);
      let first = true;
      const body = new ReadableStream<Uint8Array>({
        pull(controller) {
          if (first) {
            first = false;
            bytesDelivered += pngHeader.byteLength;
            controller.enqueue(pngHeader);
            return;
          }
          bytesDelivered += chunk.byteLength;
          controller.enqueue(chunk);
        },
        cancel() {
          cancelled = true;
        },
      });
      return new Response(body, { headers: { "Content-Type": "image/png" } });
    });
    const pngTree = fromMarkdown("![big](https://img.example/big.png)\n");
    await (await buildImageStep())(pngTree, { dirname: REPO_ROOT });
    expect(externalImages(pngTree).map(sizeOf)).toEqual([
      { width: "128", height: "64" },
    ]);
    expect(cancelled).toBe(true);
    // ReadableStream's default highWaterMark of 1 can prefetch one chunk before cancel.
    expect(bytesDelivered).toBeLessThanOrEqual(
      MAX_EXTERNAL_IMAGE_BYTES + 2 * 64 * 1024,
    );

    // 2. Oversized 500 error stream stops after the small error-body cap and cancels the stream.
    let errorBytesDelivered = 0;
    let errorCancelled = false;
    replaceFetch(async () => {
      const chunk = new Uint8Array(1024).fill(0x78); // "x"
      const body = new ReadableStream<Uint8Array>({
        pull(controller) {
          errorBytesDelivered += chunk.byteLength;
          controller.enqueue(chunk);
        },
        cancel() {
          errorCancelled = true;
        },
      });
      return new Response(body, { status: 500 });
    });
    const errorWarn = spyOn(console, "warn").mockImplementation(() => {});
    try {
      const errTree = fromMarkdown("![err](https://img.example/err.png)\n");
      await (await buildImageStep())(errTree, { dirname: REPO_ROOT });
      expect(sizeOf(externalImages(errTree)[0])).toBeUndefined();
      expect(errorCancelled).toBe(true);
      expect(errorBytesDelivered).toBeLessThanOrEqual(8 * 1024);
      expect(errorWarn.mock.calls.length).toBe(1);
      expect(String(errorWarn.mock.calls[0][0])).toContain(
        "https://img.example/err.png",
      );
    } finally {
      errorWarn.mockRestore();
    }

    // 3. "<svg " and spaces without end, in 1-byte chunks, stop at the cap.
    const url = "https://img.example/chunked-svg.svg";
    let sent = 0;
    let chunkedCancelled = false;
    replaceFetch(async () => {
      const prefix = new TextEncoder().encode("<svg ");
      const body = new ReadableStream<Uint8Array>({
        pull(controller) {
          if (sent === 0) {
            controller.enqueue(prefix);
            sent = prefix.byteLength;
            return;
          }
          controller.enqueue(new Uint8Array([0x20]));
          sent++;
        },
        cancel() {
          chunkedCancelled = true;
        },
      });
      return new Response(body, {
        headers: { "Content-Type": "image/svg+xml" },
      });
    });
    const warn = spyOn(console, "warn").mockImplementation(() => {});
    try {
      const tree = fromMarkdown(`![chunked](${url})\n`);
      await (await buildImageStep())(tree, { dirname: REPO_ROOT });
      expect(sizeOf(externalImages(tree)[0])).toBeUndefined();
      expect(chunkedCancelled).toBe(true);
      expect(sent).toBeLessThanOrEqual(MAX_EXTERNAL_IMAGE_BYTES + 2);
      const logged = warn.mock.calls.map((call) => String(call[0]));
      expect(logged.length).toBe(1);
      expect(logged[0]).toContain(url);
      expect(logged[0]).toContain(
        `No readable image dimensions in the first ${MAX_EXTERNAL_IMAGE_BYTES} bytes`,
      );
    } finally {
      warn.mockRestore();
    }
  }, 5_000);

  test("reading bodies sent in 1-byte chunks leaves no chunk on the heap once they end", async () => {
    // Racing every read against one promise that settled only on abort kept
    // each read's result until its image was done: about 300 MB an image.
    replaceFetch(async () => {
      const body = new ReadableStream<Uint8Array>({
        pull(controller) {
          controller.enqueue(new Uint8Array([0x20]));
        },
      });
      return new Response(body);
    });
    const warn = spyOn(console, "warn").mockImplementation(() => {});
    try {
      const markdown = [0, 1, 2, 3]
        .map((i) => `![chunks](https://img.example/chunks-${i}.svg)`)
        .join("\n\n");
      Bun.gc(true);
      const before = process.memoryUsage().heapUsed;
      const tree = fromMarkdown(markdown);
      await remarkExternalImages()(tree);
      Bun.gc(true);
      const kept = process.memoryUsage().heapUsed - before;
      expect(warn.mock.calls.length).toBe(4);
      expect(kept).toBeLessThan(64 * 1024 * 1024);
    } finally {
      warn.mockRestore();
    }
  }, 10_000);

  test("a body of empty chunks ends at the read cap, not at the time limit", async () => {
    const maxBytes = 64;
    let reads = 0;
    let cancelled = false;
    replaceFetch(async () => {
      const body = new ReadableStream<Uint8Array>({
        async pull(controller) {
          reads++;
          await new Promise((resolve) => setTimeout(resolve, 0));
          controller.enqueue(new Uint8Array(0));
        },
        cancel() {
          cancelled = true;
        },
      });
      return new Response(body);
    });
    const warn = spyOn(console, "warn").mockImplementation(() => {});
    try {
      const url = "https://img.example/empty-chunks.svg";
      const tree = fromMarkdown(`![empty](${url})\n`);
      await remarkExternalImages({ maxBytes, timeoutMs: 60_000 })(tree);
      expect(sizeOf(externalImages(tree)[0])).toBeUndefined();
      expect(reads).toBeLessThanOrEqual(maxBytes + 2);
      expect(cancelled).toBe(true);
      expect(String(warn.mock.calls[0]?.[0])).toContain(url);
    } finally {
      warn.mockRestore();
    }
  }, 2_000);

  test("the time limit is 10 seconds, the read cap is 512 KiB, and the README says so", () => {
    expect(EXTERNAL_IMAGE_TIMEOUT_MS).toBe(10_000);
    expect(MAX_EXTERNAL_IMAGE_BYTES).toBe(512 * 1024);
    const readme = readFileSync(join(REPO_ROOT, "website/README.md"), "utf8");
    expect(readme).toContain(
      `gives each such request ${EXTERNAL_IMAGE_TIMEOUT_MS / 1_000} seconds`,
    );
    expect(readme).toContain(`${MAX_EXTERNAL_IMAGE_BYTES / 1024} KiB`);
  });

  test("a host that never answers headers is given up on after the time limit", async () => {
    const limits: number[] = [];
    AbortSignal.timeout = (ms: number) => {
      limits.push(ms);
      return realTimeout.call(AbortSignal, 0);
    };
    const requested = replaceFetch(
      (_url, init) =>
        new Promise((_resolve, reject) => {
          init?.signal?.addEventListener("abort", () =>
            reject(init.signal?.reason),
          );
        }),
    );
    const warn = spyOn(console, "warn").mockImplementation(() => {});
    try {
      const tree = readmeTree();
      await (await buildImageStep())(tree, { dirname: REPO_ROOT });

      const images = externalImages(tree);
      expect(requested.length).toBe(images.length);
      expect(limits).toEqual(images.map(() => EXTERNAL_IMAGE_TIMEOUT_MS));
      for (const image of images) expect(sizeOf(image)).toBeUndefined();
      const logged = warn.mock.calls.map((call) => String(call[0]));
      expect(logged.length).toBe(images.length);
      for (const image of images) {
        expect(logged.some((line) => line.includes(image.url))).toBe(true);
      }
      // the reason's own full stop is not doubled by the warning's
      for (const line of logged) {
        expect(line).toMatch(/timed out/i);
        expect(line).toMatch(/[^.]\. The build goes on/);
      }
    } finally {
      warn.mockRestore();
    }
  }, 2_000);

  test("a host that sends headers and stalls the body is given up on after the time limit", async () => {
    const limits: number[] = [];
    AbortSignal.timeout = (ms: number) => {
      limits.push(ms);
      return realTimeout.call(AbortSignal, 20);
    };
    let cancelled = 0;
    const requested = replaceFetch(async () => {
      const body = new ReadableStream<Uint8Array>({
        start() {
          // Never enqueues or closes, and ignores fetch's signal on purpose.
        },
        cancel() {
          cancelled++;
        },
      });
      return new Response(body, { headers: { "Content-Type": "image/png" } });
    });
    const warn = spyOn(console, "warn").mockImplementation(() => {});
    try {
      const tree = readmeTree();
      await (await buildImageStep())(tree, { dirname: REPO_ROOT });

      const images = externalImages(tree);
      expect(requested.length).toBe(images.length);
      expect(limits).toEqual(images.map(() => EXTERNAL_IMAGE_TIMEOUT_MS));
      expect(cancelled).toBe(images.length);
      for (const image of images) expect(sizeOf(image)).toBeUndefined();
      const logged = warn.mock.calls.map((call) => String(call[0]));
      expect(logged.length).toBe(images.length);
      for (const image of images) {
        expect(logged.some((line) => line.includes(image.url))).toBe(true);
      }
      for (const line of logged) {
        expect(line).toMatch(/timed out/i);
        expect(line).toMatch(/[^.]\. The build goes on/);
      }
    } finally {
      warn.mockRestore();
    }
  }, 2_000);
});
