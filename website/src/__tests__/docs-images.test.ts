import { afterEach, describe, expect, spyOn, test } from "bun:test";
import { readFileSync } from "node:fs";
import { join, resolve } from "node:path";
import { remarkImage } from "fumadocs-core/mdx-plugins";
import { applyMdxPreset } from "fumadocs-mdx/config";
import type { Image, Nodes, Root } from "mdast";
import { fromMarkdown } from "mdast-util-from-markdown";
import {
  EXTERNAL_IMAGE_TIMEOUT_MS,
  warnUnsizedImage,
} from "@/lib/docs-image-options";
import sourceConfig from "../../source.config";

// The website compiles the repository's Markdown during `next build`, and
// Fumadocs' image plugin requests every external image to read its size.
// These tests run that plugin with the options the build gives it, on
// README.md (whose badges are the site's external images), with the network
// replaced, so a host that refuses or never answers is exercised without one
// (#2807).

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
  const entry = plugins.find(
    (plugin) => Array.isArray(plugin) && plugin[0] === remarkImage,
  );
  if (!Array.isArray(entry)) throw new Error("the image plugin is not on");
  return remarkImage(entry[1]) as unknown as Transformer;
}

function readmeTree(): Root {
  return fromMarkdown(readFileSync(README, "utf8"));
}

function externalImages(node: Nodes): Image[] {
  if (node.type === "image") return /^https?:\/\//.test(node.url) ? [node] : [];
  return "children" in node ? node.children.flatMap(externalImages) : [];
}

function sizeOf(image: Image): unknown {
  const props = image.data?.hProperties as Record<string, unknown> | undefined;
  return props && { width: props.width, height: props.height };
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

describe("docs images", () => {
  test("README.md has the external images these tests stand for", () => {
    expect(externalImages(readmeTree()).length).toBeGreaterThan(0);
  });

  test("sizes an external image whose host answers", async () => {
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
    for (const size of sizes)
      expect(size).toEqual({ width: "104", height: "20" });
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
    // The plugin puts the whole response body into the failure's cause: an
    // error page of thousands of lines, one line of many kilobytes, nothing,
    // or text that would move the cursor or drive the terminal of whoever
    // reads the build log.
    const bodies: [status: number, body: string, expected: string][] = [
      [
        404,
        `<!DOCTYPE html>\n${"<p>Not found</p>\n".repeat(5_000)}`,
        "): (404): <!DOCTYPE html>. The build goes on",
      ],
      [500, "x".repeat(100_000), "…. The build goes on"],
      [503, "", "): (503). The build goes on"],
      [404, "Not Found\rInjected", "): (404): Not Found. The build goes on"],
      [
        500,
        "\u001b[2J\u001b]0;title\u0007boom\u2028next",
        "): (500):  [2J ]0;title boom. The build goes on",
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
      const [long, cut, asked] = warn.mock.calls.map((call) => String(call[0]));
      expect(long).toEndWith(
        `${url}: (429): slow down. The build goes on, and the page keeps the image without its size.`,
      );
      expect(cut).toContain(`: ${"x".repeat(199)}😀…. The build goes on`);
      expect(asked).toEndWith(
        "/a.png: Unable to connect. Is the computer able to access the url? The build goes on, and the page keeps the image without its size.",
      );
    } finally {
      warn.mockRestore();
    }
  });

  test("an image whose size cannot be read gives a warning that says it names no image", async () => {
    // The plugin reads `width` and `height` off what its image reader gave
    // it outside the step that adds the URL to an error, so this failure
    // reaches the handler without one, and the handler is not given the
    // image.
    const requested = replaceFetch(
      async () =>
        new Response(
          '<svg xmlns="http://www.w3.org/2000/svg" viewBox="0 0 x 10"></svg>',
          { headers: { "Content-Type": "image/svg+xml" } },
        ),
    );
    const warn = spyOn(console, "warn").mockImplementation(() => {});
    try {
      const tree = readmeTree();
      await (await buildImageStep())(tree, { dirname: REPO_ROOT });

      const images = externalImages(tree);
      expect(requested.length).toBe(images.length);
      const logged = warn.mock.calls.map((call) => String(call[0]));
      expect(logged.length).toBe(images.length);
      for (const line of logged) {
        expect(line).toStartWith(
          "[Remark Image] An image could not be sized, and the error does not name it: ",
        );
        expect(line).toEndWith(
          ". The build goes on, and the page keeps the image without its size.",
        );
      }
    } finally {
      warn.mockRestore();
    }
  });

  test("the time limit is 10 seconds, and the README says so", () => {
    expect(EXTERNAL_IMAGE_TIMEOUT_MS).toBe(10_000);
    expect(
      readFileSync(join(REPO_ROOT, "website/README.md"), "utf8"),
    ).toContain(
      `gives each such request ${EXTERNAL_IMAGE_TIMEOUT_MS / 1_000} seconds`,
    );
  });

  test("a host that never answers is given up on after the time limit", async () => {
    // Every request is cut short at once, but only through the signal the
    // plugin passes: one that never asks for a time limit waits forever and
    // the test times out, as the build used to.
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
        expect(line).toMatch(/[^.]\. The build goes on/);
      }
    } finally {
      warn.mockRestore();
    }
  }, 2_000);
});
