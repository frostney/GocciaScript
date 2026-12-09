import { afterEach, describe, expect, spyOn, test } from "bun:test";
import { readFileSync } from "node:fs";
import { join, resolve } from "node:path";
import { remarkImage } from "fumadocs-core/mdx-plugins";
import { applyMdxPreset } from "fumadocs-mdx/config";
import type { Image, Nodes, Root } from "mdast";
import { fromMarkdown } from "mdast-util-from-markdown";
import { EXTERNAL_IMAGE_TIMEOUT_MS } from "@/lib/docs-image-options";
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
    // error page of thousands of lines, one line of many kilobytes, or nothing.
    const bodies: [status: number, body: string, expected: string][] = [
      [404, `<!DOCTYPE html>\n${"<p>Not found</p>\n".repeat(5_000)}`, "(404)"],
      [500, "x".repeat(100_000), "…. The page keeps"],
      [503, "", "(503). The page keeps"],
    ];
    for (const [status, body, expected] of bodies) {
      replaceFetch(async () => new Response(body, { status }));
      const warn = spyOn(console, "warn").mockImplementation(() => {});
      try {
        const tree = readmeTree();
        await (await buildImageStep())(tree, { dirname: REPO_ROOT });

        const images = externalImages(tree);
        for (const image of images) expect(sizeOf(image)).toBeUndefined();
        const logged = warn.mock.calls.map((call) => String(call[0]));
        expect(logged.length).toBe(images.length);
        for (const image of images) {
          expect(logged.some((line) => line.includes(image.url))).toBe(true);
        }
        for (const line of logged) {
          expect(line).not.toContain("\n");
          expect(line.length).toBeLessThan(1_000);
          expect(line).toContain(expected);
        }
      } finally {
        warn.mockRestore();
      }
    }
  });

  test("the time limit is the 10 seconds the README names", () => {
    expect(EXTERNAL_IMAGE_TIMEOUT_MS).toBe(10_000);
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
      expect(warn.mock.calls.length).toBe(images.length);
    } finally {
      warn.mockRestore();
    }
  }, 2_000);
});
