import { existsSync, readdirSync } from "node:fs";
import path from "node:path";

/**
 * HTTP negotiation rules for precompressed brotli-11 playground engine assets
 * under `/engines/<tag>/<digest>/`.
 *
 * `scripts/lib/wasm-modules.ts` stages both the raw file (`*.wasm`,
 * `icu/icudt<major>l.dat`) and a brotli quality 11 sibling (`*.wasm.br`,
 * `*.dat.br`) during `prebuild`. `next.config.mjs` scans `public/engines/`
 * when `next build` runs and emits exact-path header and `beforeFiles` rewrite
 * rules for every staged asset that has a `.br` sibling:
 *
 *   - Clients advertising `br` with a non-zero quality in `Accept-Encoding`
 *     receive the precompressed `.br` sibling with `Content-Encoding: br` so
 *     the host skips larger on-the-fly compression.
 *   - Clients without `br` (gzip or identity) receive the uncompressed static
 *     file with normal host compression.
 *   - Missing or superseded `/engines/...` URLs (e.g. from an older tab after
 *     a redeploy) match no `.br` rule, so 404 responses never carry a bogus
 *     `Content-Encoding: br` or `immutable` cache header.
 */

/** RFC 9110 §12.4.2 `Accept-Encoding` match for `br` with an omitted or
 *  positive q-value (`q > 0`). Uses no lookahead so the same pattern works in
 *  Next.js, Vercel's edge router, and JavaScript `RegExp`. */
export const BROTLI_ACCEPT_ENCODING_PATTERN =
  "(?:^|.*,)[ \\t]*[bB][rR](?:[ \\t]*;[ \\t]*[qQ]=(?:1(?:\\.0{0,3})?|0\\.(?:[1-9][0-9]{0,2}|0[1-9][0-9]?|00[1-9])))?[ \\t]*(?:,.*|$)";

const BROTLI_ACCEPT_ENCODING_HAS = [
  {
    type: "header",
    key: "accept-encoding",
    value: BROTLI_ACCEPT_ENCODING_PATTERN,
  },
];

const IMMUTABLE_CACHE_CONTROL = {
  key: "Cache-Control",
  value: "public, max-age=31536000, immutable",
};

const VARY_ACCEPT_ENCODING = {
  key: "Vary",
  value: "Accept-Encoding",
};

const ENGINE_ASSET_EXTENSIONS = new Set([".wasm", ".dat"]);

/** Percent-encode a path segment per RFC 3986 (also encoding `(`, `)`, and `*`,
 *  which `encodeURIComponent` leaves literal and `path-to-regexp` treats as
 *  route metacharacters in Next.js `headers()` / `rewrites()`). Staged engine
 *  tags are SemVer releases or `"nightly"`, so Next.js's `public/` index
 *  (`encodeURIPath`) matches these URLs; avoid combining `[()*]` with
 *  `encodeURIComponent`-encoded characters in debug `GOCCIA_PLAYGROUND_TAGS`. */
export function encodeEnginePathSegment(segment) {
  return encodeURIComponent(segment).replace(
    /[()*]/g,
    (ch) => `%${ch.charCodeAt(0).toString(16).toUpperCase()}`,
  );
}

/** Discover staged engine assets under `publicDir/engines/` (sorted
 *  deterministically) and report whether each has a sibling `.br` file. */
export function listStagedEngineAssets(publicDir) {
  const enginesDir = path.join(publicDir, "engines");
  if (!existsSync(enginesDir)) return [];

  const assets = [];
  const walk = (dir, segments) => {
    const entries = readdirSync(dir, { withFileTypes: true }).sort((a, b) =>
      a.name.localeCompare(b.name),
    );
    for (const entry of entries) {
      const fullPath = path.join(dir, entry.name);
      if (entry.isDirectory()) {
        walk(fullPath, [...segments, entry.name]);
        continue;
      }
      if (!entry.isFile()) continue;
      const ext = path.extname(entry.name);
      if (!ENGINE_ASSET_EXTENSIONS.has(ext)) continue;
      const urlPath = `/engines/${[...segments, entry.name]
        .map(encodeEnginePathSegment)
        .join("/")}`;
      assets.push({
        urlPath,
        ext,
        hasBrotli: existsSync(`${fullPath}.br`),
      });
    }
  };

  walk(enginesDir, []);
  return assets;
}

/** Response header rules for `/engines/**` in `next.config.mjs`.
 *
 *  Next.js evaluates `headers()` before `beforeFiles` rewrites, so each staged
 *  asset with a `.br` sibling gets a conditional `Accept-Encoding: br` header
 *  rule on its original URL plus a direct rule on its `.br` URL.
 *
 *  Uncompressed `.dat` keeps `application/wasm` so Vercel's CDN still applies
 *  gzip compression for gzip-only clients (`application/octet-stream` is not
 *  on Vercel's auto-compression allowlist). Precompressed `.dat.br` uses
 *  `application/octet-stream` alongside `Content-Encoding: br`. */
export function engineHeaders(publicDir) {
  const assets = listStagedEngineAssets(publicDir);
  if (assets.length === 0) {
    return [
      {
        source: "/engines/:path*.wasm",
        headers: [
          IMMUTABLE_CACHE_CONTROL,
          VARY_ACCEPT_ENCODING,
          {
            key: "Content-Type",
            value: "application/wasm",
          },
        ],
      },
    ];
  }

  const rules = [];
  for (const asset of assets) {
    const source = asset.urlPath;
    const brotliContentType =
      asset.ext === ".wasm" ? "application/wasm" : "application/octet-stream";

    rules.push({
      source,
      headers: [
        IMMUTABLE_CACHE_CONTROL,
        VARY_ACCEPT_ENCODING,
        {
          key: "Content-Type",
          value: "application/wasm",
        },
      ],
    });

    if (asset.hasBrotli) {
      rules.push({
        source,
        has: BROTLI_ACCEPT_ENCODING_HAS,
        headers: [
          {
            key: "Content-Encoding",
            value: "br",
          },
          {
            key: "Content-Type",
            value: brotliContentType,
          },
        ],
      });
      rules.push({
        source: `${source}.br`,
        headers: [
          IMMUTABLE_CACHE_CONTROL,
          {
            key: "Content-Encoding",
            value: "br",
          },
          {
            key: "Content-Type",
            value: brotliContentType,
          },
        ],
      });
    }
  }
  return rules;
}

/** `beforeFiles` rewrite rules for `/engines/**` in `next.config.mjs`. */
export function engineRewrites(publicDir) {
  const rules = [];
  for (const asset of listStagedEngineAssets(publicDir)) {
    if (!asset.hasBrotli) continue;
    rules.push({
      source: asset.urlPath,
      has: BROTLI_ACCEPT_ENCODING_HAS,
      destination: `${asset.urlPath}.br`,
    });
  }
  return rules;
}
