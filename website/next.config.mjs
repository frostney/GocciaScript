import path from "node:path";
import { fileURLToPath } from "node:url";
import { createMDX } from "fumadocs-mdx/next";
import { AGENT_DISCOVERY_LINK_HEADER } from "./src/lib/agent-discovery-header.mjs";
import {
  engineHeaders,
  engineRewrites,
} from "./src/lib/engine-compression.mjs";

const withMDX = createMDX();
const publicDir = path.join(
  path.dirname(fileURLToPath(import.meta.url)),
  "public",
);

const nextConfig = {
  async headers() {
    return [
      {
        source: "/",
        headers: [
          {
            key: "Link",
            value: AGENT_DISCOVERY_LINK_HEADER,
          },
        ],
      },
      // The playground's WebAssembly modules and ICU data
      // (`scripts/fetch-binaries.ts`). Each URL names the archive's digest, so
      // its content never changes and the browser can keep it; brotli-capable
      // clients receive precompressed quality-11 `.br` siblings directly.
      ...engineHeaders(publicDir),
      {
        source: "/compatibility",
        headers: [
          {
            key: "Link",
            value: '</compatibility.md>; rel="alternate"; type="text/markdown"',
          },
        ],
      },
    ];
  },
  async rewrites() {
    return {
      beforeFiles: engineRewrites(publicDir),
    };
  },
  // Docs pages that were removed keep their URL alive by pointing at the page
  // that now holds their content. docs/interpreter.md went with the tree-walk
  // interpreter in 0.15.0; its scope, error and microtask sections moved to
  // docs/architecture.md.
  async redirects() {
    return [
      {
        source: "/docs/interpreter",
        destination: "/docs/architecture",
        permanent: true,
      },
    ];
  },
  outputFileTracingIncludes: {
    "/api/execute": ["./vendor/**"],
    "/api/test": ["./vendor/**"],
  },
  // The documentation collection deliberately lives one level above the
  // Next.js package. Turbopack otherwise refuses to resolve those files.
  turbopack: {
    root: fileURLToPath(new URL("..", import.meta.url)),
  },
};

export default withMDX(nextConfig);
