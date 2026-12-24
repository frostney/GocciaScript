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
      // The README has a page of its own, which an agent could once ask for
      // under this name.
      {
        source: "/docs/readme",
        destination: "/docs/overview",
        permanent: true,
      },
    ];
  },
  // Next matches these keys against a route's path as globs that may match
  // part of it, so a bare "/api/test" also took the /api/test262/* routes and
  // their 130 MB of engines; "/api/test/**" matches the route itself only.
  outputFileTracingIncludes: {
    "/api/execute/**": ["./vendor/**"],
    "/api/test/**": ["./vendor/**"],
    "/api/docs-search/**": ["./src/generated/docs-search.json"],
  },
  // No API route handler reads `public/` (its 130 MB of playground engines are
  // static files; `/install`, which is not under `/api`, reads `install.sh`),
  // so an accidental whole-project trace cannot carry it into an API function
  // and over Vercel's 250 MB limit (#2661). `scripts/check-function-traces.ts`
  // checks every API route's trace after each build.
  outputFileTracingExcludes: {
    "/api/**": ["./public/**"],
  },
  // The documentation collection deliberately lives one level above the
  // Next.js package. Turbopack otherwise refuses to resolve those files.
  turbopack: {
    root: fileURLToPath(new URL("..", import.meta.url)),
  },
};

export default withMDX(nextConfig);
