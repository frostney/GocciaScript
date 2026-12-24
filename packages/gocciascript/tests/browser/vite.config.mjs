/** The dev server's page is not cross-origin isolated; the built one is. */
export default {
  server: {
    strictPort: true,
    // Next.js writes there while the page is open
    watch: { ignored: ["**/.next/**"] },
  },
  preview: {
    strictPort: true,
    headers: {
      "Cross-Origin-Opener-Policy": "same-origin",
      "Cross-Origin-Embedder-Policy": "require-corp",
    },
  },
};
