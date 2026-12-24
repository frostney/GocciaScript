export default {
  output: "standalone",
  outputFileTracingRoot: import.meta.dirname,
  turbopack: { root: import.meta.dirname },
  // just-bash loads files of its own that a bundle does not have
  serverExternalPackages: ["just-bash"],
};
