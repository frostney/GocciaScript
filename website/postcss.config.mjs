import usedAstryxStyles from "./scripts/lib/used-astryx-styles.mjs";

const config = {
  plugins: ["@tailwindcss/postcss", usedAstryxStyles()],
};

export default config;
