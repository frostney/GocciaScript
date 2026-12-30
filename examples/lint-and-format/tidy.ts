// ESLint's rules and Prettier's printer on one syntax tree: each file is read once for both.
import fs from "fs";
import { npm } from "./esm-sh.ts";
import rules from "./eslint.config.js";
import { parser, treeOf } from "./parser.ts";

const { Linter } = await npm("eslint@9/universal?bundle");
const prettier = await npm("prettier@3/standalone");
const printer = await npm("prettier@3/plugins/estree");

const style = JSON.parse(fs.readFileSync("/.prettierrc", "utf8"));
const config = [{ files: ["**/*.{js,jsx,ts,tsx}"], languageOptions: { parser } }, ...rules];
const linter = new Linter();

for (const file of fs.globSync("/src/**/*.{js,jsx,ts,tsx}")) {
  const text = fs.readFileSync(file, "utf8");

  // ESLint fixes what its rules can fix, and says what is left.
  const { output, messages } = linter.verifyAndFix(text, config, { filename: file });
  for (const { line, column, message, ruleId } of messages) {
    console.log([[file.slice(1), line, column].filter(Boolean).join(":"), message, ruleId].join("  "));
  }
  if (messages.some(({ fatal }) => fatal)) continue; // Not code that can be read.

  // Prettier would read the file again. It gets the tree that ESLint has.
  const tidy = await prettier.format(output, { ...style, parser: "shared", plugins: [printer, treeOf(output)] });
  if (tidy !== text) fs.writeFileSync(file, tidy);
}
