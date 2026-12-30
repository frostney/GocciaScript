// ESLint's rules and Prettier's printer on one syntax tree.
// Not here: the "overrides" and "plugins" of .prettierrc, a .prettierrc in YAML, code inside templates such as css`…`,
// and the types that comments give in .js files. For ESLint, a config gets a package with npm(), as this file does.
import fs from "fs";
import { npm } from "./esm-sh.ts";
import rules from "./eslint.config.js";
import { last, parser, shared } from "./parser.ts";

const { Linter } = await npm("eslint@9/universal?bundle");
const prettier = await npm("prettier@3/standalone");
const printer = await npm("prettier@3/plugins/estree");

const style = fs.existsSync("/.prettierrc") ? JSON.parse(fs.readFileSync("/.prettierrc", "utf8")) : {};
const config = [{ files: ["**/*.{js,jsx,ts,tsx}"], languageOptions: { parser } }, ...[rules].flat()];
const linter = new Linter();

for (const file of fs.globSync("/src/**/*.{js,jsx,ts,tsx}")) {
  const text = fs.readFileSync(file, "utf8");

  // ESLint fixes what its rules can fix, and says what is left.
  const { output, messages } = linter.verifyAndFix(text, config, { filename: file });
  if (last.file !== file) continue; // Your eslint.config.js ignores it.
  for (const { line, column, message, ruleId } of messages) {
    console.log([[file.slice(1), line, column].filter(Boolean).join(":"), message, ruleId].join("  "));
  }
  if (messages.some(({ fatal }) => fatal)) continue; // Not code that can be read.

  // Prettier would read the file again. It gets the tree that ESLint has.
  const tidy = await prettier.format(output, { ...style, filepath: file, parser: "shared", plugins: [printer, shared] });
  if (tidy !== text) fs.writeFileSync(file, tidy);
}
