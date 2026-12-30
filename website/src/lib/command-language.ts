import { createCodeLanguage } from "@astryxdesign/core/CodeBlock";

/** A command to copy, in one colour. Each word is a token, and `globals.css`
 *  keeps it on one line: a browser breaks an option such as `--allow-ffi` after
 *  each of its hyphens. */
export const command = createCodeLanguage({
  name: "command",
  identifiers: ["command"],
  tokenize: (code) =>
    [...code.matchAll(/\S+/g)].map(({ 0: word, index }) => ({
      type: "word",
      start: index,
      end: index + word.length,
    })),
});
