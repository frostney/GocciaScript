import {
  type CodeLanguageToken,
  createCodeLanguage,
} from "@astryxdesign/core/CodeBlock";

const TOKEN = /(\/\/[^\n]*|\{[^}]*\})|('[^'\n]*')|\b(\d+)\b/g;
const TYPES = ["comment", "string", "number"];

/** Free Pascal, for the strings, numbers and comments of a short example. */
export const pascal = createCodeLanguage({
  name: "pascal",
  identifiers: ["pascal"],
  tokenize: (code) =>
    [...code.matchAll(TOKEN)].map(
      (match): CodeLanguageToken => ({
        type: TYPES[match.slice(1).findIndex(Boolean)],
        start: match.index,
        end: match.index + match[0].length,
      }),
    ),
});
