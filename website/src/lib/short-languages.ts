import {
  type CodeLanguageToken,
  createCodeLanguage,
} from "@astryxdesign/core/CodeBlock";

const TYPES = ["comment", "string", "number", "keyword", "function"];

/** A language the code block doesn't know, for the comments, strings, numbers,
 *  keywords and calls of a short example. */
const shortLanguage = (
  name: string,
  {
    comment,
    string,
    keywords,
    ignoresCase = false,
  }: {
    comment: RegExp;
    string: RegExp;
    keywords: string;
    ignoresCase?: boolean;
  },
) => {
  const token = new RegExp(
    `(${comment.source})|(${string.source})|\\b(\\d+)\\b|\\b(${keywords.replaceAll(" ", "|")})\\b|\\b([A-Za-z_]\\w*)(?=\\()`,
    ignoresCase ? "gi" : "g",
  );
  return createCodeLanguage({
    name,
    identifiers: [name],
    tokenize: (code) =>
      [...code.matchAll(token)].map(
        (match): CodeLanguageToken => ({
          type: TYPES[match.slice(1).findIndex(Boolean)],
          start: match.index,
          end: match.index + match[0].length,
        }),
      ),
  });
};

const DOUBLE_QUOTED = /"""[\s\S]*?"""|"(?:[^"\\\n]|\\.)*"/;

export const pascal = shortLanguage("pascal", {
  comment: /\/\/[^\n]*|\{[^}]*\}/,
  string: /'[^'\n]*'/,
  keywords:
    "array begin const do else end for function if nil of procedure then to try except finally type uses var while",
  ignoresCase: true,
});

export const csharp = shortLanguage("csharp", {
  comment: /\/\/[^\n]*/,
  string: DOUBLE_QUOTED,
  keywords:
    "class else false for foreach if in int namespace new null out public ref return static string true using var void while",
});

export const nim = shortLanguage("nim", {
  comment: /#[^\n]*/,
  string: DOUBLE_QUOTED,
  keywords:
    "const discard elif else false for if import in let nil of proc return true var while",
});
