// One parser for both tools: the TypeScript parser that comes with Prettier, and the two things that
// ESLint wants besides a tree, which are the tokens and which name means what.
import { npm } from "./esm-sh.ts";

const { parsers } = await npm("prettier@3/plugins/typescript");
const { default: readTokens } = await npm("js-tokens@9");
const { analyze } = await npm("@typescript-eslint/scope-manager@8?bundle");
const { visitorKeys } = await npm("@typescript-eslint/visitor-keys@8?bundle");
const { parse, ...prettierParser } = parsers.typescript;

// ESLint's names for tokens; the others have the same name.
const TOKEN_TYPES = {
  StringLiteral: "String",
  NumericLiteral: "Numeric",
  RegularExpressionLiteral: "RegularExpression",
  NoSubstitutionTemplate: "Template",
  TemplateHead: "Template",
  TemplateMiddle: "Template",
  TemplateTail: "Template",
  JSXString: "JSXText",
  JSXPunctuator: "Punctuator",
};
const KEYWORDS = new Set(
  `break case catch class const continue debugger default delete do else enum export extends finally for
  function if import in instanceof new return super switch this throw try typeof var void while with`.split(/\s+/),
);
const typeOf = (type: string, value: string) => {
  if (type !== "IdentifierName") return TOKEN_TYPES[type] ?? type;
  if (value === "null") return "Null";
  if (value === "true" || value === "false") return "Boolean";
  return KEYWORDS.has(value) ? "Keyword" : "Identifier";
};

const read = (text: string, jsx: boolean, offset = 0) => {
  let end = offset;
  return Array.from(readTokens(text, { jsx }), ({ type, value }) => {
    const start = end;
    end += value.length;
    return { type, value, range: [start, end] };
  });
};

const tokensOf = (text: string, scopes, jsx: boolean) => {
  // The <T> of `<T,>(value: T) => value` is no JSX. It is read by itself, with blanks in its place.
  const tokens = [];
  let rest = text;
  for (const { block } of jsx ? scopes : []) {
    if (!block.typeParameters) continue;
    const [start, end] = block.typeParameters.range;
    tokens.push(...read(text.slice(start, end), false, start));
    rest = rest.slice(0, start) + " ".repeat(end - start) + rest.slice(end);
  }
  tokens.push(...read(rest, jsx));

  const starts = [0, ...text.matchAll(/\n/g).map(({ index }) => index + 1)];
  let line = 0;
  const placeOf = (position: number) => {
    while (starts[line + 1] <= position) line += 1;
    return { line: line + 1, column: position - starts[line] };
  };
  const inOrder = [...new Map(tokens.map((token) => [token.range[0], token])).values()]
    .sort((one, other) => one.range[0] - other.range[0]);
  return inOrder
    .filter(({ type }) => !/^WhiteSpace|^Line|Comment$/.test(type))
    .map(({ type, value, range: [start, end] }) => ({
      type: typeOf(type, value),
      value,
      range: [start, end],
      loc: { start: placeOf(start), end: placeOf(end) },
    }));
};

// What ESLint read last. After its fixes, that is the text that Prettier gets.
export let last = { file: "", text: "", tree: null };

const parseFor = (text: string, filepath: string) => {
  try {
    return parse(text, { filepath });
  } catch (error) {
    const { line, column } = error.loc.start; // ESLint wants the place by itself, and counts columns from 0.
    const message = error.message.replace(/ \(\d+:\d+\)$/, "");
    throw Object.assign(error, { message, lineNumber: line, column: column - 1 });
  }
};

export const parser = {
  parseForESLint(text: string, { filePath }) {
    last = { file: filePath, text, tree: null };
    const tree = parseFor(text, filePath);
    const scopeManager = analyze(tree, { sourceType: "module" });
    tree.tokens = tokensOf(text, scopeManager.scopes, !filePath.endsWith(".ts"));
    last.tree = tree;
    return { ast: tree, scopeManager, visitorKeys };
  },
};

// A Prettier plugin whose parser takes the tree of ESLint. Prettier changes some texts before it reads them, such as
// one with the line ends of Windows. The places in the tree are then wrong, and the new text is read again.
export const shared = {
  parsers: {
    shared: { ...prettierParser, parse: (text, options) => (text === last.text ? last.tree : parse(text, options)) },
  },
};
