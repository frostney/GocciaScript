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
  Invalid: "Punctuator", // The @ of a decorator.
};
const KEYWORDS = new Set(
  `break case catch class const continue debugger default delete do else enum export extends finally for function
  if implements import in instanceof interface let new package private protected public return static super switch
  this throw try typeof var void while with yield`.split(/\s+/),
);

const visit = (node, call, parent = null) => {
  call(node, parent);
  for (const child of (visitorKeys[node.type] ?? []).flatMap((key) => node[key])) if (child) visit(child, call, node);
};

// js-tokens reads JavaScript or JSX, and has to guess which. The tree knows: each part of the text is read by itself,
// as what it is, and has a "]" and blanks where another part is in it.
const tokensOf = (text: string, tree) => {
  const parts = [{ range: [0, text.length], jsx: false }];
  const names = new Set(); // Where a name starts, since a name may be a keyword too, as in promise.catch().
  const typesEnd = new Set(); // Where <…> ends, since the >> of Map<string, Set<string>> is two tokens.
  visit(tree, ({ type, range, typeArguments, expression, argument }, parent) => {
    if (type === "Identifier" && parent.type !== "MetaProperty") names.add(range[0]);
    const word = parent?.type === "MemberExpression" ? text.slice(...range) : "";
    if (KEYWORDS.has(word) || word === "await") parts.push({ range, jsx: false }); // box.new / b is no RegExp.
    if (type.startsWith("TSTypeParameter")) typesEnd.add(range[1]);
    const isInJsx = /^JSX(?!ExpressionContainer|Spread)/.test(parent?.type);
    if ((type === "JSXElement" || type === "JSXFragment") && !isInJsx) parts.push({ range, jsx: true });
    if (type === "JSXOpeningElement" && typeArguments) parts.push({ range: typeArguments.range, jsx: false });
    if (type === "JSXExpressionContainer" && expression.type !== "JSXEmptyExpression") {
      parts.push({ range: expression.range, jsx: false });
    }
    if (type === "JSXSpreadAttribute") parts.push({ range: argument.range, jsx: false });
    if (type === "TSNonNullExpression") parts.push({ range: [range[1] - 1, range[1]], jsx: false }); // Nor is a! / b.
  });

  const tokens = [];
  const typeOf = (type: string, value: string, start: number) => {
    if (type !== "IdentifierName") return TOKEN_TYPES[type] ?? type;
    if (names.has(start)) return "Identifier";
    if (value === "null") return "Null";
    if (value === "true" || value === "false") return "Boolean";
    return KEYWORDS.has(value) ? "Keyword" : "Identifier";
  };
  // A part comes after the one that it is in, so from the last to the first, each is read before it is blanked.
  let rest = text;
  for (const { range: [from, to], jsx } of parts.reverse()) {
    let end = from;
    for (const { type, value } of readTokens(rest.slice(from, to), { jsx })) {
      let start = end;
      end += value.length;
      if (rest[start] !== text[start] || /^WhiteSpace|^Line|Comment$/.test(type)) continue;
      while (start < end - 1 && typesEnd.has(start + 1)) {
        tokens.push({ type: "Punctuator", value: ">", range: [start, start + 1] });
        start += 1;
      }
      const name = type === "PrivateIdentifier" ? value.slice(1) : text.slice(start, end);
      tokens.push({ type: typeOf(type, value, start), value: name, range: [start, end] });
    }
    rest = `${rest.slice(0, from)}${"]".padEnd(to - from)}${rest.slice(to)}`;
  }

  const lines = [0, ...text.matchAll(/\r\n|[\n\r\u2028\u2029]/g).map((found) => found.index + found[0].length)];
  let line = 0;
  const placeOf = (position: number) => {
    while (lines[line + 1] <= position) line += 1;
    return { line: line + 1, column: position - lines[line] };
  };
  tokens.sort((one, other) => one.range[0] - other.range[0]);
  return tokens.map((token) => ({ ...token, loc: { start: placeOf(token.range[0]), end: placeOf(token.range[1]) } }));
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
    // For ESLint, a part of a template has its ` or } and its ${ too.
    visit(tree, (node) => {
      if (node.type === "TemplateElement") node.range = [node.range[0] - 1, node.range[1] + (node.tail ? 1 : 2)];
    });
    tree.tokens = tokensOf(text, tree);
    const scopeManager = analyze(tree, { sourceType: "module" });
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
