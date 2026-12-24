const GOC_KEYWORDS = new Set([
  "const",
  "let",
  "import",
  "export",
  "from",
  "as",
  "return",
  "if",
  "else",
  "for",
  "of",
  "in",
  "while",
  "class",
  "extends",
  "new",
  "this",
  "super",
  "async",
  "await",
  "try",
  "catch",
  "finally",
  "throw",
  "typeof",
  "instanceof",
  "true",
  "false",
  "null",
  "undefined",
  "get",
  "set",
  "static",
  "yield",
  "break",
  "continue",
]);

export type Token = { cls: string; text: string };

export function highlightGoccia(src: string): Token[] {
  const out: Token[] = [];
  let i = 0;
  const push = (cls: string, text: string) => out.push({ cls, text });
  while (i < src.length) {
    const ch = src[i];
    if (ch === "/" && src[i + 1] === "/") {
      let j = i;
      while (j < src.length && src[j] !== "\n") j++;
      push("c", src.slice(i, j));
      i = j;
      continue;
    }
    if (ch === "/" && src[i + 1] === "*") {
      let j = i + 2;
      while (j < src.length - 1 && !(src[j] === "*" && src[j + 1] === "/")) j++;
      j = Math.min(j + 2, src.length);
      push("c", src.slice(i, j));
      i = j;
      continue;
    }
    if (ch === '"' || ch === "'" || ch === "`") {
      const q = ch;
      let j = i + 1;
      while (j < src.length && src[j] !== q) {
        if (src[j] === "\\") j += 2;
        else j++;
      }
      j = Math.min(j + 1, src.length);
      push("s", src.slice(i, j));
      i = j;
      continue;
    }
    if (/[0-9]/.test(ch) && !/[A-Za-z_$]/.test(src[i - 1] || "")) {
      let j = i;
      while (j < src.length && /[0-9._n]/.test(src[j])) j++;
      push("n", src.slice(i, j));
      i = j;
      continue;
    }
    if (/[A-Za-z_$#]/.test(ch)) {
      let j = i;
      while (j < src.length && /[A-Za-z0-9_$#]/.test(src[j])) j++;
      const word = src.slice(i, j);
      let k = j;
      while (k < src.length && /\s/.test(src[k])) k++;
      if (GOC_KEYWORDS.has(word)) push("k", word);
      else if (/^[A-Z]/.test(word)) push("pr", word);
      else if (src[k] === "(") push("f", word);
      else push("o", word);
      i = j;
      continue;
    }
    if (/[{}[\]().,;:]/.test(ch)) {
      push("p", ch);
      i++;
      continue;
    }
    if (/[+\-*/%=<>!&|^?~]/.test(ch)) {
      push("o", ch);
      i++;
      continue;
    }
    push("o", ch);
    i++;
  }
  return out;
}
