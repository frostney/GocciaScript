// JSX without React: an element is a piece of HTML, and its attributes are HTML's, such as class and style="color: red".
// MDX calls jsx(), and .tsx files call createElement().
export class Html {
  text: string;
  constructor(text: string) {
    this.text = text;
  }
}

const ENTITIES = { "&": "&amp;", "<": "&lt;", ">": "&gt;", '"': "&quot;" };
const NEEDS_TRUE = /^aria-|^draggable$/; // For these, true is a word. For others, such as hidden, the name is enough.
const NO_CONTENT = ["meta", "link", "img", "br", "hr"];

// Text is escaped, and HTML made here stays as it is.
const toHtml = (value) => match (value) {
  Html: value.text;
  Array: value.map(toHtml).join("");
  null or undefined or true or false: "";
  default: String(value).replace(/[&<>"]/g, (character) => ENTITIES[character]);
};

export const Fragment = ({ children }) => new Html(toHtml(children));

export const jsx = (tag, { children, ...attributes }) => {
  if (typeof tag === "function") return tag({ ...attributes, children });

  const written = Object.entries(attributes)
    .filter(([, value]) => ![false, null, undefined].includes(value))
    .map(([name, value]) => ` ${name}="${toHtml(NEEDS_TRUE.test(name) ? String(value) : value)}"`)
    .join("");
  const rest = NO_CONTENT.includes(tag) ? "" : `${toHtml(children)}</${tag}>`;
  return new Html(`<${tag}${written}>${rest}`);
};
export const jsxs = jsx;
export const createElement = (tag, props, ...children) => jsx(tag, { ...props, children });
