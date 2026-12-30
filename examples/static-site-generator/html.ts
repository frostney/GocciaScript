// JSX without React: an element is a piece of HTML.
export class Html {
  text: string;
  constructor(text: string) {
    this.text = text;
  }
}

const ENTITIES = { "&": "&amp;", "<": "&lt;", ">": "&gt;", '"': "&quot;" };
const NO_CONTENT = ["meta", "link", "img", "br", "hr"];

// Text is escaped, and HTML made here stays as it is.
export const toHtml = (value) => match (value) {
  Html: value.text;
  Array: value.map(toHtml).join("");
  null or undefined or false: "";
  default: String(value).replace(/[&<>"]/g, (character) => ENTITIES[character]);
};

// What <tag name="value">children</tag> calls.
export const createElement = (tag, props, ...children) => {
  if (typeof tag === "function") return tag({ ...props, children });

  const attributes = Object.entries(props ?? {})
    .map(([name, value]) => ` ${name}="${toHtml(value)}"`)
    .join("");
  const rest = NO_CONTENT.includes(tag) ? "" : `${toHtml(children)}</${tag}>`;
  return new Html(`<${tag}${attributes}>${rest}`);
};
