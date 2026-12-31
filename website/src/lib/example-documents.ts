/**
 * The documents of the frames on the Examples page. Each frame is sandboxed
 * and has no origin, so it can do nothing but show its page and send a message
 * to the one around it. A script put into each says what the visitor did.
 */

import type { Files } from "@/lib/example-run";

/** What a frame says: a link was followed or a form sent, with its `body` when
 *  that is a POST; an event of a program's window; or something about one of its
 *  WebSockets. */
export type FrameMessage =
  | { href: string; body?: string }
  | { event: object }
  | { socket: number; path: string }
  | { socket: number; text: string }
  | { socket: number; isClosed: true };

/** A frame has the address of the page around it, so a link or a form would
 *  bring this site into it. The page around it follows them instead. */
const LINKS = `
addEventListener("click", (event) => {
  const href = event.target.closest?.("a[href]")?.getAttribute("href") ?? null;
  if (href === null || event.defaultPrevented) return;
  event.preventDefault();
  if (href === "#") scrollTo(0, 0);
  else if (href.startsWith("#")) document.getElementById(href.slice(1))?.scrollIntoView();
  else parent.postMessage({ href }, "*");
});
addEventListener("submit", (event) => {
  if (event.defaultPrevented) return;
  event.preventDefault();
  const form = event.target;
  const fields = String(new URLSearchParams(new FormData(form, event.submitter)));
  const href = form.getAttribute("action") ?? "";
  const isPost = form.getAttribute("method")?.toLowerCase() === "post";
  parent.postMessage(isPost ? { href, body: fields } : { href: href.split("?")[0] + "?" + fields }, "*");
});`;

const withScript = (html: string, script = "") =>
  `<script>${LINKS}${script}</script>${html}`;

/** A page of a server. */
export const answerDocument = (html: string) => withScript(html);

/** A path as people read it; as it is when it is not encoded well. */
export function decodedPath(path: string): string {
  try {
    return decodeURI(path);
  } catch {
    return path;
  }
}

/** The path that a link of the page at `path` leads to on its server; null when
 *  it leads to another one. */
export function linkedPath(href: string, path: string): string | null {
  const site = "http://example.invalid";
  const url = URL.parse(href, site + path);
  return url?.origin === site ? url.pathname + url.search : null;
}

/** The file a link of `page` leads to; null when it is none of `files`. */
export function linkedFile(
  href: string,
  page: string,
  files: Files,
): string | null {
  const site = "http://example.invalid/";
  const url = URL.parse(href, site + page);
  if (!url?.href.startsWith(site)) return null;
  const name = decodedPath(url.pathname.slice(1));
  return (
    [name, `${name}index.html`, `${name}.html`, `${name}/index.html`].find(
      (one) => files[one] !== undefined,
    ) ?? null
  );
}

/** A page of a site that a program has written, with its stylesheets, scripts
 *  and drawings in it. */
export function siteDocument(page: string, files: Files): string {
  const html = new DOMParser().parseFromString(files[page], "text/html");
  const textOf = (element: Element, attribute: string) => {
    const name = linkedFile(element.getAttribute(attribute) ?? "", page, files);
    return name && files[name];
  };
  for (const link of html.querySelectorAll('link[rel="stylesheet"][href]')) {
    const text = textOf(link, "href");
    if (!text) continue;
    const style = html.createElement("style");
    style.textContent = text;
    link.replaceWith(style);
  }
  for (const script of html.querySelectorAll("script[src]")) {
    const text = textOf(script, "src");
    if (!text) continue;
    script.removeAttribute("src");
    script.textContent = text;
  }
  for (const image of html.querySelectorAll('img[src$=".svg"]')) {
    const text = textOf(image, "src");
    if (text)
      image.setAttribute(
        "src",
        `data:image/svg+xml,${encodeURIComponent(text)}`,
      );
  }
  return withScript(html.documentElement.outerHTML);
}

/** A page from a server, for a visitor with a name, whose WebSockets the page
 *  around it opens. A sandboxed frame cannot ask with prompt(), nor take the
 *  focus by itself. */
export const visitorDocument = (html: string, visitor: string) =>
  withScript(
    html.replace(/\sautofocus(?=[\s>])/g, ""),
    `
const sockets = [];
const tell = (message) => parent.postMessage(message, "*");
window.prompt = () => ${JSON.stringify(visitor).replaceAll("<", "\\u003c")};
window.WebSocket = class WebSocket extends EventTarget {
  static CONNECTING = 0; static OPEN = 1; static CLOSING = 2; static CLOSED = 3;
  readyState = 0;
  #index = sockets.push(this) - 1;
  constructor(url) {
    super();
    tell({ socket: this.#index, path: String(url).replace(/^wss?:\\/\\/[^/]*/, "") || "/" });
  }
  send(text) { tell({ socket: this.#index, text: String(text) }); }
  close() { this.readyState = 2; tell({ socket: this.#index, isClosed: true }); }
};
addEventListener("message", ({ data, source }) => {
  if (source !== parent) return;
  const socket = sockets[data.socket];
  socket.readyState = data.type === "close" ? 3 : 1;
  const event = data.type === "message"
    ? new MessageEvent("message", { data: data.text })
    : new Event(data.type);
  socket["on" + data.type]?.(event);
  socket.dispatchEvent(event);
});`,
  );

/** The window of a program that draws HTML. The page around it sends each new
 *  drawing. An element with data-event='{…}' sends that object when it is
 *  clicked; a field sends it with its value when that has changed. What the
 *  visitor is typing stays when a new drawing comes. */
export const WINDOW_DOCUMENT = withScript(
  "<body></body>",
  `
let sent, restored, isDrawing = false;
const valueOf = (field) => field.type === "checkbox" ? field.checked : field.value;
const send = (element, value) => {
  sent = value === undefined ? undefined : { element, value };
  const event = JSON.parse(element.dataset.event);
  parent.postMessage({ event: value === undefined ? event : { ...event, value } }, "*");
};
const FIELD = "input:not([type=button], [type=submit]), select, textarea";
addEventListener("click", ({ target }) => {
  const element = target.closest?.("[data-event]");
  if (element && !element.matches(FIELD)) send(element);
});
addEventListener("change", ({ target }) => {
  if (isDrawing || !target.matches("[data-event]")) return;
  restored = undefined;
  send(target, valueOf(target));
});
// A text put back after a drawing is no change to the browser.
addEventListener("focusout", ({ target }) => {
  if (isDrawing || target !== restored) return;
  restored = undefined;
  send(target, valueOf(target));
});
// A drawing that comes while the mouse or the space bar is down waits for the
// click, or the pressed button would be gone before it.
let isPressed = false, waiting;
addEventListener("pointerdown", ({ button }) => { isPressed = button === 0; });
addEventListener("keydown", ({ key }) => { if (key === " ") isPressed = true; });
for (const end of ["pointerup", "pointercancel", "keyup", "blur"])
  addEventListener(end, () => setTimeout(() => {
    isPressed = false;
    if (waiting !== undefined) draw(waiting);
  }));
addEventListener("message", ({ data, source }) => {
  if (source !== parent) return;
  if (isPressed) waiting = data.html;
  else draw(data.html);
});
const draw = (html) => {
  waiting = undefined;
  const old = document.activeElement;
  const isTyping = old?.matches(FIELD) && old.type !== "checkbox" &&
    (old === restored || old.value !== old.defaultValue) &&
    !(sent?.element === old && sent.value === old.value);
  const hasFocus = document.hasFocus();
  isDrawing = true;
  document.body.innerHTML = html;
  isDrawing = false;
  restored = undefined;
  const field = old?.id && document.getElementById(old.id);
  if (!field) return;
  if (isTyping) {
    field.value = old.value;
    if (field.matches("[data-event]")) restored = field;
  }
  if (hasFocus) field.focus();
};`,
);
